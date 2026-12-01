library(tidyverse)
library(Matrix)
library(countrycode)
library(zoo)
library(mice)


df_raw <- arrow::read_parquet("DATA/PARQUETS/panel_data_parquet_RAW") %>%
  arrange(iso3c, year)

no_agg_wb <- countrycode::codelist$iso3c[!is.na(countrycode::codelist$iso3c)]

df_dep <- df_raw %>%
  filter(year >= 1995 & year <= 2024) %>%
  filter(!is.na(iso3c) & iso3c %in% no_agg_wb)

arrow::write_parquet(df_dep, "DATA/PARQUETS/panel_data_1995-2024_country")

# Identificadores y variables de control (detecta prefijos ctrl_ y crtl_)
# Estas columnas NO se imputan, NO son predictores en MICE y NO entran en log1p
vars_id   <- c("iso3c", "country", "iso2c", "year")
vars_ctrl <- grep("^(ctrl_|crtl_)", colnames(df_dep), value = TRUE)
vars_excl <- unique(c(vars_id, vars_ctrl))

cat("Variables de control excluidas de MICE/log:",
    paste(vars_ctrl, collapse = ", "), "\n")

# Depuración <= 25% NAs evaluada solo sobre los indicadores del IMPE (sin IDs ni ctrl)
paises_ok <- df_dep %>%
  group_by(iso3c) %>%
  summarise(
    pct_na = mean(is.na(as.matrix(across(-any_of(vars_excl))))),
    .groups = "drop"
  ) %>%
  filter(pct_na <= 0.25) %>%
  pull(iso3c)

df_dep25 <- df_dep %>%
  filter(iso3c %in% paises_ok)

arrow::write_parquet(df_dep25, "DATA/PARQUETS/panel_1995-2024_paises_depurados_25_na")

# Interpolación lineal respetando el eje temporal (x = year), sin tocar IDs ni ctrl
df_int_25 <- df_dep25 %>%
  group_by(iso3c) %>%
  mutate(across(
    -any_of(vars_excl),
    ~ if (sum(!is.na(.x)) >= 2) zoo::na.approx(.x, x = year, maxgap = 3, na.rm = FALSE) else .x
  )) %>%
  ungroup()

arrow::write_parquet(df_int_25, "DATA/PARQUETS/paises_dep_25_interp_3ano")

df_int <- df_dep %>%
  group_by(iso3c) %>%
  mutate(across(
    -any_of(vars_excl),
    ~ if (sum(!is.na(.x)) >= 2) zoo::na.approx(.x, x = year, maxgap = 3, na.rm = FALSE) else .x
  )) %>%
  ungroup()

arrow::write_parquet(df_int, "DATA/PARQUETS/panel_data_1995-2024_interp_3ano")
# Se usa sign(x) * log1p(abs(x)): es idéntico a log1p(x) para x >= 0 y maneja
# de forma segura los valores negativos (ej. fin_regalias_rec, fin_exp_serv_fin_seg).
vars_log <- c(
  "prod_exp_total",
  "prod_pib_pcap_ppa",
  "fin_regalias_rec",
  "tech_investigad",
  "tech_exp_serv_dig",
  "tech_imp_serv_dig",
  "tech_patentes_tic",
  "tech_mnf_val_added",
  "fin_exp_serv_fin_seg"
)
vars_log <- setdiff(vars_log, vars_excl)

# Panel completo en log
df_int_log <- df_int
vars_log_comp      <- intersect(vars_log, colnames(df_int_log))
vars_con_neg_comp  <- character(0)

for (v in vars_log_comp) {
  x <- as.numeric(df_int_log[[v]])
  if (min(x, na.rm = TRUE) < 0) {
    vars_con_neg_comp <- c(vars_con_neg_comp, v)
  }
  df_int_log[[v]] <- sign(x) * log1p(abs(x))
}
arrow::write_parquet(df_int_log, "DATA/PARQUETS/panel_data_1995-2024_interp_3ano_log.parquet")

# Panel depurado 25% en log
df_int_25_log <- df_int_25
vars_log_25     <- intersect(vars_log, colnames(df_int_25_log))
vars_con_neg_25 <- character(0)

for (v in vars_log_25) {
  x <- as.numeric(df_int_25_log[[v]])
  if (min(x, na.rm = TRUE) < 0) {
    vars_con_neg_25 <- c(vars_con_neg_25, v)
  }
  df_int_25_log[[v]] <- sign(x) * log1p(abs(x))
}
arrow::write_parquet(df_int_25_log, "DATA/PARQUETS/paises_dep_25_interp_3ano_log.parquet")

# ==============================================================================
# 3. CONFIGURACIÓN DE MICE (SIN ESTANDARIZAR, SOLO SOBRE DATOS EN LOG)
# ==============================================================================
imp_iter     <- 10
num_imp      <- 25
semilla_mice <- 123
metodos_mice <- c(pmm = "pmm", bayes = "norm", rf = "rf")

# Shares del PIB -> cart
vars_share_pib <- c(
  "prod_manuf_pib",
  "prod_fbcf_pib",
  "fin_ied_sal_pib",
  "fin_mkt_cap_pib",
  "fin_cred_priv_pib",
  "tech_id_pib"
)

# Pares o tríos redundantes que NO deben predecirse entre sí
pares_duplicados <- list(
  c("prod_manuf_pib", "tech_mnf_val_added"),
  c("prod_exp_total", "pord_exp_fuel", "pord_exp_food")
)

bases_entrada <- list(
  completo = list(
    df           = df_int_log,
    prefijo      = "panel_interp3",
    vars_log     = vars_log_comp,
    vars_con_neg = vars_con_neg_comp
  ),
  dep25 = list(
    df           = df_int_25_log,
    prefijo      = "panel_dep25_interp3",
    vars_log     = vars_log_25,
    vars_con_neg = vars_con_neg_25
  )
)

paneles <- list()

# ==============================================================================
# 4. BUCLE DE IMPUTACIÓN MICE (COMPLETO Y DEPURADO 25%)
# ==============================================================================
for (nombre_base in names(bases_entrada)) {
  
  df_base      <- bases_entrada[[nombre_base]]$df
  prefijo      <- bases_entrada[[nombre_base]]$prefijo
  vars_log_use <- bases_entrada[[nombre_base]]$vars_log
  vars_neg_use <- bases_entrada[[nombre_base]]$vars_con_neg
  
  cat("\n====================================================================\n")
  cat("BASE:", nombre_base, "| dim:", nrow(df_base), "x", ncol(df_base), "\n")
  cat("====================================================================\n")
  
  for (imp_nom in names(metodos_mice)) {
    
    ruta_imp     <- file.path("DATA/PARQUETS", paste0(prefijo, "_", imp_nom, ".parquet"))
    ruta_imp_log <- file.path("DATA/PARQUETS", paste0(prefijo, "_", imp_nom, "_log.parquet"))
    ruta_mids    <- file.path("DATA/PARQUETS", paste0(prefijo, "_", imp_nom, "_mids.rds"))
    
    cat("\n>>> Corriendo MICE [", nombre_base, "|", imp_nom, "] (m =", num_imp, ", maxit =", imp_iter, ")...\n")
    
    # 1) Excluir variables constantes o 100% NA (sin tocar IDs ni ctrl)
    vars_candidatas <- setdiff(colnames(df_base), vars_excl)
    vars_const <- vars_candidatas[
      sapply(df_base[, vars_candidatas, drop = FALSE],
             function(x) length(unique(x[!is.na(x)])) < 2)
    ]
    if (length(vars_const) > 0) {
      cat("Constantes excluidas:", paste(vars_const, collapse = ", "), "\n")
    }
    df_mice <- df_base %>% select(-any_of(vars_const))
    
    vars_no_mice <- intersect(vars_excl, colnames(df_mice))
    vars_imputar <- setdiff(colnames(df_mice), vars_no_mice)
    
    # 2) Matriz de predictores (directamente sobre datos en log, sin estandarizar)
    pred <- quickpred(df_mice, mincor = 0.1, minpuc = 0.5)
    
    # Bloquear completamente IDs y variables de control (ni estimadas ni estimadores)
    pred[, vars_no_mice] <- 0
    pred[vars_no_mice, ] <- 0
    diag(pred) <- 0
    
    for (par in pares_duplicados) {
      par_ok <- intersect(par, colnames(pred))
      if (length(par_ok) > 1) {
        for (v in par_ok) pred[v, setdiff(par_ok, v)] <- 0
      }
    }
    
    share_ok <- intersect(vars_share_pib, vars_imputar)
    if (length(share_ok) > 1) {
      for (v in share_ok) pred[v, setdiff(share_ok, v)] <- 0
    }
    
    # Respaldo: si alguna variable a imputar quedó con 0 predictores, asignar
    # predictores válidos con |cor| >= 0.1 para que ranger (rf) no falle
    vars_sin_pred <- vars_imputar[rowSums(pred[vars_imputar, , drop = FALSE]) == 0]
    if (length(vars_sin_pred) > 0) {
      cat("Variables sin predictores tras quickpred (respaldo aplicado):",
          paste(vars_sin_pred, collapse = ", "), "\n")
      cor_mat <- suppressWarnings(cor(df_mice[, vars_imputar, drop = FALSE],
                                      use = "pairwise.complete.obs"))
      for (v in vars_sin_pred) {
        cands <- names(which(abs(cor_mat[v, ]) >= 0.1))
        cands <- setdiff(cands, v)
        for (par in pares_duplicados) {
          if (v %in% par) cands <- setdiff(cands, par)
        }
        if (v %in% vars_share_pib) cands <- setdiff(cands, vars_share_pib)
        if (length(cands) == 0) {
          cands <- setdiff(vars_imputar, v)
        }
        pred[v, cands] <- 1
      }
    }
    
    # 3) Métodos por variable (IDs y ctrl en "" para que MICE no los toque)
    metodos_ajustado <- setNames(
      rep(metodos_mice[[imp_nom]], ncol(df_mice)),
      colnames(df_mice)
    )
    metodos_ajustado[vars_no_mice] <- ""
    metodos_ajustado[share_ok]     <- "cart"
    
    # 4) Ejecutar MICE
    fit_mice <- mice(
      df_mice,
      m                = num_imp,
      maxit            = imp_iter,
      method           = metodos_ajustado,
      predictorMatrix  = pred,
      ridge            = 1e-03,
      remove.collinear = TRUE,
      seed             = semilla_mice,
      printFlag        = TRUE
    )
    
    # Guardar objeto mids completo para auditoría y Reglas de Rubin (OCDE)
    saveRDS(fit_mice, ruta_mids)
    
    if (!is.null(fit_mice$loggedEvents)) {
      cat("Aviso: mice registró", nrow(fit_mice$loggedEvents), "eventos en loggedEvents.\n")
    }
    
    # 5) Consolidar las m = 25 imputaciones (promedio en escala log)
    #    Si prefieres solo la imputación #1, sustituye por: df_imp_log <- complete(fit_mice, 1)
    df_long <- complete(fit_mice, action = "long", include = FALSE)
    df_long$.id <- as.integer(df_long$.id)
    
    df_imp_log <- df_long %>%
      group_by(.id) %>%
      summarise(
        across(all_of(vars_no_mice), first),
        across(all_of(vars_imputar), ~ mean(.x, na.rm = TRUE)),
        .groups = "drop"
      ) %>%
      arrange(.id) %>%
      select(all_of(colnames(df_mice)))
    
    # Restituir constantes si existieron
    if (length(vars_const) > 0) {
      for (v in vars_const) df_imp_log[[v]] <- df_base[[v]]
      df_imp_log <- df_imp_log[, colnames(df_base)]
    }
    
    # Guardar panel imputado en escala log
    arrow::write_parquet(df_imp_log, ruta_imp_log)
    
    # 6) Revertir transformación log a escala original
    df_imp <- df_imp_log
    for (v in intersect(vars_log_use, colnames(df_imp))) {
      if (v %in% vars_neg_use) {
        df_imp[[v]] <- sign(df_imp[[v]]) * expm1(abs(df_imp[[v]]))
      } else {
        df_imp[[v]] <- pmax(0, expm1(df_imp[[v]]))
      }
    }
    
    arrow::write_parquet(df_imp, ruta_imp)
    paneles[[paste0(nombre_base, "_", imp_nom)]] <- df_imp
    
    cat("=== PANEL:", nombre_base, "|", imp_nom,
        "| dim:", nrow(df_imp), "x", ncol(df_imp),
        "| NAs restantes (variables IMPE):", sum(is.na(df_imp[, vars_imputar, drop = FALSE])),
        "| NAs en ctrl (intactas):", sum(is.na(df_imp[, intersect(vars_ctrl, colnames(df_imp)), drop = FALSE])),
        "===\n")
  }
}