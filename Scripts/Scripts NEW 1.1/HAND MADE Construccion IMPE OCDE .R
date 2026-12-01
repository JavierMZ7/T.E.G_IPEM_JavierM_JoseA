# ==============================================================================
# IMPE 1995-2024 — BLOQUE A: CONSTRUCCIÓN DEL ÍNDICE (METODOLOGÍA OCDE/JRC 2008)
# CON TRAZABILIDAD COMPLETA (PARQUET + RDS EN CADA TRANSFORMACIÓN Y CÁLCULO)
# ==============================================================================
# Referencia metodológica:
#   OECD / JRC (2008). Handbook on Constructing Composite Indicators:
#   Methodology and User Guide. OECD Publishing, París.
#   - Paso 4b: Consistencia interna (Alfa de Cronbach por dimensión y por ítem).
#   - Paso 5 : Tratamiento uniforme de extremos (winsorización p2.5 - p97.5 en
#              toda la muestra 1995-2024) y normalización Min-Max [1, 100]
#              global (más Z-score alternativo para sensibilidad en Bloque B).
#              Polaridad estrictamente natural (sin inversiones artificiales).
#   - Paso 6a: Ponderación objetiva por dimensión mediante PCA + rotación
#              ortogonal Varimax (Nicoletti et al., 2000; OCDE 2008, Tablas 17-18),
#              calculada sobre la matriz de correlaciones combinada vía z de
#              Fisher (Reglas de Rubin) para mantener pesos fijos en 1995-2024.
#   - Paso 6b: Agregación híbrida recomendada por OCDE (2008, §6.2):
#                Nivel 1 (Indicadores -> Subíndice): media aritmética ponderada
#                        por PCA-Varimax dentro de cada dimensión.
#                Nivel 2 (3 Subíndices -> IMPE): media geométrica con pesos
#                        iguales (1/3 cada dimensión), evitando compensación
#                        total entre pilares y penalizando desequilibrios.
#              Se calculan también IMPE lineal-lineal, pesos iguales y Z-score
#              para comparación directa y alimentar el Paso 7 (Bloque B).
#   - Combinación MICE (Van Buuren 2012 / OCDE 2008 §3.5): el IMPE se calcula
#     por separado en cada imputación (.imp = 1..25) y se combina al final
#     mediante Reglas de Rubin (media, varianza entre imputaciones, EE e IC 95%).
#
# Trazabilidad total:
#   Cada transformación y cálculo intermedio/final se guarda simultáneamente en:
#     - DATA/IMPE_OCDE/BLOQUE_A/PARQUETS/  (.parquet)
#     - DATA/IMPE_OCDE/BLOQUE_A/RDS/       (.rds)
#     - DATA/IMPE_OCDE/BLOQUE_A/TABLAS/    (.csv para lectura rápida/tesis)
# ==============================================================================

library(tidyverse)
library(arrow)
library(mice)

# ==============================================================================
# 0. DIRECTORIOS, MODELOS Y DEFINICIÓN DE DIMENSIONES
# ==============================================================================
dir_parquets_dep_25  <- "DATA/PARQUETS/PARQUETS_DEP_25_NAS/INTERPOLADO3ANOS/MICE"
dir_parquets_completos <- "DATA/PARQUETS/PARQUETS_PAISES_COPLETOS/INTERPOLADO_3_ANOS/MICE"
dir_out      <- "DATA/IMPE_OCDE/BLOQUE_A"
dir_tablas   <- file.path(dir_out, "TABLAS")
dir_pq_out   <- file.path(dir_out, "PARQUETS")
dir_rds_out  <- file.path(dir_out, "RDS")
dir_plots    <- file.path(dir_out, "PLOTS")

for (d in c(dir_out, dir_tablas, dir_pq_out, dir_rds_out, dir_plots)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

# Modelos a procesar: principal (2l_pmm) y sensibilidad (rf_puro)
catalogo_modelos <- list(
  list(
    etiqueta = "dep25_2l_pmm",
    rol      = "Principal",
    pq_log   = "panel_dep25_interp3_2l_pmm_m25_it20_long_log.parquet",
    rds      = "panel_dep25_interp3_2l_pmm_m25_it20_mids.rds"
  ),
  list(
    etiqueta = "dep25_rf_puro",
    rol      = "Sensibilidad",
    pq_log   = "panel_dep25_interp3_rf_puro_m25_it20_long_log.parquet",
    rds      = "panel_dep25_interp3_rf_puro_m25_it20_mids.rds"
  )
)

# 20 indicadores del IMPE organizados en sus 3 dimensiones teóricas (Paso 1 OCDE)
# Nota: las variables de control (ctrl_pib_nominal, crtl_eci_rank) quedan
#       estrictamente excluidas y se reservan para el Paso 9 (Bloque C).
dimensiones <- list(
  Productiva = c(
    "prod_manuf_pib", "prod_exp_total", "prod_fbcf_pib",
    "prod_pib_pcap_ppa", "prod_eci", "pord_exp_fuel", "pord_exp_food"
  ),
  Financiera = c(
    "fin_ied_sal_pib", "fin_mkt_cap_pib", "fin_cred_priv_pib",
    "fin_regalias_rec", "fin_exp_serv_fin_seg"
  ),
  Tecnologica = c(
    "tech_id_pib", "tech_investigad", "tech_exp_alta",
    "tech_serv_ict_pct", "tech_exp_serv_dig", "tech_imp_serv_dig",
    "tech_patentes_tic", "tech_mnf_val_added"
  )
)

vars_impe <- unlist(dimensiones, use.names = FALSE)

# Parámetros globales de winsorización (OCDE 2008, Paso 2/5) y normalización
prob_win_inf <- 0.025
prob_win_sup <- 0.975
min_escala   <- 1.0    # Piso estrictamente positivo para media geométrica
max_escala   <- 100.0

colores_dim <- c(
  "Productiva"  = "#0F6E6E",
  "Financiera"  = "#B84A27",
  "Tecnologica" = "#2B59C3"
)

# Acumuladores globales entre modelos
lista_alpha_dim  <- list()
lista_alpha_item <- list()
lista_win_audit  <- list()
lista_pesos      <- list()
lista_cargas_rot <- list()

# ==============================================================================
# 1. BUCLE PRINCIPAL POR MODELO IMPUTADO (dep25_2l_pmm y dep25_rf_puro)
# ==============================================================================
for (mod in catalogo_modelos) {

  etiqueta <- mod$etiqueta
  ruta_pq  <- file.path(dir_parquets_dep_25, mod$pq_log)
  ruta_rds <- file.path(dir_parquets_dep_25, mod$rds)

  if (file.exists(ruta_pq)) {
    cat("\n====================================================================\n")
    cat("BLOQUE A — CARGANDO PARQUET LOG:", etiqueta, "->", basename(ruta_pq), "\n")
    df_long <- arrow::read_parquet(ruta_pq)
  } else if (file.exists(ruta_rds)) {
    cat("\n====================================================================\n")
    cat("BLOQUE A — CARGANDO MIDS RDS:", etiqueta, "->", basename(ruta_rds), "\n")
    fit_tmp <- readRDS(ruta_rds)
    df_long <- mice::complete(fit_tmp, action = "long", include = FALSE)
    rm(fit_tmp)
  } else {
    message("Omitido (no encontrado en disco): ", etiqueta)
    next
  }

  df_long <- as_tibble(df_long)
  faltantes_cols <- setdiff(vars_impe, colnames(df_long))
  if (length(faltantes_cols) > 0) {
    stop("Faltan variables IMPE en ", etiqueta, ": ", paste(faltantes_cols, collapse = ", "))
  }

  tiene_country <- "country" %in% colnames(df_long)
  if (!tiene_country) {
    df_long$country <- df_long$iso3c
  }

  imps  <- sort(unique(df_long$.imp))
  m_imp <- length(imps)
  cat("Imputaciones detectadas (m):", m_imp, "| Filas totales:", nrow(df_long), "\n")

  # ----------------------------------------------------------------------------
  # 1.1 TRANSFORMACIÓN 1: WINSORIZACIÓN UNIFORME [p2.5, p97.5] EN TODA LA MUESTRA
  # ----------------------------------------------------------------------------
  cat("-> [01] Aplicando winsorización uniforme [p2.5, p97.5] a las 20 variables...\n")

  df_win <- df_long
  aud_mat_inf <- matrix(NA_real_, nrow = m_imp, ncol = length(vars_impe),
                        dimnames = list(NULL, vars_impe))
  aud_mat_sup <- matrix(NA_real_, nrow = m_imp, ncol = length(vars_impe),
                        dimnames = list(NULL, vars_impe))
  aud_min_ori <- matrix(NA_real_, nrow = m_imp, ncol = length(vars_impe),
                        dimnames = list(NULL, vars_impe))
  aud_max_ori <- matrix(NA_real_, nrow = m_imp, ncol = length(vars_impe),
                        dimnames = list(NULL, vars_impe))
  aud_pct_inf <- matrix(NA_real_, nrow = m_imp, ncol = length(vars_impe),
                        dimnames = list(NULL, vars_impe))
  aud_pct_sup <- matrix(NA_real_, nrow = m_imp, ncol = length(vars_impe),
                        dimnames = list(NULL, vars_impe))

  for (k in seq_along(imps)) {
    idx_imp <- which(df_win$.imp == imps[k])
    for (v in vars_impe) {
      x_ori <- df_win[[v]][idx_imp]
      q_inf <- as.numeric(quantile(x_ori, probs = prob_win_inf, na.rm = TRUE, names = FALSE))
      q_sup <- as.numeric(quantile(x_ori, probs = prob_win_sup, na.rm = TRUE, names = FALSE))

      aud_mat_inf[k, v] <- q_inf
      aud_mat_sup[k, v] <- q_sup
      aud_min_ori[k, v] <- min(x_ori, na.rm = TRUE)
      aud_max_ori[k, v] <- max(x_ori, na.rm = TRUE)
      aud_pct_inf[k, v] <- mean(x_ori < q_inf, na.rm = TRUE) * 100
      aud_pct_sup[k, v] <- mean(x_ori > q_sup, na.rm = TRUE) * 100

      df_win[[v]][idx_imp] <- pmin(pmax(x_ori, q_inf), q_sup)
    }
  }

  # Guardar panel winsorizado (PARQUET + RDS)
  arrow::write_parquet(
    df_win,
    file.path(dir_pq_out, paste0("01_panel_winsorizado_", etiqueta, ".parquet"))
  )
  saveRDS(
    df_win,
    file.path(dir_rds_out, paste0("01_panel_winsorizado_", etiqueta, ".rds"))
  )

  # Auditoría de winsorización del modelo (PARQUET + RDS + CSV)
  df_aud_mod <- tibble(
    modelo          = etiqueta,
    variable        = vars_impe,
    min_original    = colMeans(aud_min_ori),
    p2_5_corte      = colMeans(aud_mat_inf),
    p97_5_corte     = colMeans(aud_mat_sup),
    max_original    = colMeans(aud_max_ori),
    pct_recorte_inf = round(colMeans(aud_pct_inf), 2),
    pct_recorte_sup = round(colMeans(aud_pct_sup), 2)
  )
  lista_win_audit[[etiqueta]] <- df_aud_mod

  arrow::write_parquet(
    df_aud_mod,
    file.path(dir_pq_out, paste0("02_auditoria_winsorizacion_", etiqueta, ".parquet"))
  )
  saveRDS(
    df_aud_mod,
    file.path(dir_rds_out, paste0("02_auditoria_winsorizacion_", etiqueta, ".rds"))
  )

  # ----------------------------------------------------------------------------
  # 1.2 CÁLCULO 2 (PASO 4b OCDE): CORRELACIONES RUBIN (FISHER-Z) SOBRE PANEL
  #     WINSORIZADO Y ALFA DE CRONBACH POR DIMENSIÓN E INDICADOR
  # ----------------------------------------------------------------------------
  cat("-> [02] Calculando correlaciones Rubin (Fisher-z) y Alfa de Cronbach...\n")

  lista_R_rubin <- list()
  lista_R_largo <- list()

  for (nom_dim in names(dimensiones)) {
    vars_d <- dimensiones[[nom_dim]]
    p_d    <- length(vars_d)

    Z_acum        <- matrix(0, nrow = p_d, ncol = p_d, dimnames = list(vars_d, vars_d))
    alphas_imp    <- numeric(m_imp)
    alpha_del_mat <- matrix(NA_real_, nrow = m_imp, ncol = p_d, dimnames = list(NULL, vars_d))
    cor_rest_mat  <- matrix(NA_real_, nrow = m_imp, ncol = p_d, dimnames = list(NULL, vars_d))

    for (k in seq_along(imps)) {
      idx_imp <- which(df_win$.imp == imps[k])
      X_d <- as.matrix(df_win[idx_imp, vars_d])
      R_k <- cor(X_d, use = "pairwise.complete.obs")

      R_clip <- pmin(pmax(R_k, -0.999999), 0.999999)
      Z_k <- atanh(R_clip)
      diag(Z_k) <- 0
      Z_acum <- Z_acum + Z_k

      # Alfa de Cronbach estandarizado (OCDE 2008 §4.2, eq. 6)
      alphas_imp[k] <- (p_d / (p_d - 1)) * (1 - p_d / sum(R_k))

      # Diagnóstico por ítem: alfa si se elimina y correlación ítem-resto
      X_std <- scale(X_d)
      for (j in seq_len(p_d)) {
        R_sin_j <- R_k[-j, -j, drop = FALSE]
        p_sub   <- p_d - 1
        alpha_del_mat[k, j] <- (p_sub / (p_sub - 1)) * (1 - p_sub / sum(R_sin_j))

        score_resto <- rowMeans(X_std[, -j, drop = FALSE])
        cor_rest_mat[k, j] <- cor(X_std[, j], score_resto)
      }
    }

    R_rubin <- tanh(Z_acum / m_imp)
    diag(R_rubin) <- 1
    lista_R_rubin[[nom_dim]] <- R_rubin

    df_R_d <- as_tibble(R_rubin, rownames = "var_1") %>%
      pivot_longer(cols = -var_1, names_to = "var_2", values_to = "cor_rubin") %>%
      mutate(modelo = etiqueta, dimension = nom_dim, .before = 1)
    lista_R_largo[[nom_dim]] <- df_R_d

    lista_alpha_dim[[paste0(etiqueta, "_", nom_dim)]] <- tibble(
      modelo            = etiqueta,
      dimension         = nom_dim,
      n_indicadores     = p_d,
      cronbach_alpha    = round(mean(alphas_imp), 4),
      sd_entre_imp      = round(sd(alphas_imp), 4),
      cor_media_pares   = round(mean(R_rubin[upper.tri(R_rubin)]), 4),
      cumple_umbral_070 = mean(alphas_imp) >= 0.70
    )

    lista_alpha_item[[paste0(etiqueta, "_", nom_dim)]] <- tibble(
      modelo              = etiqueta,
      dimension           = nom_dim,
      variable            = vars_d,
      alpha_dimension     = round(mean(alphas_imp), 4),
      alpha_si_se_elimina = round(colMeans(alpha_del_mat), 4),
      delta_alpha         = round(colMeans(alpha_del_mat) - mean(alphas_imp), 4),
      cor_item_resto      = round(colMeans(cor_rest_mat), 4)
    )
  }

  # Guardar correlaciones Rubin sobre datos winsorizados (PARQUET + RDS)
  df_R_all_mod <- bind_rows(lista_R_largo)
  arrow::write_parquet(
    df_R_all_mod,
    file.path(dir_pq_out, paste0("03_correlaciones_rubin_win_", etiqueta, ".parquet"))
  )
  saveRDS(
    list(tabla_larga = df_R_all_mod, matrices = lista_R_rubin),
    file.path(dir_rds_out, paste0("03_correlaciones_rubin_win_", etiqueta, ".rds"))
  )

  # ----------------------------------------------------------------------------
  # 1.3 CÁLCULO 3 (PASO 6a OCDE): PESOS PCA + ROTACIÓN VARIMAX (NICOLETTI 2000)
  #     Implementación exacta de OCDE (2008, §6.1, Tablas 17-18, pp. 89-91)
  # ----------------------------------------------------------------------------
  cat("-> [03] Calculando pesos objetivos PCA-Varimax (Nicoletti et al., 2000)...\n")

  pesos_dim_lista   <- list()
  objetos_pca_mod   <- list()
  lista_pesos_mod   <- list()
  lista_cargas_mod  <- list()

  for (nom_dim in names(dimensiones)) {
    vars_d  <- dimensiones[[nom_dim]]
    p_d     <- length(vars_d)
    R_rubin <- lista_R_rubin[[nom_dim]]

    eig     <- eigen(R_rubin, symmetric = TRUE)
    autoval <- eig$values
    autovec <- eig$vectors
    rownames(autovec) <- vars_d

    # Criterio de Kaiser (autovalor > 1; mínimo 1 factor)
    k_ret <- sum(autoval > 1)
    if (k_ret < 1) k_ret <- 1

    # Cargas factoriales no rotadas: L = V * sqrt(lambda)
    L_raw <- autovec[, 1:k_ret, drop = FALSE] %*%
      diag(sqrt(autoval[1:k_ret]), nrow = k_ret, ncol = k_ret)
    rownames(L_raw) <- vars_d
    colnames(L_raw) <- paste0("F", seq_len(k_ret))

    # Rotación ortogonal Varimax cuando hay >= 2 factores retenidos
    if (k_ret >= 2) {
      rot   <- stats::varimax(L_raw, normalize = FALSE)
      L_rot <- unclass(rot$loadings)
      rownames(L_rot) <- vars_d
      colnames(L_rot) <- paste0("F", seq_len(k_ret))
    } else {
      rot   <- NULL
      L_rot <- L_raw
    }

    # Cargas al cuadrado, varianza explicada y escalado a suma 1 por factor
    L2            <- L_rot^2
    var_factor    <- colSums(L2)
    var_total_ret <- sum(var_factor)
    share_factor  <- var_factor / var_total_ret
    U_mat         <- sweep(L2, 2, var_factor, FUN = "/")

    # Asignar cada indicador al factor donde presenta su mayor carga^2
    factor_dom <- apply(L2, 1, which.max)
    u_dom      <- numeric(p_d)
    e_dom      <- numeric(p_d)
    w_raw      <- numeric(p_d)

    for (j in seq_len(p_d)) {
      fk       <- factor_dom[j]
      u_dom[j] <- U_mat[j, fk]
      e_dom[j] <- share_factor[fk]
      w_raw[j] <- u_dom[j] * e_dom[j]
    }

    w_norm <- w_raw / sum(w_raw)
    names(w_norm) <- vars_d
    pesos_dim_lista[[nom_dim]] <- w_norm

    objetos_pca_mod[[nom_dim]] <- list(
      R_rubin      = R_rubin,
      eigen        = eig,
      k_ret        = k_ret,
      L_raw        = L_raw,
      varimax      = rot,
      L_rot        = L_rot,
      L2           = L2,
      U_mat        = U_mat,
      share_factor = share_factor,
      pesos_norm   = w_norm
    )

    df_pesos_d <- tibble(
      modelo                = etiqueta,
      dimension             = nom_dim,
      variable              = vars_d,
      n_factores_retenidos  = k_ret,
      var_acum_retenida_pct = round((var_total_ret / p_d) * 100, 2),
      factor_asignado       = paste0("F", factor_dom),
      carga_rotada_max      = round(L_rot[cbind(seq_len(p_d), factor_dom)], 4),
      carga2_max            = round(L2[cbind(seq_len(p_d), factor_dom)], 4),
      peso_en_factor_u      = round(u_dom, 4),
      peso_del_factor_e     = round(e_dom, 4),
      peso_pca_varimax      = round(w_norm, 6),
      peso_pca_varimax_pct  = round(w_norm * 100, 2),
      peso_igual_pct        = round((1 / p_d) * 100, 2),
      peso_global_impe_pct  = round((w_norm / 3) * 100, 2)
    )
    lista_pesos[[paste0(etiqueta, "_", nom_dim)]] <- df_pesos_d
    lista_pesos_mod[[nom_dim]] <- df_pesos_d

    df_cargas_d <- as_tibble(round(L_rot, 4), rownames = "variable") %>%
      mutate(
        modelo      = etiqueta,
        dimension   = nom_dim,
        comunalidad = round(rowSums(L2), 4),
        .before = 1
      )
    lista_cargas_rot[[paste0(etiqueta, "_", nom_dim)]] <- df_cargas_d
    lista_cargas_mod[[nom_dim]] <- df_cargas_d
  }

  # Guardar cargas rotadas, objetos PCA-Varimax y pesos por modelo (PARQUET + RDS)
  df_cargas_mod_all <- bind_rows(lista_cargas_mod)
  df_pesos_mod_all  <- bind_rows(lista_pesos_mod)

  arrow::write_parquet(
    df_cargas_mod_all,
    file.path(dir_pq_out, paste0("06_cargas_rotadas_varimax_", etiqueta, ".parquet"))
  )
  saveRDS(
    list(cargas_tabla = df_cargas_mod_all, objetos_pca_varimax = objetos_pca_mod),
    file.path(dir_rds_out, paste0("06_cargas_rotadas_varimax_", etiqueta, ".rds"))
  )

  arrow::write_parquet(
    df_pesos_mod_all,
    file.path(dir_pq_out, paste0("07_pesos_pca_varimax_ocde_", etiqueta, ".parquet"))
  )
  saveRDS(
    df_pesos_mod_all,
    file.path(dir_rds_out, paste0("07_pesos_pca_varimax_ocde_", etiqueta, ".rds"))
  )

  # ----------------------------------------------------------------------------
  # 1.4 TRANSFORMACIÓN 4 (PASO 5 OCDE) + CÁLCULO 5 (PASO 6b OCDE):
  #     NORMALIZACIÓN GLOBAL [1, 100] Y Z-SCORE + CÁLCULO DEL IMPE POR .imp
  # ----------------------------------------------------------------------------
  cat("-> [04-05] Normalizando [1, 100] y Z-score y calculando IMPE (.imp = 1..", m_imp, ")...\n", sep = "")

  lista_norm_imp   <- list()
  lista_scores_imp <- list()

  w_prod <- pesos_dim_lista[["Productiva"]]
  w_fin  <- pesos_dim_lista[["Financiera"]]
  w_tech <- pesos_dim_lista[["Tecnologica"]]

  for (k in seq_along(imps)) {
    imp_id <- imps[k]
    df_k   <- df_win %>% filter(.imp == imp_id)

    mat_mm <- matrix(NA_real_, nrow = nrow(df_k), ncol = length(vars_impe),
                     dimnames = list(NULL, vars_impe))
    mat_z  <- matrix(NA_real_, nrow = nrow(df_k), ncol = length(vars_impe),
                     dimnames = list(NULL, vars_impe))

    for (v in vars_impe) {
      xv      <- df_k[[v]]
      vmin    <- min(xv, na.rm = TRUE)
      vmax    <- max(xv, na.rm = TRUE)
      rango_v <- vmax - vmin

      if (rango_v > 0) {
        mat_mm[, v] <- min_escala + (max_escala - min_escala) * (xv - vmin) / rango_v
      } else {
        mat_mm[, v] <- (min_escala + max_escala) / 2
      }
      mat_z[, v] <- as.numeric(scale(xv))
    }

    # Guardar tabla normalizada de la imputación k (prefijos mm_ y z_)
    df_mm_k <- as_tibble(mat_mm)
    colnames(df_mm_k) <- paste0("mm_", vars_impe)
    df_z_k  <- as_tibble(mat_z)
    colnames(df_z_k)  <- paste0("z_", vars_impe)

    lista_norm_imp[[k]] <- bind_cols(
      tibble(
        modelo  = etiqueta,
        .imp    = imp_id,
        iso3c   = df_k$iso3c,
        country = df_k$country,
        year    = df_k$year
      ),
      df_mm_k,
      df_z_k
    )

    # Nivel 1: Subíndices por dimensión (lineal ponderado por PCA-Varimax)
    sub_prod <- as.numeric(mat_mm[, names(w_prod), drop = FALSE] %*% w_prod)
    sub_fin  <- as.numeric(mat_mm[, names(w_fin),  drop = FALSE] %*% w_fin)
    sub_tech <- as.numeric(mat_mm[, names(w_tech), drop = FALSE] %*% w_tech)

    # Subíndices alternativos: pesos iguales y Z-score (para Bloque B)
    sub_prod_ew <- rowMeans(mat_mm[, names(w_prod), drop = FALSE])
    sub_fin_ew  <- rowMeans(mat_mm[, names(w_fin),  drop = FALSE])
    sub_tech_ew <- rowMeans(mat_mm[, names(w_tech), drop = FALSE])

    sub_prod_z  <- as.numeric(mat_z[, names(w_prod), drop = FALSE] %*% w_prod)
    sub_fin_z   <- as.numeric(mat_z[, names(w_fin),  drop = FALSE] %*% w_fin)
    sub_tech_z  <- as.numeric(mat_z[, names(w_tech), drop = FALSE] %*% w_tech)

    # Nivel 2: IMPE Principal (geométrica con pesos iguales 1/3 por dimensión)
    impe_geom    <- (sub_prod * sub_fin * sub_tech)^(1 / 3)

    # Agregaciones alternativas para comparación y Paso 7 (Bloque B)
    impe_lin     <- (sub_prod + sub_fin + sub_tech) / 3
    impe_ew_geom <- (sub_prod_ew * sub_fin_ew * sub_tech_ew)^(1 / 3)
    impe_z_lin   <- (sub_prod_z + sub_fin_z + sub_tech_z) / 3

    df_res_k <- tibble(
      modelo       = etiqueta,
      .imp         = imp_id,
      iso3c        = df_k$iso3c,
      country      = df_k$country,
      year         = df_k$year,
      sub_prod     = sub_prod,
      sub_fin      = sub_fin,
      sub_tech     = sub_tech,
      sub_prod_ew  = sub_prod_ew,
      sub_fin_ew   = sub_fin_ew,
      sub_tech_ew  = sub_tech_ew,
      sub_prod_z   = sub_prod_z,
      sub_fin_z    = sub_fin_z,
      sub_tech_z   = sub_tech_z,
      impe_geom    = impe_geom,
      impe_lin     = impe_lin,
      impe_ew_geom = impe_ew_geom,
      impe_z_lin   = impe_z_lin
    ) %>%
      group_by(year) %>%
      mutate(
        rango_geom = rank(-impe_geom, ties.method = "average"),
        rango_lin  = rank(-impe_lin,  ties.method = "average")
      ) %>%
      ungroup()

    lista_scores_imp[[k]] <- df_res_k
  }

  # Guardar panel normalizado [1, 100] + Z-score por imputación (PARQUET + RDS)
  df_norm_all <- bind_rows(lista_norm_imp)
  arrow::write_parquet(
    df_norm_all,
    file.path(dir_pq_out, paste0("08_panel_normalizado_mm_z_", etiqueta, ".parquet"))
  )
  saveRDS(
    df_norm_all,
    file.path(dir_rds_out, paste0("08_panel_normalizado_mm_z_", etiqueta, ".rds"))
  )
  rm(df_norm_all, lista_norm_imp)

  # Guardar IMPE y subíndices por imputación .imp = 1..25 (PARQUET + RDS)
  df_imp_all <- bind_rows(lista_scores_imp)
  arrow::write_parquet(
    df_imp_all,
    file.path(dir_pq_out, paste0("09_impe_por_imp_", etiqueta, ".parquet"))
  )
  saveRDS(
    df_imp_all,
    file.path(dir_rds_out, paste0("09_impe_por_imp_", etiqueta, ".rds"))
  )

  # ----------------------------------------------------------------------------
  # 1.5 CÁLCULO 6: COMBINACIÓN POR REGLAS DE RUBIN (m = 25) Y RANKINGS
  # ----------------------------------------------------------------------------
  cat("-> [06] Combinando puntajes y rankings vía Reglas de Rubin (m =", m_imp, ")...\n")

  t_crit       <- qt(0.975, df = m_imp - 1)
  factor_rubin <- 1 + 1 / m_imp

  df_rubin <- df_imp_all %>%
    group_by(modelo, iso3c, country, year) %>%
    summarise(
      # Puntaje principal IMPE (Híbrido: Lineal PCA-Varimax -> Geométrico)
      impe_geom_mean    = mean(impe_geom),
      impe_geom_B       = var(impe_geom),
      impe_geom_se      = sqrt(factor_rubin * var(impe_geom)),
      impe_geom_ic_inf  = mean(impe_geom) - t_crit * sqrt(factor_rubin * var(impe_geom)),
      impe_geom_ic_sup  = mean(impe_geom) + t_crit * sqrt(factor_rubin * var(impe_geom)),

      # Subíndices por dimensión (media y EE de Rubin)
      sub_prod_mean     = mean(sub_prod),
      sub_prod_se       = sqrt(factor_rubin * var(sub_prod)),
      sub_fin_mean      = mean(sub_fin),
      sub_fin_se        = sqrt(factor_rubin * var(sub_fin)),
      sub_tech_mean     = mean(sub_tech),
      sub_tech_se       = sqrt(factor_rubin * var(sub_tech)),

      # Comparativos (lineal, pesos iguales, Z-score)
      impe_lin_mean     = mean(impe_lin),
      impe_ew_geom_mean = mean(impe_ew_geom),
      impe_z_lin_mean   = mean(impe_z_lin),

      # Distribución del ranking entre las m = 25 imputaciones
      rango_geom_medio  = mean(rango_geom),
      rango_geom_med    = median(rango_geom),
      rango_geom_p05    = as.numeric(quantile(rango_geom, 0.05)),
      rango_geom_p95    = as.numeric(quantile(rango_geom, 0.95)),
      rango_geom_min    = min(rango_geom),
      rango_geom_max    = max(rango_geom),
      rango_lin_medio   = mean(rango_lin),
      .groups = "drop"
    ) %>%
    group_by(year) %>%
    mutate(
      rango_impe_geom    = rank(-impe_geom_mean, ties.method = "average"),
      rango_impe_lin     = rank(-impe_lin_mean,  ties.method = "average"),
      dif_rango_geom_lin = rango_impe_geom - rango_impe_lin
    ) %>%
    ungroup() %>%
    arrange(year, rango_impe_geom)

  # Guardar panel final combinado Rubin (PARQUET + RDS + CSV)
  arrow::write_parquet(
    df_rubin,
    file.path(dir_pq_out, paste0("10_impe_panel_rubin_", etiqueta, ".parquet"))
  )
  saveRDS(
    df_rubin,
    file.path(dir_rds_out, paste0("10_impe_panel_rubin_", etiqueta, ".rds"))
  )
  write.csv(
    df_rubin,
    file.path(dir_tablas, paste0("10_impe_panel_rubin_", etiqueta, ".csv")),
    row.names = FALSE
  )

  # Ranking último año disponible (PARQUET + RDS + CSV)
  anio_max <- max(df_rubin$year, na.rm = TRUE)
  df_rank_ultimo <- df_rubin %>%
    filter(year == anio_max) %>%
    arrange(rango_impe_geom)

  arrow::write_parquet(
    df_rank_ultimo,
    file.path(dir_pq_out, paste0("11_ranking_impe_", anio_max, "_", etiqueta, ".parquet"))
  )
  saveRDS(
    df_rank_ultimo,
    file.path(dir_rds_out, paste0("11_ranking_impe_", anio_max, "_", etiqueta, ".rds"))
  )
  write.csv(
    df_rank_ultimo,
    file.path(dir_tablas, paste0("11_ranking_impe_", anio_max, "_", etiqueta, ".csv")),
    row.names = FALSE
  )

  # Ranking promedio histórico 1995-2024 (PARQUET + RDS + CSV)
  df_rank_hist <- df_imp_all %>%
    group_by(modelo, .imp, iso3c, country) %>%
    summarise(
      impe_geom_hist = mean(impe_geom),
      impe_lin_hist  = mean(impe_lin),
      sub_prod_hist  = mean(sub_prod),
      sub_fin_hist   = mean(sub_fin),
      sub_tech_hist  = mean(sub_tech),
      .groups = "drop"
    ) %>%
    group_by(modelo, .imp) %>%
    mutate(rango_hist = rank(-impe_geom_hist, ties.method = "average")) %>%
    ungroup() %>%
    group_by(modelo, iso3c, country) %>%
    summarise(
      impe_geom_1995_2024 = round(mean(impe_geom_hist), 3),
      impe_geom_se_rubin  = round(sqrt(factor_rubin * var(impe_geom_hist)), 3),
      impe_lin_1995_2024  = round(mean(impe_lin_hist), 3),
      sub_prod_1995_2024  = round(mean(sub_prod_hist), 3),
      sub_fin_1995_2024   = round(mean(sub_fin_hist), 3),
      sub_tech_1995_2024  = round(mean(sub_tech_hist), 3),
      rango_medio_imp     = round(mean(rango_hist), 2),
      rango_p05           = round(as.numeric(quantile(rango_hist, 0.05)), 2),
      rango_p95           = round(as.numeric(quantile(rango_hist, 0.95)), 2),
      .groups = "drop"
    ) %>%
    mutate(rango_final_1995_2024 = rank(-impe_geom_1995_2024, ties.method = "average")) %>%
    arrange(rango_final_1995_2024)

  arrow::write_parquet(
    df_rank_hist,
    file.path(dir_pq_out, paste0("12_ranking_impe_historico_1995_2024_", etiqueta, ".parquet"))
  )
  saveRDS(
    df_rank_hist,
    file.path(dir_rds_out, paste0("12_ranking_impe_historico_1995_2024_", etiqueta, ".rds"))
  )
  write.csv(
    df_rank_hist,
    file.path(dir_tablas, paste0("12_ranking_impe_historico_1995_2024_", etiqueta, ".csv")),
    row.names = FALSE
  )

  # Resumen en consola del Top 10 del último año
  cat("\n--- TOP 10 IMPE (", anio_max, ") — ", etiqueta, " ---\n", sep = "")
  print(
    df_rank_ultimo %>%
      select(rango_impe_geom, iso3c, country, impe_geom_mean, impe_geom_se,
             sub_prod_mean, sub_fin_mean, sub_tech_mean) %>%
      mutate(across(where(is.numeric), ~ round(.x, 2))) %>%
      head(10)
  )

  # ----------------------------------------------------------------------------
  # 1.6 GRÁFICOS DIAGNÓSTICOS DEL BLOQUE A
  # ----------------------------------------------------------------------------
  cat("-> Generando gráficos diagnósticos para", etiqueta, "...\n")

  p_pesos <- ggplot(
    df_pesos_mod_all,
    aes(x = reorder(variable, peso_pca_varimax_pct), y = peso_pca_varimax_pct, fill = dimension)
  ) +
    geom_col(alpha = 0.9) +
    geom_hline(aes(yintercept = peso_igual_pct), linetype = "dashed", color = "#333333", linewidth = 0.6) +
    geom_text(aes(label = paste0(peso_pca_varimax_pct, "%")), hjust = -0.15, size = 3) +
    coord_flip() +
    facet_wrap(~ dimension, scales = "free_y", ncol = 1) +
    scale_fill_manual(values = colores_dim) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
    labs(
      title = paste0("Pesos PCA-Varimax por dimensión (OCDE 2008) — ", etiqueta),
      subtitle = "Línea punteada = peso igualitario (1/p) dentro de cada dimensión",
      x = NULL,
      y = "Peso dentro de la dimensión (%)"
    ) +
    theme_minimal(base_size = 11) +
    theme(legend.position = "none", strip.text = element_text(face = "bold"))

  ggsave(
    file.path(dir_plots, paste0("01_pesos_pca_varimax_", etiqueta, ".png")),
    plot = p_pesos, width = 9, height = 9, dpi = 300, bg = "white"
  )

  n_tot_paises <- nrow(df_rank_ultimo)
  df_extremos <- bind_rows(
    df_rank_ultimo %>% slice_head(n = min(20, n_tot_paises)) %>% mutate(grupo = "Top 20"),
    df_rank_ultimo %>% slice_tail(n = min(20, n_tot_paises)) %>% mutate(grupo = "Últimos 20")
  ) %>%
    mutate(etiqueta_pais = paste0("#", round(rango_impe_geom), " ", iso3c))

  p_rank <- ggplot(
    df_extremos,
    aes(x = reorder(etiqueta_pais, impe_geom_mean), y = impe_geom_mean, color = grupo)
  ) +
    geom_errorbar(aes(ymin = impe_geom_ic_inf, ymax = impe_geom_ic_sup), width = 0.3, linewidth = 0.6) +
    geom_point(size = 2.5) +
    coord_flip() +
    facet_wrap(~ grupo, scales = "free_y") +
    scale_color_manual(values = c("Top 20" = "#0F6E6E", "Últimos 20" = "#B84A27")) +
    labs(
      title = paste0("IMPE ", anio_max, ": Top 20 y Últimos 20 con IC 95% de Rubin — ", etiqueta),
      subtitle = "Agregación híbrida OCDE: lineal PCA-Varimax intradimensión + geométrica entre dimensiones [1, 100]",
      x = NULL,
      y = "Puntaje IMPE (escala 1 - 100)"
    ) +
    theme_minimal(base_size = 10) +
    theme(legend.position = "none", strip.text = element_text(face = "bold"))

  ggsave(
    file.path(dir_plots, paste0("02_ranking_impe_", anio_max, "_top20_bot20_", etiqueta, ".png")),
    plot = p_rank, width = 11, height = 7, dpi = 300, bg = "white"
  )

  cor_gl <- cor(df_rank_ultimo$impe_geom_mean, df_rank_ultimo$impe_lin_mean, method = "spearman")
  df_rank_ultimo <- df_rank_ultimo %>%
    mutate(penalizacion_geom = impe_lin_mean - impe_geom_mean)

  p_gl <- ggplot(df_rank_ultimo, aes(x = impe_lin_mean, y = impe_geom_mean)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#666666") +
    geom_point(aes(color = penalizacion_geom), size = 2.6, alpha = 0.85) +
    geom_text(
      data = df_rank_ultimo %>% arrange(desc(penalizacion_geom)) %>% slice_head(n = 10),
      aes(label = iso3c), vjust = -0.7, size = 3, color = "#222222"
    ) +
    scale_color_gradient(low = "#0F6E6E", high = "#B84A27", name = "Penalización\n(Lin - Geom)") +
    labs(
      title = paste0("IMPE Geométrico vs. Lineal (", anio_max, ") — ", etiqueta),
      subtitle = paste0("Spearman rho = ", round(cor_gl, 4),
                        " | Etiquetados: los 10 países más penalizados por desequilibrio entre dimensiones"),
      x = "IMPE Lineal (compensación total)",
      y = "IMPE Geométrico (compensación parcial — OCDE)"
    ) +
    theme_minimal(base_size = 11)

  ggsave(
    file.path(dir_plots, paste0("03_comparacion_geom_vs_lin_", etiqueta, ".png")),
    plot = p_gl, width = 9, height = 6.5, dpi = 300, bg = "white"
  )
}

# ==============================================================================
# 2. EXPORTAR TABLAS CONSOLIDADAS (PARQUET + RDS + CSV)
# ==============================================================================
df_alpha_dim  <- bind_rows(lista_alpha_dim)
df_alpha_item <- bind_rows(lista_alpha_item)
df_win_audit  <- bind_rows(lista_win_audit)
df_pesos_all  <- bind_rows(lista_pesos)
df_cargas_all <- bind_rows(lista_cargas_rot)

tablas_consolidadas <- list(
  "02_auditoria_winsorizacion_todos"   = df_win_audit,
  "04_cronbach_alpha_dimensiones"      = df_alpha_dim,
  "05_cronbach_alpha_por_indicador"    = df_alpha_item,
  "06_cargas_rotadas_varimax_todos"    = df_cargas_all,
  "07_pesos_pca_varimax_ocde_todos"    = df_pesos_all
)

for (nom_tab in names(tablas_consolidadas)) {
  df_tmp <- tablas_consolidadas[[nom_tab]]
  arrow::write_parquet(df_tmp, file.path(dir_pq_out,  paste0(nom_tab, ".parquet")))
  saveRDS(df_tmp,              file.path(dir_rds_out, paste0(nom_tab, ".rds")))
  write.csv(df_tmp,            file.path(dir_tablas,  paste0(nom_tab, ".csv")), row.names = FALSE)
}

cat("\n====================================================================\n")
cat("BLOQUE A FINALIZADO CON TRAZABILIDAD COMPLETA (PARQUET + RDS + CSV)\n")
cat("Parquets   :", dir_pq_out, "\n")
cat("RDS        :", dir_rds_out, "\n")
cat("Tablas CSV :", dir_tablas, "\n")
cat("Gráficos   :", dir_plots, "\n")
cat("====================================================================\n")
cat("\n=== RESUMEN ALFA DE CRONBACH POR DIMENSIÓN ===\n")
print(df_alpha_dim)
