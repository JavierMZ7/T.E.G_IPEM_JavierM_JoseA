# ==============================================================================
# IMPE 1995-2024 — ESTUDIO DE CASO FUERA DE MUESTRA: VENEZUELA (VEN)
# PROYECCIÓN CON PARÁMETROS CONGELADOS DEL MODELO ÓPTIMO (dep25_2l_pmm)
# CON TRAZABILIDAD COMPLETA (PARQUET + RDS EN CADA TRANSFORMACIÓN Y CÁLCULO)
# ==============================================================================
# Qué hace este script sin alterar el ranking ni los pesos de los 75 países:
#   1. Congela los parámetros exactos del Bloque A (dep25_2l_pmm):
#        - Cortes globales de winsorización [P2.5, P97.5] (1995-2024).
#        - Pesos objetivos PCA-Varimax por dimensión (Nicoletti et al., 2000).
#   2. Evalúa a Venezuela (iso3c == "VEN") por DOS vías complementarias:
#        - Vía A (Imputación múltiple): proyecta las m = 25 imputaciones de VEN
#          desde el panel completo imputado (completo_rf o completo_pmm) usando
#          los cortes y pesos congelados de dep25_2l_pmm, combinando vía Reglas
#          de Rubin (media, EE e IC 95% anual).
#        - Vía B (Solo datos observados): calcula la cobertura real de datos
#          año por año (1995-2024) y estima el IMPE observacional reponderando
#          proporcionalmente los indicadores realmente disponibles en cada pilar.
#   3. Calcula el rango virtual de Venezuela frente a los 75 países de dep25
#      (escala 1 a 76) y compara su trayectoria contra América Latina.
#   4. Guarda cada tabla en PARQUETS/, RDS/ y TABLAS/ (CSV) + 3 gráficos PNG.
# ==============================================================================

library(tidyverse)
library(arrow)
library(mice)

# ==============================================================================
# 0. DIRECTORIOS E INSUMOS CONGELADOS DEL BLOQUE A (dep25_2l_pmm)
# ==============================================================================
dir_bloqueA_pq <- "DATA/Outputs/Outputs NEW 1.1/IMPE_OCDE/BLOQUE_A/PARQUETS"
dir_out        <- "DATA/Outputs/Outputs NEW 1.1/IMPE_OCDE/CASO_VENEZUELA"
dir_tablas     <- file.path(dir_out, "TABLAS")
dir_pq_out     <- file.path(dir_out, "PARQUETS")
dir_rds_out    <- file.path(dir_out, "RDS")
dir_plots      <- file.path(dir_out, "PLOTS")

for (d in c(dir_out, dir_tablas, dir_pq_out, dir_rds_out, dir_plots)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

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

colores_dim <- c(
  "Productiva"  = "#0F6E6E",
  "Financiera"  = "#B84A27",
  "Tecnologica" = "#2B59C3"
)

# Cargar parámetros congelados de dep25_2l_pmm
cat("Cargando parámetros congelados del modelo óptimo (dep25_2l_pmm)...\n")
df_win_ref   <- arrow::read_parquet(file.path(dir_bloqueA_pq, "02_auditoria_winsorizacion_dep25_2l_pmm.parquet"))
df_pesos_ref <- arrow::read_parquet(file.path(dir_bloqueA_pq, "07_pesos_pca_varimax_ocde_dep25_2l_pmm.parquet"))
df_rubin_ref <- arrow::read_parquet(file.path(dir_bloqueA_pq, "10_impe_panel_rubin_dep25_2l_pmm.parquet"))

p_inf <- df_win_ref$p2_5_corte
names(p_inf) <- df_win_ref$variable
p_sup <- df_win_ref$p97_5_corte
names(p_sup) <- df_win_ref$variable

w_ref <- df_pesos_ref$peso_pca_varimax
names(w_ref) <- df_pesos_ref$variable

# ==============================================================================
# 1. LOCALIZAR AUTOMÁTICAMENTE LOS DATOS DE VENEZUELA (PANEL COMPLETO)
# ==============================================================================
cat("Buscando panel completo imputado (mids .rds o parquet log) con Venezuela (VEN)...\n")

carpetas_busqueda <- c(
  "DATA/PARQUETS/PARQUETS_PAISES_COPLETOS/INTERPOLADO_3_ANOS/MICE",
  "DATA/PARQUETS/PARQUETS_PAISES_COMPLETOS/INTERPOLADO_3_ANOS/MICE",
  "DATA/PARQUETS"
)
carpetas_busqueda <- unique(carpetas_busqueda[dir.exists(carpetas_busqueda)])

candidatos_rds <- c("panel_interp3_rf_mids.rds", "panel_interp3_pmm_mids.rds")
candidatos_pq  <- c("panel_interp3_rf_m25_long_log.parquet", "panel_interp3_pmm_m25_long_log.parquet")

ruta_rds_ven <- NULL
for (carp in carpetas_busqueda) {
  for (f in candidatos_rds) {
    cand <- file.path(carp, f)
    if (file.exists(cand)) {
      ruta_rds_ven <- cand
      break
    }
  }
  if (!is.null(ruta_rds_ven)) break
}

ruta_pq_ven <- NULL
if (is.null(ruta_rds_ven)) {
  for (carp in carpetas_busqueda) {
    for (f in candidatos_pq) {
      cand <- file.path(carp, f)
      if (file.exists(cand)) {
        ruta_pq_ven <- cand
        break
      }
    }
    if (!is.null(ruta_pq_ven)) break
  }
}

df_ven_obs <- NULL
if (!is.null(ruta_rds_ven)) {
  cat("-> Leyendo objeto mids completo:", ruta_rds_ven, "\n")
  fit_comp   <- readRDS(ruta_rds_ven)
  df_ven_obs <- as_tibble(fit_comp$data) %>% filter(iso3c == "VEN") %>% arrange(year)
  df_ven_imp <- as_tibble(mice::complete(fit_comp, action = "long", include = FALSE)) %>%
    filter(iso3c == "VEN") %>%
    arrange(.imp, year)
  fuente_ven <- basename(ruta_rds_ven)
  rm(fit_comp)
} else if (!is.null(ruta_pq_ven)) {
  cat("-> Leyendo parquet completo:", ruta_pq_ven, "\n")
  df_ven_imp <- arrow::read_parquet(ruta_pq_ven) %>%
    as_tibble() %>%
    filter(iso3c == "VEN") %>%
    arrange(.imp, year)
  fuente_ven <- basename(ruta_pq_ven)
} else {
  stop("No se encontró panel_interp3_rf_mids.rds ni panel_interp3_rf_m25_long_log.parquet en DATA/PARQUETS/.")
}

if (nrow(df_ven_imp) == 0) {
  stop("No se encontraron registros con iso3c == 'VEN' en ", fuente_ven)
}

# ==============================================================================
# 2. VÍA B: AUDITORÍA DE COBERTURA OBSERVADA E IMPE OBSERVACIONAL REPONDERADO
# ==============================================================================
cat("\n-> [01] Auditando cobertura real de indicadores observados de Venezuela (1995-2024)...\n")

if (!is.null(df_ven_obs) && nrow(df_ven_obs) > 0) {
  lista_cov <- list()
  for (i in seq_len(nrow(df_ven_obs))) {
    fila <- df_ven_obs[i, ]
    yr   <- fila$year

    # Conteo de observados por dimensión
    obs_p <- sum(!is.na(as.numeric(fila[dimensiones$Productiva])))
    obs_f <- sum(!is.na(as.numeric(fila[dimensiones$Financiera])))
    obs_t <- sum(!is.na(as.numeric(fila[dimensiones$Tecnologica])))
    obs_tot <- obs_p + obs_f + obs_t

    # Normalizar indicadores observados usando cortes congelados [p2.5, p97.5]
    vals_mm <- rep(NA_real_, length(vars_impe))
    names(vals_mm) <- vars_impe
    for (v in vars_impe) {
      xv <- as.numeric(fila[[v]])
      if (!is.na(xv)) {
        xw <- min(max(xv, p_inf[[v]]), p_sup[[v]])
        rv <- p_sup[[v]] - p_inf[[v]]
        vals_mm[[v]] <- if (rv > 0) 1 + 99 * (xw - p_inf[[v]]) / rv else 50.5
      }
    }

    # Subíndices observacionales con reponderación proporcional si hay >= 1 dato en el pilar
    sp_obs <- NA_real_
    if (obs_p > 0) {
      vp <- dimensiones$Productiva[!is.na(vals_mm[dimensiones$Productiva])]
      wp <- w_ref[vp] / sum(w_ref[vp])
      sp_obs <- sum(vals_mm[vp] * wp)
    }

    sf_obs <- NA_real_
    if (obs_f > 0) {
      vf <- dimensiones$Financiera[!is.na(vals_mm[dimensiones$Financiera])]
      wf <- w_ref[vf] / sum(w_ref[vf])
      sf_obs <- sum(vals_mm[vf] * wf)
    }

    st_obs <- NA_real_
    if (obs_t > 0) {
      vt <- dimensiones$Tecnologica[!is.na(vals_mm[dimensiones$Tecnologica])]
      wt <- w_ref[vt] / sum(w_ref[vt])
      st_obs <- sum(vals_mm[vt] * wt)
    }

    impe_obs_g <- if (!is.na(sp_obs) && !is.na(sf_obs) && !is.na(st_obs)) {
      (sp_obs * sf_obs * st_obs)^(1 / 3)
    } else {
      NA_real_
    }

    lista_cov[[i]] <- tibble(
      year               = yr,
      obs_total          = obs_tot,
      pct_obs_total      = round((obs_tot / length(vars_impe)) * 100, 1),
      obs_prod_de_7      = obs_p,
      obs_fin_de_5       = obs_f,
      obs_tech_de_8      = obs_t,
      sub_prod_obs       = round(sp_obs, 2),
      sub_fin_obs        = round(sf_obs, 2),
      sub_tech_obs       = round(st_obs, 2),
      impe_geom_obs_only = round(impe_obs_g, 2)
    )
  }
  df_ven_cobertura <- bind_rows(lista_cov)
} else {
  df_ven_cobertura <- tibble(
    year = sort(unique(df_ven_imp$year)),
    obs_total = NA_integer_, pct_obs_total = NA_real_,
    obs_prod_de_7 = NA_integer_, obs_fin_de_5 = NA_integer_, obs_tech_de_8 = NA_integer_,
    sub_prod_obs = NA_real_, sub_fin_obs = NA_real_, sub_tech_obs = NA_real_,
    impe_geom_obs_only = NA_real_
  )
}

arrow::write_parquet(df_ven_cobertura, file.path(dir_pq_out,  "01_venezuela_auditoria_cobertura_anual.parquet"))
saveRDS(df_ven_cobertura,              file.path(dir_rds_out, "01_venezuela_auditoria_cobertura_anual.rds"))
write.csv(df_ven_cobertura,            file.path(dir_tablas,  "01_venezuela_auditoria_cobertura_anual.csv"), row.names = FALSE)

# ==============================================================================
# 3. VÍA A: PROYECCIÓN DE VENEZUELA EN CADA IMPUTACIÓN (.imp = 1..25) + RUBIN
# ==============================================================================
cat("-> [02] Proyectando Venezuela en las m imputaciones con parámetros congelados de dep25_2l_pmm...\n")

imps  <- sort(unique(df_ven_imp$.imp))
m_imp <- length(imps)

mat_ven_mm <- matrix(NA_real_, nrow = nrow(df_ven_imp), ncol = length(vars_impe),
                     dimnames = list(NULL, vars_impe))

for (v in vars_impe) {
  xv <- df_ven_imp[[v]]
  xw <- pmin(pmax(xv, p_inf[[v]]), p_sup[[v]])
  rv <- p_sup[[v]] - p_inf[[v]]
  mat_ven_mm[, v] <- if (rv > 0) 1 + 99 * (xw - p_inf[[v]]) / rv else 50.5
}

w_p <- w_ref[dimensiones$Productiva]
w_f <- w_ref[dimensiones$Financiera]
w_t <- w_ref[dimensiones$Tecnologica]

sub_p_ven <- as.numeric(mat_ven_mm[, names(w_p), drop = FALSE] %*% w_p)
sub_f_ven <- as.numeric(mat_ven_mm[, names(w_f), drop = FALSE] %*% w_f)
sub_t_ven <- as.numeric(mat_ven_mm[, names(w_t), drop = FALSE] %*% w_t)

df_ven_scores_imp <- tibble(
  fuente_imputacion = fuente_ven,
  .imp              = df_ven_imp$.imp,
  iso3c             = "VEN",
  country           = "Venezuela, RB",
  year              = df_ven_imp$year,
  sub_prod          = sub_p_ven,
  sub_fin           = sub_f_ven,
  sub_tech          = sub_t_ven,
  impe_geom         = (sub_p_ven * sub_f_ven * sub_t_ven)^(1 / 3),
  impe_lin          = (sub_p_ven + sub_f_ven + sub_t_ven) / 3
)

arrow::write_parquet(df_ven_scores_imp, file.path(dir_pq_out,  "02_venezuela_impe_por_imp.parquet"))
saveRDS(df_ven_scores_imp,              file.path(dir_rds_out, "02_venezuela_impe_por_imp.rds"))

# Combinación por Reglas de Rubin + Rango Virtual frente a los 75 países de dep25
t_crit       <- qt(0.975, df = m_imp - 1)
factor_rubin <- 1 + 1 / m_imp

df_ven_rubin <- df_ven_scores_imp %>%
  group_by(fuente_imputacion, iso3c, country, year) %>%
  summarise(
    impe_geom_mean   = mean(impe_geom),
    impe_geom_se     = sqrt(factor_rubin * var(impe_geom)),
    impe_geom_ic_inf = mean(impe_geom) - t_crit * sqrt(factor_rubin * var(impe_geom)),
    impe_geom_ic_sup = mean(impe_geom) + t_crit * sqrt(factor_rubin * var(impe_geom)),
    impe_lin_mean    = mean(impe_lin),
    sub_prod_mean    = mean(sub_prod),
    sub_fin_mean     = mean(sub_fin),
    sub_tech_mean    = mean(sub_tech),
    .groups = "drop"
  ) %>%
  mutate(
    penalizacion_geom = round(impe_lin_mean - impe_geom_mean, 2),
    ratio_equilibrio  = round(pmin(sub_prod_mean, sub_fin_mean, sub_tech_mean) /
                              pmax(sub_prod_mean, sub_fin_mean, sub_tech_mean), 3)
  )

# Calcular rango virtual anual de VEN al insertarlo junto a los 75 países (1 a 76)
rango_virt <- numeric(nrow(df_ven_rubin))
for (i in seq_len(nrow(df_ven_rubin))) {
  yr_i <- df_ven_rubin$year[i]
  sc_i <- df_ven_rubin$impe_geom_mean[i]
  ref_yr <- df_rubin_ref %>% filter(year == yr_i)
  rango_virt[i] <- 1 + sum(ref_yr$impe_geom_mean > sc_i, na.rm = TRUE)
}
df_ven_rubin$rango_virtual_de_76 <- rango_virt

df_ven_final <- df_ven_rubin %>%
  left_join(df_ven_cobertura, by = "year") %>%
  mutate(across(c(impe_geom_mean, impe_geom_se, impe_geom_ic_inf, impe_geom_ic_sup,
                  impe_lin_mean, sub_prod_mean, sub_fin_mean, sub_tech_mean), ~ round(.x, 2))) %>%
  arrange(year)

arrow::write_parquet(df_ven_final, file.path(dir_pq_out,  "03_venezuela_impe_definitivo_1995_2024.parquet"))
saveRDS(df_ven_final,              file.path(dir_rds_out, "03_venezuela_impe_definitivo_1995_2024.rds"))
write.csv(df_ven_final,            file.path(dir_tablas,  "03_venezuela_impe_definitivo_1995_2024.csv"), row.names = FALSE)

# Tabla comparativa Venezuela vs. América Latina (1995-2024)
pares_latam <- c("BRA", "MEX", "CHL", "ARG", "COL", "URY", "PER", "BOL")
df_comp_latam <- bind_rows(
  df_rubin_ref %>%
    filter(iso3c %in% pares_latam) %>%
    select(iso3c, country, year, impe_geom_mean, impe_geom_se,
           sub_prod_mean, sub_fin_mean, sub_tech_mean),
  df_ven_final %>%
    select(iso3c, country, year, impe_geom_mean, impe_geom_se,
           sub_prod_mean, sub_fin_mean, sub_tech_mean)
) %>%
  arrange(year, desc(impe_geom_mean))

arrow::write_parquet(df_comp_latam, file.path(dir_pq_out,  "04_venezuela_vs_latam_1995_2024.parquet"))
saveRDS(df_comp_latam,              file.path(dir_rds_out, "04_venezuela_vs_latam_1995_2024.rds"))
write.csv(df_comp_latam,            file.path(dir_tablas,  "04_venezuela_vs_latam_1995_2024.csv"), row.names = FALSE)

# ==============================================================================
# 4. GRÁFICOS DEL ESTUDIO DE CASO VENEZUELA (300 DPI)
# ==============================================================================
cat("-> [03] Generando gráficos del Estudio de Caso Venezuela...\n")

# Gráfico 1: Trayectoria IMPE de Venezuela con IC 95% de Rubin y puntos observacionales
p1 <- ggplot(df_ven_final, aes(x = year)) +
  geom_ribbon(aes(ymin = impe_geom_ic_inf, ymax = impe_geom_ic_sup),
              fill = "#0F6E6E", alpha = 0.20) +
  geom_line(aes(y = impe_geom_mean, color = "IMPE Proyectado (Rubin m=25)"), linewidth = 1.2) +
  geom_point(aes(y = impe_geom_obs_only, color = "IMPE Solo Datos Observados"), size = 2.2, na.rm = TRUE) +
  scale_color_manual(
    values = c("IMPE Proyectado (Rubin m=25)" = "#0F6E6E",
               "IMPE Solo Datos Observados"   = "#B84A27"),
    name = "Estimación"
  ) +
  scale_x_continuous(breaks = seq(1995, 2025, by = 5)) +
  labs(
    title = "Estudio de Caso Fuera de Muestra: IMPE de Venezuela (1995-2024)",
    subtitle = "Parámetros congelados de dep25_2l_pmm | Banda sombreada = IC 95% de Rubin",
    x = "Año", y = "Puntaje IMPE [1, 100]"
  ) +
  theme_minimal(base_size = 10.5) +
  theme(legend.position = "top")

ggsave(file.path(dir_plots, "01_venezuela_trayectoria_impe_ic95_1995_2024.png"),
       plot = p1, width = 9.5, height = 6, dpi = 300, bg = "white")

# Gráfico 2: Descomposición de los 3 pilares de Venezuela (1995-2024)
df_ven_pil <- df_ven_final %>%
  select(year, Productiva = sub_prod_mean, Financiera = sub_fin_mean, Tecnologica = sub_tech_mean) %>%
  pivot_longer(cols = c(Productiva, Financiera, Tecnologica), names_to = "pilar", values_to = "puntaje")

p2 <- ggplot(df_ven_pil, aes(x = year, y = puntaje, color = pilar)) +
  geom_line(linewidth = 1.15) +
  scale_color_manual(values = colores_dim, name = "Dimensión") +
  scale_x_continuous(breaks = seq(1995, 2025, by = 5)) +
  labs(
    title = "Venezuela (1995-2024): Evolución por Pilar del IMPE",
    subtitle = "Asimetría estructural entre dotación productiva/petrolera y fragilidad financiera/tecnológica",
    x = "Año", y = "Puntaje del subíndice [1, 100]"
  ) +
  theme_minimal(base_size = 10.5) +
  theme(legend.position = "top")

ggsave(file.path(dir_plots, "02_venezuela_descomposicion_pilares_1995_2024.png"),
       plot = p2, width = 9.5, height = 6, dpi = 300, bg = "white")

# Gráfico 3: Venezuela vs. América Latina (1995-2024)
p3 <- ggplot(df_comp_latam, aes(x = year, y = impe_geom_mean, color = iso3c)) +
  geom_line(aes(linewidth = ifelse(iso3c == "VEN", 1.5, 0.85)), alpha = 0.9) +
  scale_linewidth_identity() +
  geom_text(
    data = df_comp_latam %>% filter(year == max(year)),
    aes(label = iso3c), hjust = -0.15, size = 3, show.legend = FALSE
  ) +
  scale_x_continuous(breaks = seq(1995, 2025, by = 5), expand = expansion(mult = c(0.02, 0.08))) +
  labs(
    title = "IMPE (1995-2024): Venezuela (Fuera de Muestra) vs. América Latina",
    subtitle = "Línea gruesa = Venezuela proyectada con parámetros congelados de dep25_2l_pmm",
    x = "Año", y = "Puntaje IMPE [1, 100]", color = "País"
  ) +
  theme_minimal(base_size = 10.5)

ggsave(file.path(dir_plots, "03_venezuela_vs_america_latina_1995_2024.png"),
       plot = p3, width = 10, height = 6.2, dpi = 300, bg = "white")

cat("\n====================================================================\n")
cat("ESTUDIO DE CASO VENEZUELA FINALIZADO (PARQUET + RDS + CSV + PLOTS)\n")
cat("Parquets   :", dir_pq_out, "\n")
cat("RDS        :", dir_rds_out, "\n")
cat("Tablas CSV :", dir_tablas, "\n")
cat("Gráficos   :", dir_plots, "\n")
cat("====================================================================\n")
cat("\n=== RESUMEN VENEZUELA (AÑOS CLAVE) ===\n")
print(
  df_ven_final %>%
    filter(year %in% c(1995, 2000, 2005, 2010, 2014, 2018, 2020, 2023, 2024)) %>%
    select(year, impe_geom_mean, impe_geom_se, rango_virtual_de_76,
           sub_prod_mean, sub_fin_mean, sub_tech_mean, pct_obs_total, impe_geom_obs_only)
)
