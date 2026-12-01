# ==============================================================================
# IMPE 1995-2024 — BLOQUE B: ANÁLISIS DE INCERTIDUMBRE Y SENSIBILIDAD (PASO 7 OCDE)
# CON TRAZABILIDAD COMPLETA (PARQUET + RDS EN CADA TRANSFORMACIÓN Y CÁLCULO)
# ==============================================================================
# Referencia metodológica:
#   OECD / JRC (2008). Handbook on Constructing Composite Indicators:
#   Methodology and User Guide. Capítulo 7 (Uncertainty and Sensitivity Analysis,
#   pp. 117-131):
#   1. Matriz multi-escenario (10 especificaciones metodológicas):
#        - Imputación: dep25_2l_pmm (Principal) vs. dep25_rf_puro (Sensibilidad)
#        - Normalización: Min-Max [1, 100] vs. Z-score
#        - Ponderación: PCA-Varimax por dimensión vs. Pesos Iguales vs.
#                       PCA-Varimax GLOBAL sobre las 20 variables (sin imponer
#                       las 3 dimensiones teóricas)
#        - Agregación: Geométrica vs. Lineal
#      Cada escenario se calcula por separado en .imp = 1..25 y se combina por
#      Reglas de Rubin para 2024, 2023 (último año sin 100% NA estructural) y
#      promedio histórico 1995-2024.
#   2. Análisis Leave-One-Out (20 escenarios): exclusión secuencial de cada uno
#      de los 20 indicadores para medir su influencia real sobre el ranking
#      (con foco especial en pord_exp_fuel, pord_exp_food y tech_serv_ict_pct).
#   3. Robustez temporal (submuestra 2010-2023 sin años con 100% NA estructural,
#      re-estimando winsorización, normalización y pesos PCA-Varimax) y
#      comparación directa de precisión 2023 vs. 2024.
#   4. Métrica oficial OCDE de cambio promedio de rango (R_S, ec. 38, p. 118),
#      correlaciones de Spearman/Pearson y bandas de incertidumbre p05-p95 por
#      país (Figura 24 del manual OCDE 2008, p. 130).
#
# Trazabilidad total:
#   Cada cálculo intermedio y final se guarda simultáneamente en:
#     - DATA/IMPE_OCDE/BLOQUE_B/PARQUETS/  (.parquet)
#     - DATA/IMPE_OCDE/BLOQUE_B/RDS/       (.rds)
#     - DATA/IMPE_OCDE/BLOQUE_B/TABLAS/    (.csv para lectura rápida/tesis)
# ==============================================================================

library(tidyverse)
library(arrow)

# ==============================================================================
# 0. DIRECTORIOS, INSUMOS DEL BLOQUE A Y DEFINICIÓN DE VARIABLES
# ==============================================================================
dir_bloqueA_pq <- "DATA/IMPE_OCDE/BLOQUE_A/PARQUETS"
dir_out        <- "DATA/IMPE_OCDE/BLOQUE_B"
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
mapa_dim  <- tibble(
  variable  = vars_impe,
  dimension = rep(names(dimensiones), times = lengths(dimensiones))
)

colores_dim <- c(
  "Productiva"  = "#0F6E6E",
  "Financiera"  = "#B84A27",
  "Tecnologica" = "#2B59C3"
)

# Cargar insumos del Bloque A (trazabilidad directa desde los Parquets guardados)
cat("Cargando insumos generados en el Bloque A...\n")
df_win_2l   <- arrow::read_parquet(file.path(dir_bloqueA_pq, "01_panel_winsorizado_dep25_2l_pmm.parquet"))
df_norm_2l  <- arrow::read_parquet(file.path(dir_bloqueA_pq, "08_panel_normalizado_mm_z_dep25_2l_pmm.parquet"))
df_imp_2l   <- arrow::read_parquet(file.path(dir_bloqueA_pq, "09_impe_por_imp_dep25_2l_pmm.parquet"))
df_rub_2l   <- arrow::read_parquet(file.path(dir_bloqueA_pq, "10_impe_panel_rubin_dep25_2l_pmm.parquet"))
df_pesos_2l <- arrow::read_parquet(file.path(dir_bloqueA_pq, "07_pesos_pca_varimax_ocde_dep25_2l_pmm.parquet"))

ruta_imp_rf <- file.path(dir_bloqueA_pq, "09_impe_por_imp_dep25_rf_puro.parquet")
tiene_rf    <- file.exists(ruta_imp_rf)
if (tiene_rf) {
  df_imp_rf <- arrow::read_parquet(ruta_imp_rf)
} else {
  message("Aviso: no se encontró 09_impe_por_imp_dep25_rf_puro.parquet; se omiten escenarios rf_puro.")
}

imps  <- sort(unique(df_win_2l$.imp))
m_imp <- length(imps)
anio_max <- max(df_rub_2l$year, na.rm = TRUE)
anio_ref_obs <- 2023   # Último año sin 100% NA estructural en digitales/patentes

# ==============================================================================
# 1. ESCENARIO ALTERNATIVO: PCA-VARIMAX GLOBAL SOBRE LAS 20 VARIABLES
#    (Sin imponer las 3 dimensiones teóricas — prueba empírica para el jurado)
# ==============================================================================
cat("\n-> [01] Calculando PCA-Varimax GLOBAL sobre las 20 variables (dep25_2l_pmm)...\n")

p_glob <- length(vars_impe)
Z_glob_acum <- matrix(0, nrow = p_glob, ncol = p_glob, dimnames = list(vars_impe, vars_impe))

for (k in seq_along(imps)) {
  idx_k <- which(df_win_2l$.imp == imps[k])
  X_g   <- as.matrix(df_win_2l[idx_k, vars_impe])
  R_g   <- cor(X_g, use = "pairwise.complete.obs")
  R_g   <- pmin(pmax(R_g, -0.999999), 0.999999)
  Z_g   <- atanh(R_g)
  diag(Z_g) <- 0
  Z_glob_acum <- Z_glob_acum + Z_g
}

R_glob_rubin <- tanh(Z_glob_acum / m_imp)
diag(R_glob_rubin) <- 1

eig_g     <- eigen(R_glob_rubin, symmetric = TRUE)
autoval_g <- eig_g$values
autovec_g <- eig_g$vectors
rownames(autovec_g) <- vars_impe

k_glob <- sum(autoval_g > 1)
if (k_glob < 1) k_glob <- 1

L_raw_g <- autovec_g[, 1:k_glob, drop = FALSE] %*%
  diag(sqrt(autoval_g[1:k_glob]), nrow = k_glob, ncol = k_glob)
rownames(L_raw_g) <- vars_impe
colnames(L_raw_g) <- paste0("FG", seq_len(k_glob))

if (k_glob >= 2) {
  rot_g   <- stats::varimax(L_raw_g, normalize = FALSE)
  L_rot_g <- unclass(rot_g$loadings)
  rownames(L_rot_g) <- vars_impe
  colnames(L_rot_g) <- paste0("FG", seq_len(k_glob))
} else {
  rot_g   <- NULL
  L_rot_g <- L_raw_g
}

L2_g            <- L_rot_g^2
var_factor_g    <- colSums(L2_g)
var_total_ret_g <- sum(var_factor_g)
share_factor_g  <- var_factor_g / var_total_ret_g
U_mat_g         <- sweep(L2_g, 2, var_factor_g, FUN = "/")

factor_dom_g <- apply(L2_g, 1, which.max)
u_dom_g      <- numeric(p_glob)
e_dom_g      <- numeric(p_glob)
w_raw_g      <- numeric(p_glob)

for (j in seq_len(p_glob)) {
  fk         <- factor_dom_g[j]
  u_dom_g[j] <- U_mat_g[j, fk]
  e_dom_g[j] <- share_factor_g[fk]
  w_raw_g[j] <- u_dom_g[j] * e_dom_g[j]
}

w_glob_norm <- w_raw_g / sum(w_raw_g)
names(w_glob_norm) <- vars_impe

df_pesos_glob <- tibble(
  variable              = vars_impe,
  n_factores_globales   = k_glob,
  var_acum_retenida_pct = round((var_total_ret_g / p_glob) * 100, 2),
  factor_global         = paste0("FG", factor_dom_g),
  carga_rotada_max      = round(L_rot_g[cbind(seq_len(p_glob), factor_dom_g)], 4),
  peso_en_factor_u      = round(u_dom_g, 4),
  peso_del_factor_e     = round(e_dom_g, 4),
  peso_pca_global       = round(w_glob_norm, 6),
  peso_pca_global_pct   = round(w_glob_norm * 100, 2)
) %>%
  left_join(mapa_dim, by = "variable")

# Guardar pesos y objeto PCA global (PARQUET + RDS + CSV)
arrow::write_parquet(
  df_pesos_glob,
  file.path(dir_pq_out, "01_pesos_pca_global_20vars.parquet")
)
saveRDS(
  list(pesos = df_pesos_glob, R_glob_rubin = R_glob_rubin, L_rot_g = L_rot_g,
       share_factor_g = share_factor_g, factor_dom_g = factor_dom_g),
  file.path(dir_rds_out, "01_pesos_pca_global_20vars.rds")
)
write.csv(
  df_pesos_glob,
  file.path(dir_tablas, "01_pesos_pca_global_20vars.csv"),
  row.names = FALSE
)

# Calcular puntaje PCA Global (lineal y geométrico entre factores globales) en .imp = 1..25
cols_mm <- paste0("mm_", vars_impe)
mat_mm_all <- as.matrix(df_norm_2l[, cols_mm])
colnames(mat_mm_all) <- vars_impe

# Lineal directo con pesos globales Nicoletti (suman 1)
impe_pca_glob_lin <- as.numeric(mat_mm_all %*% w_glob_norm)

# Geométrico entre los k_glob factores globales retenidos (ponderados por share_factor_g)
log_geom_acum <- numeric(nrow(df_norm_2l))
peso_fact_act <- 0
for (fk in seq_len(k_glob)) {
  vars_fk <- vars_impe[factor_dom_g == fk]
  if (length(vars_fk) > 0) {
    w_fk <- u_dom_g[factor_dom_g == fk]
    w_fk <- w_fk / sum(w_fk)
    sub_fk <- as.numeric(mat_mm_all[, vars_fk, drop = FALSE] %*% w_fk)
    log_geom_acum <- log_geom_acum + share_factor_g[fk] * log(pmax(sub_fk, 1e-6))
    peso_fact_act <- peso_fact_act + share_factor_g[fk]
  }
}
impe_pca_glob_geom <- exp(log_geom_acum / peso_fact_act)

df_glob_imp <- tibble(
  .imp               = df_norm_2l$.imp,
  iso3c              = df_norm_2l$iso3c,
  country            = df_norm_2l$country,
  year               = df_norm_2l$year,
  impe_pca_glob_lin  = impe_pca_glob_lin,
  impe_pca_glob_geom = impe_pca_glob_geom
)

arrow::write_parquet(
  df_glob_imp,
  file.path(dir_pq_out, "02_impe_pca_global_por_imp.parquet")
)
saveRDS(
  df_glob_imp,
  file.path(dir_rds_out, "02_impe_pca_global_por_imp.rds")
)

# ==============================================================================
# 2. MATRIZ MULTI-ESCENARIO (10 ESPECIFICACIONES METODOLÓGICAS OCDE PASO 7)
# ==============================================================================
cat("-> [02] Construyendo matriz de 10 escenarios metodológicos (combinados vía Rubin)...\n")

# Calcular Z-score con pesos iguales (faltante en Bloque A) sobre df_norm_2l
cols_z <- paste0("z_", vars_impe)
mat_z_all <- as.matrix(df_norm_2l[, cols_z])
colnames(mat_z_all) <- vars_impe

sub_prod_z_ew <- rowMeans(mat_z_all[, dimensiones$Productiva,  drop = FALSE])
sub_fin_z_ew  <- rowMeans(mat_z_all[, dimensiones$Financiera,  drop = FALSE])
sub_tech_z_ew <- rowMeans(mat_z_all[, dimensiones$Tecnologica, drop = FALSE])
impe_z_ew_lin <- (sub_prod_z_ew + sub_fin_z_ew + sub_tech_z_ew) / 3

# Reunir los 8 escenarios de dep25_2l_pmm por .imp
df_esc_2l <- df_imp_2l %>%
  select(.imp, iso3c, country, year,
         E01_Base_2lpmm_MM_Varimax_Geom  = impe_geom,
         E02_2lpmm_MM_Varimax_Lin        = impe_lin,
         E03_2lpmm_MM_PesosIguales_Geom  = impe_ew_geom,
         E05_2lpmm_Zscore_Varimax_Lin    = impe_z_lin) %>%
  mutate(
    E04_2lpmm_MM_PesosIguales_Lin = (df_imp_2l$sub_prod_ew + df_imp_2l$sub_fin_ew + df_imp_2l$sub_tech_ew) / 3,
    E06_2lpmm_Zscore_PesosIguales_Lin = impe_z_ew_lin,
    E07_2lpmm_PCA_Global20_Lin    = df_glob_imp$impe_pca_glob_lin,
    E08_2lpmm_PCA_Global20_Geom   = df_glob_imp$impe_pca_glob_geom
  )

# Convertir a formato largo y sumar escenarios de rf_puro si están disponibles
df_esc_largo_imp <- df_esc_2l %>%
  pivot_longer(
    cols = starts_with("E0"),
    names_to = "escenario",
    values_to = "score"
  )

if (tiene_rf) {
  df_esc_rf_largo <- df_imp_rf %>%
    select(.imp, iso3c, country, year,
           E09_rfpuro_MM_Varimax_Geom = impe_geom,
           E10_rfpuro_MM_Varimax_Lin  = impe_lin) %>%
    pivot_longer(
      cols = starts_with("E"),
      names_to = "escenario",
      values_to = "score"
    )
  df_esc_largo_imp <- bind_rows(df_esc_largo_imp, df_esc_rf_largo)
}

# Guardar scores de todos los escenarios por imputación (PARQUET + RDS)
arrow::write_parquet(
  df_esc_largo_imp,
  file.path(dir_pq_out, "03_escenarios_por_imp.parquet")
)
saveRDS(
  df_esc_largo_imp,
  file.path(dir_rds_out, "03_escenarios_por_imp.rds")
)

# Combinar cada escenario por Reglas de Rubin en: (a) 2024, (b) 2023, (c) histórico 1995-2024
df_esc_anual_rubin <- df_esc_largo_imp %>%
  filter(year %in% c(anio_ref_obs, anio_max)) %>%
  group_by(escenario, year, iso3c, country) %>%
  summarise(score_rubin = mean(score), .groups = "drop") %>%
  group_by(escenario, year) %>%
  mutate(rango = rank(-score_rubin, ties.method = "average")) %>%
  ungroup() %>%
  mutate(periodo = as.character(year)) %>%
  select(escenario, periodo, iso3c, country, score_rubin, rango)

df_esc_hist_rubin <- df_esc_largo_imp %>%
  group_by(escenario, .imp, iso3c, country) %>%
  summarise(score_hist = mean(score), .groups = "drop") %>%
  group_by(escenario, iso3c, country) %>%
  summarise(score_rubin = mean(score_hist), .groups = "drop") %>%
  group_by(escenario) %>%
  mutate(rango = rank(-score_rubin, ties.method = "average")) %>%
  ungroup() %>%
  mutate(periodo = "1995-2024") %>%
  select(escenario, periodo, iso3c, country, score_rubin, rango)

df_esc_rubin <- bind_rows(df_esc_anual_rubin, df_esc_hist_rubin)

arrow::write_parquet(
  df_esc_rubin,
  file.path(dir_pq_out, "04_escenarios_rubin_rankings.parquet")
)
saveRDS(
  df_esc_rubin,
  file.path(dir_rds_out, "04_escenarios_rubin_rankings.rds")
)
write.csv(
  df_esc_rubin,
  file.path(dir_tablas, "04_escenarios_rubin_rankings.csv"),
  row.names = FALSE
)

# Calcular métricas OCDE frente al escenario base (E01): R_S (ec. 38), Spearman, Pearson
esc_base <- "E01_Base_2lpmm_MM_Varimax_Geom"
df_ref_esc <- df_esc_rubin %>%
  filter(escenario == esc_base) %>%
  select(periodo, iso3c, score_base = score_rubin, rango_base = rango)

df_comp_esc <- df_esc_rubin %>%
  left_join(df_ref_esc, by = c("periodo", "iso3c")) %>%
  mutate(dif_rango_abs = abs(rango - rango_base))

df_resumen_esc <- df_comp_esc %>%
  group_by(periodo, escenario) %>%
  summarise(
    cor_spearman    = round(cor(rango, rango_base, method = "spearman"), 5),
    cor_pearson     = round(cor(score_rubin, score_base), 5),
    Rs_ocde_media   = round(mean(dif_rango_abs), 3),
    dif_rango_med   = round(median(dif_rango_abs), 2),
    dif_rango_p90   = round(as.numeric(quantile(dif_rango_abs, 0.90)), 2),
    dif_rango_max   = round(max(dif_rango_abs), 2),
    pais_max_cambio = iso3c[which.max(dif_rango_abs)],
    .groups = "drop"
  ) %>%
  arrange(periodo, Rs_ocde_media)

arrow::write_parquet(
  df_resumen_esc,
  file.path(dir_pq_out, "05_resumen_sensibilidad_escenarios.parquet")
)
saveRDS(
  df_resumen_esc,
  file.path(dir_rds_out, "05_resumen_sensibilidad_escenarios.rds")
)
write.csv(
  df_resumen_esc,
  file.path(dir_tablas, "05_resumen_sensibilidad_escenarios.csv"),
  row.names = FALSE
)

# Bandas de incertidumbre OCDE (Figura 24, p. 130) por país en cada periodo
df_bandas_pais <- df_comp_esc %>%
  group_by(periodo, iso3c, country, rango_base) %>%
  summarise(
    rango_mediano = round(median(rango), 2),
    rango_medio   = round(mean(rango), 2),
    rango_p05     = round(as.numeric(quantile(rango, 0.05)), 2),
    rango_p95     = round(as.numeric(quantile(rango, 0.95)), 2),
    rango_min     = round(min(rango), 2),
    rango_max     = round(max(rango), 2),
    ancho_p05_p95 = round(as.numeric(quantile(rango, 0.95)) - as.numeric(quantile(rango, 0.05)), 2),
    ancho_total   = round(max(rango) - min(rango), 2),
    .groups = "drop"
  ) %>%
  arrange(periodo, rango_base)

arrow::write_parquet(
  df_bandas_pais,
  file.path(dir_pq_out, "06_bandas_incertidumbre_paises_fig24.parquet")
)
saveRDS(
  df_bandas_pais,
  file.path(dir_rds_out, "06_bandas_incertidumbre_paises_fig24.rds")
)
write.csv(
  df_bandas_pais,
  file.path(dir_tablas, "06_bandas_incertidumbre_paises_fig24.csv"),
  row.names = FALSE
)

# ==============================================================================
# 3. SENSIBILIDAD LEAVE-ONE-OUT (EXCLUSIÓN DE CADA UNO DE LOS 20 INDICADORES)
# ==============================================================================
cat("-> [03] Ejecutando sensibilidad Leave-One-Out sobre los 20 indicadores...\n")

w_vec_2l <- df_pesos_2l$peso_pca_varimax
names(w_vec_2l) <- df_pesos_2l$variable

lista_loo_res <- list()
lista_loo_det <- list()

# Referencias para 2024, 2023 e histórico 1995-2024
ref_2024 <- df_ref_esc %>% filter(periodo == as.character(anio_max))
ref_2023 <- df_ref_esc %>% filter(periodo == as.character(anio_ref_obs))
ref_hist <- df_ref_esc %>% filter(periodo == "1995-2024")

for (v_drop in vars_impe) {
  dim_drop <- mapa_dim$dimension[mapa_dim$variable == v_drop]

  # Pesos renormalizados dentro de la dimensión afectada (manteniendo proporciones Varimax)
  w_p <- w_vec_2l[setdiff(dimensiones$Productiva,  v_drop)]
  w_p <- w_p / sum(w_p)
  w_f <- w_vec_2l[setdiff(dimensiones$Financiera,  v_drop)]
  w_f <- w_f / sum(w_f)
  w_t <- w_vec_2l[setdiff(dimensiones$Tecnologica, v_drop)]
  w_t <- w_t / sum(w_t)

  sp_loo <- as.numeric(mat_mm_all[, names(w_p), drop = FALSE] %*% w_p)
  sf_loo <- as.numeric(mat_mm_all[, names(w_f), drop = FALSE] %*% w_f)
  st_loo <- as.numeric(mat_mm_all[, names(w_t), drop = FALSE] %*% w_t)
  impe_loo <- (sp_loo * sf_loo * st_loo)^(1 / 3)

  df_tmp_loo <- tibble(
    .imp    = df_norm_2l$.imp,
    iso3c   = df_norm_2l$iso3c,
    country = df_norm_2l$country,
    year    = df_norm_2l$year,
    score   = impe_loo
  )

  # Evaluar en 2024, 2023 e histórico 1995-2024
  loo_24 <- df_tmp_loo %>%
    filter(year == anio_max) %>%
    group_by(iso3c, country) %>%
    summarise(score_loo = mean(score), .groups = "drop") %>%
    mutate(rango_loo = rank(-score_loo, ties.method = "average")) %>%
    left_join(ref_2024, by = "iso3c") %>%
    mutate(periodo = as.character(anio_max), variable_excluida = v_drop, dimension = dim_drop)

  loo_23 <- df_tmp_loo %>%
    filter(year == anio_ref_obs) %>%
    group_by(iso3c, country) %>%
    summarise(score_loo = mean(score), .groups = "drop") %>%
    mutate(rango_loo = rank(-score_loo, ties.method = "average")) %>%
    left_join(ref_2023, by = "iso3c") %>%
    mutate(periodo = as.character(anio_ref_obs), variable_excluida = v_drop, dimension = dim_drop)

  loo_h <- df_tmp_loo %>%
    group_by(.imp, iso3c, country) %>%
    summarise(s_h = mean(score), .groups = "drop") %>%
    group_by(iso3c, country) %>%
    summarise(score_loo = mean(s_h), .groups = "drop") %>%
    mutate(rango_loo = rank(-score_loo, ties.method = "average")) %>%
    left_join(ref_hist, by = "iso3c") %>%
    mutate(periodo = "1995-2024", variable_excluida = v_drop, dimension = dim_drop)

  df_loo_v <- bind_rows(loo_24, loo_23, loo_h) %>%
    mutate(dif_rango_abs = abs(rango_loo - rango_base))

  lista_loo_det[[v_drop]] <- df_loo_v

  lista_loo_res[[v_drop]] <- df_loo_v %>%
    group_by(periodo, dimension, variable_excluida) %>%
    summarise(
      cor_spearman    = round(cor(rango_loo, rango_base, method = "spearman"), 5),
      cor_pearson     = round(cor(score_loo, score_base), 5),
      Rs_ocde_media   = round(mean(dif_rango_abs), 3),
      dif_rango_med   = round(median(dif_rango_abs), 2),
      dif_rango_max   = round(max(dif_rango_abs), 2),
      pais_max_cambio = iso3c[which.max(dif_rango_abs)],
      .groups = "drop"
    )
}

df_loo_detalle <- bind_rows(lista_loo_det)
df_loo_resumen <- bind_rows(lista_loo_res) %>%
  arrange(periodo, desc(Rs_ocde_media))

# Guardar Leave-One-Out detalle y resumen (PARQUET + RDS + CSV)
arrow::write_parquet(
  df_loo_detalle,
  file.path(dir_pq_out, "07_leave_one_out_detalle.parquet")
)
saveRDS(
  df_loo_detalle,
  file.path(dir_rds_out, "07_leave_one_out_detalle.rds")
)

arrow::write_parquet(
  df_loo_resumen,
  file.path(dir_pq_out, "08_leave_one_out_resumen.parquet")
)
saveRDS(
  df_loo_resumen,
  file.path(dir_rds_out, "08_leave_one_out_resumen.rds")
)
write.csv(
  df_loo_resumen,
  file.path(dir_tablas, "08_leave_one_out_resumen.csv"),
  row.names = FALSE
)

# ==============================================================================
# 4. ROBUSTEZ TEMPORAL: SUBMUESTRA 2010-2023 (SIN 100% NA ESTRUCTURAL)
#    Y COMPARACIÓN DIRECTA DE INCERTIDUMBRE RUBIN 2023 vs. 2024
# ==============================================================================
cat("-> [04] Ejecutando prueba de robustez temporal (submuestra 2010-2023 vs. panel completo)...\n")

df_sub_raw <- df_win_2l %>% filter(year >= 2010 & year <= 2023)

# Recalcular correlaciones Rubin y pesos PCA-Varimax exclusivamente en 2010-2023
pesos_sub_lista <- list()
for (nom_dim in names(dimensiones)) {
  vars_d <- dimensiones[[nom_dim]]
  p_d    <- length(vars_d)
  Z_sub  <- matrix(0, nrow = p_d, ncol = p_d, dimnames = list(vars_d, vars_d))

  for (k in seq_along(imps)) {
    idx_k <- which(df_sub_raw$.imp == imps[k])
    R_k   <- cor(as.matrix(df_sub_raw[idx_k, vars_d]), use = "pairwise.complete.obs")
    R_k   <- pmin(pmax(R_k, -0.999999), 0.999999)
    Z_k   <- atanh(R_k)
    diag(Z_k) <- 0
    Z_sub <- Z_sub + Z_k
  }

  R_sub <- tanh(Z_sub / m_imp)
  diag(R_sub) <- 1

  eig_s <- eigen(R_sub, symmetric = TRUE)
  k_s   <- sum(eig_s$values > 1)
  if (k_s < 1) k_s <- 1

  L_s <- eig_s$vectors[, 1:k_s, drop = FALSE] %*%
    diag(sqrt(eig_s$values[1:k_s]), nrow = k_s, ncol = k_s)
  rownames(L_s) <- vars_d

  if (k_s >= 2) {
    L_s_rot <- unclass(stats::varimax(L_s, normalize = FALSE)$loadings)
  } else {
    L_s_rot <- L_s
  }

  L2_s   <- L_s_rot^2
  vf_s   <- colSums(L2_s)
  sh_s   <- vf_s / sum(vf_s)
  U_s    <- sweep(L2_s, 2, vf_s, FUN = "/")
  fdom_s <- apply(L2_s, 1, which.max)
  wr_s   <- numeric(p_d)
  for (j in seq_len(p_d)) {
    wr_s[j] <- U_s[j, fdom_s[j]] * sh_s[fdom_s[j]]
  }
  wn_s <- wr_s / sum(wr_s)
  names(wn_s) <- vars_d
  pesos_sub_lista[[nom_dim]] <- wn_s
}

# Re-normalizar [1, 100] dentro de 2010-2023 y calcular IMPE en .imp = 1..25
lista_sub_imp <- list()
for (k in seq_along(imps)) {
  df_k <- df_sub_raw %>% filter(.imp == imps[k])
  mat_s <- matrix(NA_real_, nrow = nrow(df_k), ncol = length(vars_impe),
                  dimnames = list(NULL, vars_impe))
  for (v in vars_impe) {
    xv <- df_k[[v]]
    rv <- max(xv, na.rm = TRUE) - min(xv, na.rm = TRUE)
    mat_s[, v] <- if (rv > 0) 1 + 99 * (xv - min(xv, na.rm = TRUE)) / rv else 50.5
  }

  sp_s <- as.numeric(mat_s[, names(pesos_sub_lista$Productiva),  drop = FALSE] %*% pesos_sub_lista$Productiva)
  sf_s <- as.numeric(mat_s[, names(pesos_sub_lista$Financiera),  drop = FALSE] %*% pesos_sub_lista$Financiera)
  st_s <- as.numeric(mat_s[, names(pesos_sub_lista$Tecnologica), drop = FALSE] %*% pesos_sub_lista$Tecnologica)

  lista_sub_imp[[k]] <- tibble(
    .imp     = imps[k],
    iso3c    = df_k$iso3c,
    country  = df_k$country,
    year     = df_k$year,
    impe_sub = (sp_s * sf_s * st_s)^(1 / 3)
  )
}

df_sub_imp <- bind_rows(lista_sub_imp)

# Guardar panel submuestra 2010-2023 por imputación (PARQUET + RDS)
arrow::write_parquet(
  df_sub_imp,
  file.path(dir_pq_out, "09_impe_submuestra_2010_2023_por_imp.parquet")
)
saveRDS(
  list(impe_por_imp = df_sub_imp, pesos_2010_2023 = pesos_sub_lista),
  file.path(dir_rds_out, "09_impe_submuestra_2010_2023_por_imp.rds")
)

# Comparar submuestra 2010-2023 vs. panel completo en el año 2023 y en el promedio 2010-2023
sub_2023 <- df_sub_imp %>%
  filter(year == 2023) %>%
  group_by(iso3c, country) %>%
  summarise(impe_sub_2023 = mean(impe_sub), .groups = "drop") %>%
  mutate(rango_sub_2023 = rank(-impe_sub_2023, ties.method = "average"))

full_2023 <- df_rub_2l %>%
  filter(year == 2023) %>%
  select(iso3c, impe_full_2023 = impe_geom_mean, rango_full_2023 = rango_impe_geom, se_2023 = impe_geom_se)

full_2024 <- df_rub_2l %>%
  filter(year == anio_max) %>%
  select(iso3c, impe_full_2024 = impe_geom_mean, rango_full_2024 = rango_impe_geom, se_2024 = impe_geom_se)

df_comp_temp <- sub_2023 %>%
  left_join(full_2023, by = "iso3c") %>%
  left_join(full_2024, by = "iso3c") %>%
  mutate(
    dif_rango_sub_vs_full_2023 = abs(rango_sub_2023 - rango_full_2023),
    dif_rango_2023_vs_2024     = abs(rango_full_2024 - rango_full_2023),
    dif_se_2024_menos_2023     = round(se_2024 - se_2023, 3)
  )

df_resumen_temp <- tibble(
  comparacion = c("Submuestra 2010-2023 vs. Panel Completo (año 2023)",
                  "Estabilidad interanual: Panel Completo 2023 vs. 2024"),
  cor_spearman = c(
    round(cor(df_comp_temp$rango_sub_2023, df_comp_temp$rango_full_2023, method = "spearman"), 5),
    round(cor(df_comp_temp$rango_full_2023, df_comp_temp$rango_full_2024, method = "spearman"), 5)
  ),
  cor_pearson = c(
    round(cor(df_comp_temp$impe_sub_2023, df_comp_temp$impe_full_2023), 5),
    round(cor(df_comp_temp$impe_full_2023, df_comp_temp$impe_full_2024), 5)
  ),
  Rs_ocde_media = c(
    round(mean(df_comp_temp$dif_rango_sub_vs_full_2023), 3),
    round(mean(df_comp_temp$dif_rango_2023_vs_2024), 3)
  ),
  dif_rango_max = c(
    round(max(df_comp_temp$dif_rango_sub_vs_full_2023), 2),
    round(max(df_comp_temp$dif_rango_2023_vs_2024), 2)
  ),
  se_rubin_mediana_2023 = round(median(df_comp_temp$se_2023), 3),
  se_rubin_mediana_2024 = round(median(df_comp_temp$se_2024), 3)
)

arrow::write_parquet(
  df_comp_temp,
  file.path(dir_pq_out, "10_robustez_temporal_2010_2023_detalle.parquet")
)
saveRDS(
  list(detalle = df_comp_temp, resumen = df_resumen_temp),
  file.path(dir_rds_out, "10_robustez_temporal_2010_2023_detalle.rds")
)
write.csv(
  df_comp_temp,
  file.path(dir_tablas, "10_robustez_temporal_2010_2023_detalle.csv"),
  row.names = FALSE
)

arrow::write_parquet(
  df_resumen_temp,
  file.path(dir_pq_out, "11_robustez_temporal_resumen.parquet")
)
saveRDS(
  df_resumen_temp,
  file.path(dir_rds_out, "11_robustez_temporal_resumen.rds")
)
write.csv(
  df_resumen_temp,
  file.path(dir_tablas, "11_robustez_temporal_resumen.csv"),
  row.names = FALSE
)

# ==============================================================================
# 5. GRÁFICOS DEL BLOQUE B (ESTILO MANUAL OCDE 2008, FIGURA 24 Y SENSIBILIDAD)
# ==============================================================================
cat("-> [05] Generando gráficos de incertidumbre y sensibilidad...\n")

# Gráfico 1: Bandas de incertidumbre de rango p05-p95 (Figura 24 OCDE) para 2024, 2023 e histórico
for (per in c(as.character(anio_max), as.character(anio_ref_obs), "1995-2024")) {
  df_fig24 <- df_bandas_pais %>%
    filter(periodo == per) %>%
    arrange(rango_base) %>%
    mutate(etiqueta_pais = paste0(sprintf("%02d", round(rango_base)), " - ", iso3c))

  p_fig24 <- ggplot(df_fig24, aes(x = reorder(etiqueta_pais, -rango_base))) +
    geom_linerange(aes(ymin = rango_p05, ymax = rango_p95), color = "#2B59C3", linewidth = 1.1, alpha = 0.75) +
    geom_point(aes(y = rango_mediano), color = "#0F6E6E", size = 1.8) +
    geom_point(aes(y = rango_base), color = "#B84A27", shape = 4, size = 1.8, stroke = 0.9) +
    coord_flip() +
    scale_y_reverse(breaks = seq(1, nrow(df_fig24), by = 5)) +
    labs(
      title = paste0("Bandas de incertidumbre del ranking IMPE (", per, ") — Estilo OCDE Fig. 24"),
      subtitle = "Línea azul = rango p05-p95 entre los 10 escenarios | Punto verde = mediana | Cruz roja = IMPE Base",
      x = NULL,
      y = "Posición en el ranking (1 = mayor poder económico)"
    ) +
    theme_minimal(base_size = 9) +
    theme(panel.grid.minor = element_blank())

  ggsave(
    file.path(dir_plots, paste0("01_bandas_incertidumbre_fig24_", gsub("-", "_", per), ".png")),
    plot = p_fig24, width = 9.5, height = 13, dpi = 300, bg = "white"
  )
}

# Gráfico 2: Cambio promedio de rango (R_S OCDE) entre escenarios (2024 y 2023)
df_plot_esc <- df_resumen_esc %>%
  filter(escenario != esc_base, periodo %in% c(as.character(anio_ref_obs), as.character(anio_max), "1995-2024"))

p_esc <- ggplot(df_plot_esc, aes(x = reorder(escenario, Rs_ocde_media), y = Rs_ocde_media, fill = periodo)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7, alpha = 0.9) +
  geom_text(
    aes(label = paste0(round(Rs_ocde_media, 2), " (rho=", round(cor_spearman, 3), ")")),
    position = position_dodge(width = 0.75), hjust = -0.08, size = 2.8
  ) +
  coord_flip() +
  scale_fill_manual(values = c("2023" = "#0F6E6E", "2024" = "#2B59C3", "1995-2024" = "#B84A27"), name = "Periodo") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.35))) +
  labs(
    title = "Sensibilidad del IMPE frente a decisiones metodológicas (OCDE Paso 7)",
    subtitle = "Cambio promedio de rango R_S (menor = mayor estabilidad) y Spearman rho frente al IMPE Base",
    x = NULL,
    y = "Cambio promedio de rango (puestos, métrica R_S OCDE)"
  ) +
  theme_minimal(base_size = 10)

ggsave(
  file.path(dir_plots, "02_sensibilidad_escenarios_Rs_spearman.png"),
  plot = p_esc, width = 11, height = 7, dpi = 300, bg = "white"
)

# Gráfico 3: Impacto Leave-One-Out por indicador en 2024
df_plot_loo <- df_loo_resumen %>% filter(periodo == as.character(anio_max))

p_loo <- ggplot(df_plot_loo, aes(x = reorder(variable_excluida, Rs_ocde_media), y = Rs_ocde_media, fill = dimension)) +
  geom_col(alpha = 0.9) +
  geom_text(aes(label = paste0(round(Rs_ocde_media, 2), " (max ", dif_rango_max, " en ", pais_max_cambio, ")")),
            hjust = -0.08, size = 2.9) +
  coord_flip() +
  scale_fill_manual(values = colores_dim, name = "Dimensión") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.35))) +
  labs(
    title = paste0("Sensibilidad Leave-One-Out por indicador (", anio_max, ")"),
    subtitle = "Cambio promedio de rango R_S al excluir cada indicador individual del IMPE",
    x = NULL,
    y = "Cambio promedio de rango R_S (puestos)"
  ) +
  theme_minimal(base_size = 10)

ggsave(
  file.path(dir_plots, "03_leave_one_out_impacto_indicadores_2024.png"),
  plot = p_loo, width = 10.5, height = 7.5, dpi = 300, bg = "white"
)

# Gráfico 4: Robustez temporal (Submuestra 2010-2023 vs. Panel completo en 2023)
cor_sub <- cor(df_comp_temp$rango_sub_2023, df_comp_temp$rango_full_2023, method = "spearman")

p_temp <- ggplot(df_comp_temp, aes(x = rango_full_2023, y = rango_sub_2023)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#666666") +
  geom_point(aes(color = dif_rango_sub_vs_full_2023), size = 2.6, alpha = 0.85) +
  geom_text(
    data = df_comp_temp %>% arrange(desc(dif_rango_sub_vs_full_2023)) %>% slice_head(n = 8),
    aes(label = iso3c), vjust = -0.7, size = 3
  ) +
  scale_color_gradient(low = "#0F6E6E", high = "#B84A27", name = "|Cambio rango|") +
  labs(
    title = "Robustez temporal: Panel Completo (1995-2024) vs. Submuestra 2010-2023 (año 2023)",
    subtitle = paste0("Spearman rho = ", round(cor_sub, 4),
                      " | R_S = ", round(mean(df_comp_temp$dif_rango_sub_vs_full_2023), 2), " puestos"),
    x = "Rango IMPE 2023 (estimado con panel 1995-2024)",
    y = "Rango IMPE 2023 (re-estimado solo en 2010-2023)"
  ) +
  theme_minimal(base_size = 10.5)

ggsave(
  file.path(dir_plots, "04_robustez_temporal_2010_2023_vs_full.png"),
  plot = p_temp, width = 9, height = 6.5, dpi = 300, bg = "white"
)

# ==============================================================================
# 6. RESUMEN EN CONSOLA
# ==============================================================================
cat("\n====================================================================\n")
cat("BLOQUE B FINALIZADO CON TRAZABILIDAD COMPLETA (PARQUET + RDS + CSV)\n")
cat("Parquets   :", dir_pq_out, "\n")
cat("RDS        :", dir_rds_out, "\n")
cat("Tablas CSV :", dir_tablas, "\n")
cat("Gráficos   :", dir_plots, "\n")
cat("====================================================================\n")
cat("\n=== RESUMEN SENSIBILIDAD 2024 (vs. E01 Base) ===\n")
print(df_resumen_esc %>% filter(periodo == as.character(anio_max)))
cat("\n=== TOP 5 INDICADORES MÁS INFLUYENTES (LEAVE-ONE-OUT 2024) ===\n")
print(df_loo_resumen %>% filter(periodo == as.character(anio_max)) %>% head(5))
cat("\n=== ROBUSTEZ TEMPORAL ===\n")
print(df_resumen_temp)
