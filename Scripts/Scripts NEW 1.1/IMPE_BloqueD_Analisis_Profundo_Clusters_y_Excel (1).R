# ==============================================================================
# IMPE 1995-2024 — BLOQUE D: CLUSTERING PROFUNDO, CONVERGENCIA, APORTE DE PESOS
# Y EXPORTACIÓN DEL EXCEL DEFINITIVO PARA EL CAPÍTULO IV DE LA TEG
# CON TRAZABILIDAD COMPLETA (PARQUET + RDS EN CADA TRANSFORMACIÓN Y CÁLCULO)
# ==============================================================================
# Qué hace este script sobre el modelo óptimo validado (dep25_2l_pmm):
#   1. Selección óptima de clusters (K = 2..8): Silhouette promedio y método
#      del codo (WSS) comparando Ward jerárquico vs. K-means (con 50 arranques).
#   2. Tipologías definitivas (K = 4) en 1995 y 2024 + Matriz de Transiciones
#      de Cluster (1995 -> 2024) para identificar qué países ascendieron o
#      descendieron de club de poder económico en 30 años.
#   3. Análisis profundo del IMPE:
#        - Convergencia Sigma (evolución anual de la desviación estándar y CV
#          del IMPE y sus 3 pilares entre 1995 y 2024).
#        - Convergencia Beta absoluta (regresión del crecimiento 1995-2024
#          contra el nivel inicial en 1995: ¿los rezagados alcanzan a los líderes?).
#        - Volatilidad y estabilidad histórica (DE temporal y rango min-max por país).
#        - Descomposición exacta por indicador usando los pesos PCA-Varimax
#          (cuántos puntos exactos aporta cada uno de los 20 indicadores al
#          subíndice de cada país en 2024).
#   4. Tabla Maestra Final de los 75 países (IMPE, subíndices, EE Rubin, IC 95%,
#      clusters Ward y K-means, transición 1995-2024, cuadrante OCDE y residuos PIB).
#   5. Exportación del libro Excel definitivo formateado con openxlsx listo para
#      el Capítulo IV de la TEG: IMPE_Resultados_Definitivos_Capitulo4_TEG.xlsx
#
# Trazabilidad total:
#   Cada cálculo intermedio y final se guarda simultáneamente en:
#     - DATA/IMPE_OCDE/BLOQUE_D/PARQUETS/  (.parquet)
#     - DATA/IMPE_OCDE/BLOQUE_D/RDS/       (.rds)
#     - DATA/IMPE_OCDE/BLOQUE_D/TABLAS/    (.csv)
# ==============================================================================

library(tidyverse)
library(arrow)
library(cluster)
library(openxlsx)

set.seed(2026)

# ==============================================================================
# 0. DIRECTORIOS E INSUMOS DE LOS BLOQUES A, B Y C
# ==============================================================================
dir_A_pq   <- "DATA/Outputs/Outputs NEW 1.1/IMPE_OCDE/BLOQUE_A/PARQUETS"
dir_B_pq   <- "DATA/Outputs/Outputs NEW 1.1/IMPE_OCDE/BLOQUE_B/PARQUETS"
dir_C_pq   <- "DATA/Outputs/Outputs NEW 1.1/IMPE_OCDE/BLOQUE_C/PARQUETS"

dir_out    <- "DATA/Outputs/Outputs NEW 1.1/IMPE_OCDE/BLOQUE_D"
dir_tablas <- file.path(dir_out, "TABLAS")
dir_pq_out <- file.path(dir_out, "PARQUETS")
dir_rds_out <- file.path(dir_out, "RDS")
dir_plots  <- file.path(dir_out, "PLOTS")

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

latam_iso <- c("ARG", "BOL", "BRA", "CHL", "COL", "CRI", "DOM", "ECU",
               "GTM", "HND", "MEX", "PAN", "PER", "PRY", "SLV", "URY", "VEN")

cat("Cargando insumos validados de los Bloques A, B y C (dep25_2l_pmm)...\n")
df_rubin  <- arrow::read_parquet(file.path(dir_A_pq, "10_impe_panel_rubin_dep25_2l_pmm.parquet"))
df_hist   <- arrow::read_parquet(file.path(dir_A_pq, "12_ranking_impe_historico_1995_2024_dep25_2l_pmm.parquet"))
df_norm   <- arrow::read_parquet(file.path(dir_A_pq, "08_panel_normalizado_mm_z_dep25_2l_pmm.parquet"))
df_pesos  <- arrow::read_parquet(file.path(dir_A_pq, "07_pesos_pca_varimax_ocde_dep25_2l_pmm.parquet"))
df_alpha  <- arrow::read_parquet(file.path(dir_A_pq, "04_cronbach_alpha_dimensiones.parquet"))

df_sens   <- arrow::read_parquet(file.path(dir_B_pq, "05_resumen_sensibilidad_escenarios.parquet"))
df_loo    <- arrow::read_parquet(file.path(dir_B_pq, "08_leave_one_out_resumen.parquet"))
df_temp   <- arrow::read_parquet(file.path(dir_B_pq, "11_robustez_temporal_resumen.parquet"))

df_desc24 <- arrow::read_parquet(file.path(dir_C_pq, "01_descomposicion_pilares_2024.parquet"))
df_regpil <- arrow::read_parquet(file.path(dir_C_pq, "03_contribucion_pilares_regresion.parquet"))
df_valext <- arrow::read_parquet(file.path(dir_C_pq, "07_validacion_externa_controles.parquet"))
df_tray   <- arrow::read_parquet(file.path(dir_C_pq, "09_trayectorias_1995_2024_cuadrante.parquet"))

ruta_res_pib <- file.path(dir_C_pq, "08_residuos_impe_vs_pib_nominal_2023.parquet")
tiene_res_pib <- file.exists(ruta_res_pib)
if (tiene_res_pib) {
  df_res_pib <- arrow::read_parquet(ruta_res_pib)
}

anio_min <- min(df_rubin$year, na.rm = TRUE)
anio_max <- max(df_rubin$year, na.rm = TRUE)

# ==============================================================================
# 1. CLUSTERING PROFUNDO: SELECCIÓN DE K (SILHOUETTE + CODO) WARD vs. K-MEANS
# ==============================================================================
cat("\n-> [01] Evaluando K óptimo (K = 2..8) por Silhouette y WSS (Ward vs. K-means)...\n")

df_2024 <- df_rubin %>% filter(year == anio_max) %>% arrange(rango_impe_geom)
df_1995 <- df_rubin %>% filter(year == anio_min) %>% arrange(rango_impe_geom)

mat_2024 <- scale(as.matrix(df_2024[, c("sub_prod_mean", "sub_fin_mean", "sub_tech_mean")]))
rownames(mat_2024) <- df_2024$iso3c
dist_2024 <- dist(mat_2024, method = "euclidean")
hc_ward_24 <- hclust(dist_2024, method = "ward.D2")

lista_eval_k <- list()
idx_k <- 1

for (k_val in 2:8) {
  # Ward jerárquico
  cl_w <- cutree(hc_ward_24, k = k_val)
  sil_w <- mean(cluster::silhouette(cl_w, dist_2024)[, 3])
  wss_w <- 0
  for (g in seq_len(k_val)) {
    sub_m <- mat_2024[cl_w == g, , drop = FALSE]
    cent_g <- colMeans(sub_m)
    wss_w <- wss_w + sum(sweep(sub_m, 2, cent_g, "-")^2)
  }

  # K-means (50 inicios aleatorios)
  km_k <- kmeans(mat_2024, centers = k_val, nstart = 50, iter.max = 100)
  sil_km <- mean(cluster::silhouette(km_k$cluster, dist_2024)[, 3])
  wss_km <- km_k$tot.withinss

  lista_eval_k[[idx_k]] <- tibble(
    K                  = k_val,
    silhouette_ward    = round(sil_w, 4),
    wss_ward           = round(wss_w, 2),
    silhouette_kmeans  = round(sil_km, 4),
    wss_kmeans         = round(wss_km, 2)
  )
  idx_k <- idx_k + 1
}

df_eval_k <- bind_rows(lista_eval_k)
arrow::write_parquet(df_eval_k, file.path(dir_pq_out,  "01_evaluacion_k_silhouette_wss.parquet"))
saveRDS(df_eval_k,              file.path(dir_rds_out, "01_evaluacion_k_silhouette_wss.rds"))
write.csv(df_eval_k,            file.path(dir_tablas,  "01_evaluacion_k_silhouette_wss.csv"), row.names = FALSE)

# ==============================================================================
# 2. CLUSTERING DEFINITIVO (K = 4): WARD Y K-MEANS EN 2024 + TRANSICIONES 1995->2024
# ==============================================================================
cat("-> [02] Calculando clusters K = 4 (Ward y K-means) y matriz de transiciones 1995->2024...\n")

k_opt <- 4
etiquetas_club <- c(
  "Nivel 1: Potencias Multidimensionales",
  "Nivel 2: Economías Avanzadas / Especializadas",
  "Nivel 3: Potencias Emergentes / Intermedias",
  "Nivel 4: Economías en Desarrollo / Rezago"
)

# Ward 2024 ordenado por IMPE medio descendente
cl_w24_raw <- cutree(hc_ward_24, k = k_opt)
ord_w24 <- tibble(iso3c = df_2024$iso3c, impe = df_2024$impe_geom_mean, raw = cl_w24_raw) %>%
  group_by(raw) %>% summarise(m = mean(impe), .groups = "drop") %>%
  arrange(desc(m)) %>% mutate(ward_2024 = row_number())

# K-means 2024 ordenado por IMPE medio descendente
km_24 <- kmeans(mat_2024, centers = k_opt, nstart = 50, iter.max = 100)
ord_km24 <- tibble(iso3c = df_2024$iso3c, impe = df_2024$impe_geom_mean, raw = km_24$cluster) %>%
  group_by(raw) %>% summarise(m = mean(impe), .groups = "drop") %>%
  arrange(desc(m)) %>% mutate(kmeans_2024 = row_number())

# Ward 1995 ordenado por IMPE medio descendente (para matriz de transiciones)
mat_1995 <- scale(as.matrix(df_1995[, c("sub_prod_mean", "sub_fin_mean", "sub_tech_mean")]))
hc_ward_95 <- hclust(dist(mat_1995, method = "euclidean"), method = "ward.D2")
cl_w95_raw <- cutree(hc_ward_95, k = k_opt)
ord_w95 <- tibble(iso3c = df_1995$iso3c, impe = df_1995$impe_geom_mean, raw = cl_w95_raw) %>%
  group_by(raw) %>% summarise(m = mean(impe), .groups = "drop") %>%
  arrange(desc(m)) %>% mutate(ward_1995 = row_number())

df_cl_95 <- tibble(iso3c = df_1995$iso3c, raw = cl_w95_raw) %>%
  left_join(ord_w95 %>% select(raw, ward_1995), by = "raw") %>%
  select(iso3c, ward_1995)

sil_ind_w24 <- cluster::silhouette(cl_w24_raw, dist_2024)[, 3]

df_clusters_comp <- tibble(
  iso3c            = df_2024$iso3c,
  country          = df_2024$country,
  rango_2024       = df_2024$rango_impe_geom,
  impe_2024        = round(df_2024$impe_geom_mean, 2),
  raw_w24          = cl_w24_raw,
  raw_km24         = km_24$cluster,
  silhouette_ward  = round(sil_ind_w24, 3)
) %>%
  left_join(ord_w24  %>% select(raw, ward_2024),   by = c("raw_w24"  = "raw")) %>%
  left_join(ord_km24 %>% select(raw, kmeans_2024), by = c("raw_km24" = "raw")) %>%
  left_join(df_cl_95, by = "iso3c") %>%
  mutate(
    tipologia_ward_2024 = etiquetas_club[ward_2024],
    tipologia_km_2024   = etiquetas_club[kmeans_2024],
    coincide_ward_km    = ward_2024 == kmeans_2024,
    cambio_club_95_24   = ward_1995 - ward_2024,   # positivo = ascendió de nivel
    movimiento_club     = case_when(
      cambio_club_95_24 > 0 ~ paste0("Ascendió (N", ward_1995, " -> N", ward_2024, ")"),
      cambio_club_95_24 < 0 ~ paste0("Descendió (N", ward_1995, " -> N", ward_2024, ")"),
      TRUE                  ~ paste0("Estable (N", ward_2024, ")")
    )
  ) %>%
  select(-raw_w24, -raw_km24)

# Matriz de transiciones 1995 -> 2024
df_transiciones <- df_clusters_comp %>%
  count(ward_1995, ward_2024, name = "n_paises") %>%
  pivot_wider(names_from = ward_2024, values_from = n_paises,
              names_prefix = "Destino_2024_N", values_fill = 0) %>%
  mutate(Origen_1995 = paste0("Nivel_", ward_1995), .before = 1) %>%
  select(-ward_1995)

arrow::write_parquet(df_clusters_comp, file.path(dir_pq_out,  "02_clusters_ward_kmeans_transiciones.parquet"))
saveRDS(list(clusters = df_clusters_comp, ward_2024 = hc_ward_24, kmeans_2024 = km_24,
             ward_1995 = hc_ward_95, transiciones = df_transiciones),
        file.path(dir_rds_out, "02_clusters_ward_kmeans_transiciones.rds"))
write.csv(df_clusters_comp,            file.path(dir_tablas,  "02_clusters_ward_kmeans_transiciones.csv"), row.names = FALSE)

arrow::write_parquet(df_transiciones,  file.path(dir_pq_out,  "03_matriz_transiciones_clusters_1995_2024.parquet"))
saveRDS(df_transiciones,               file.path(dir_rds_out, "03_matriz_transiciones_clusters_1995_2024.rds"))
write.csv(df_transiciones,             file.path(dir_tablas,  "03_matriz_transiciones_clusters_1995_2024.csv"), row.names = FALSE)

# ==============================================================================
# 3. ANÁLISIS PROFUNDO: CONVERGENCIA SIGMA, CONVERGENCIA BETA Y VOLATILIDAD
# ==============================================================================
cat("-> [03] Calculando convergencia Sigma (1995-2024), convergencia Beta y volatilidad...\n")

# 3.1 Convergencia Sigma anual (dispersión entre países 1995-2024)
df_sigma <- df_rubin %>%
  group_by(year) %>%
  summarise(
    media_impe = round(mean(impe_geom_mean), 3),
    sd_impe    = round(sd(impe_geom_mean), 3),
    cv_impe    = round(sd(impe_geom_mean) / mean(impe_geom_mean), 4),
    iqr_impe   = round(IQR(impe_geom_mean), 3),
    p90_p10    = round(as.numeric(quantile(impe_geom_mean, 0.90)) -
                       as.numeric(quantile(impe_geom_mean, 0.10)), 3),
    sd_prod    = round(sd(sub_prod_mean), 3),
    sd_fin     = round(sd(sub_fin_mean), 3),
    sd_tech    = round(sd(sub_tech_mean), 3),
    .groups = "drop"
  )

arrow::write_parquet(df_sigma, file.path(dir_pq_out,  "04_convergencia_sigma_1995_2024.parquet"))
saveRDS(df_sigma,              file.path(dir_rds_out, "04_convergencia_sigma_1995_2024.rds"))
write.csv(df_sigma,            file.path(dir_tablas,  "04_convergencia_sigma_1995_2024.csv"), row.names = FALSE)

# 3.2 Convergencia Beta absoluta (crecimiento anualizado vs. log nivel inicial 1995)
n_anios <- anio_max - anio_min
df_beta_data <- df_tray %>%
  mutate(
    crec_impe_anual = (log(impe_2024) - log(impe_1995)) / n_anios,
    crec_prod_anual = (log(prod_2024) - log(prod_1995)) / n_anios,
    crec_fin_anual  = (log(fin_2024)  - log(fin_1995))  / n_anios,
    crec_tech_anual = (log(tech_2024) - log(tech_1995)) / n_anios
  )

modelos_beta <- list(
  IMPE        = lm(crec_impe_anual ~ log(impe_1995), data = df_beta_data),
  Productiva  = lm(crec_prod_anual ~ log(prod_1995), data = df_beta_data),
  Financiera  = lm(crec_fin_anual  ~ log(fin_1995),  data = df_beta_data),
  Tecnologica = lm(crec_tech_anual ~ log(tech_1995), data = df_beta_data)
)

lista_beta_res <- list()
for (nm in names(modelos_beta)) {
  sm <- summary(modelos_beta[[nm]])
  b1 <- sm$coefficients[2, 1]
  se1 <- sm$coefficients[2, 2]
  p1 <- sm$coefficients[2, 4]
  lista_beta_res[[nm]] <- tibble(
    indice            = nm,
    beta_convergencia = round(b1, 5),
    error_estandar    = round(se1, 5),
    p_valor           = signif(p1, 4),
    r2                = round(sm$r.squared, 4),
    velocidad_pct_ano = round(-b1 * 100, 3),
    hay_convergencia  = (b1 < 0) & (p1 < 0.05)
  )
}
df_beta_res <- bind_rows(lista_beta_res)

arrow::write_parquet(df_beta_res, file.path(dir_pq_out,  "05_convergencia_beta_1995_2024.parquet"))
saveRDS(list(tabla = df_beta_res, modelos = modelos_beta),
        file.path(dir_rds_out, "05_convergencia_beta_1995_2024.rds"))
write.csv(df_beta_res,            file.path(dir_tablas,  "05_convergencia_beta_1995_2024.csv"), row.names = FALSE)

# 3.3 Volatilidad y estabilidad histórica por país (1995-2024)
df_vol <- df_rubin %>%
  group_by(iso3c, country) %>%
  summarise(
    impe_min_hist    = round(min(impe_geom_mean), 2),
    impe_max_hist    = round(max(impe_geom_mean), 2),
    impe_sd_temporal = round(sd(impe_geom_mean), 2),
    mejor_rango_hist = min(rango_impe_geom),
    peor_rango_hist  = max(rango_impe_geom),
    rango_sd_temp    = round(sd(rango_impe_geom), 2),
    .groups = "drop"
  )

arrow::write_parquet(df_vol, file.path(dir_pq_out,  "06_volatilidad_historica_paises.parquet"))
saveRDS(df_vol,              file.path(dir_rds_out, "06_volatilidad_historica_paises.rds"))
write.csv(df_vol,            file.path(dir_tablas,  "06_volatilidad_historica_paises.csv"), row.names = FALSE)

# ==============================================================================
# 4. APORTE EXACTO DE CADA INDICADOR PONDERADO POR PESOS PCA-VARIMAX (2024)
# ==============================================================================
cat("-> [04] Calculando aporte ponderado de los 20 indicadores por país (2024)...\n")

w_vec <- df_pesos$peso_pca_varimax
names(w_vec) <- df_pesos$variable

df_norm_24 <- df_norm %>%
  filter(year == anio_max) %>%
  group_by(iso3c, country) %>%
  summarise(across(all_of(paste0("mm_", vars_impe)), ~ mean(.x, na.rm = TRUE)), .groups = "drop")

df_aporte_ind <- df_norm_24 %>% select(iso3c, country)
for (v in vars_impe) {
  df_aporte_ind[[paste0("aporte_", v)]] <- round(df_norm_24[[paste0("mm_", v)]] * w_vec[[v]], 3)
}

df_aporte_ind <- df_2024 %>%
  select(rango_impe_geom, iso3c, impe_geom_mean, sub_prod_mean, sub_fin_mean, sub_tech_mean) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2))) %>%
  left_join(df_aporte_ind, by = "iso3c") %>%
  arrange(rango_impe_geom)

arrow::write_parquet(df_aporte_ind, file.path(dir_pq_out,  "07_aporte_ponderado_20indicadores_2024.parquet"))
saveRDS(df_aporte_ind,              file.path(dir_rds_out, "07_aporte_ponderado_20indicadores_2024.rds"))
write.csv(df_aporte_ind,            file.path(dir_tablas,  "07_aporte_ponderado_20indicadores_2024.csv"), row.names = FALSE)

# ==============================================================================
# 5. TABLA MAESTRA DEFINITIVA PARA EL CAPÍTULO IV DE LA TEG (75 PAÍSES)
# ==============================================================================
cat("-> [05] Construyendo Tabla Maestra Definitiva del IMPE (75 países)...\n")

df_maestra <- df_desc24 %>%
  left_join(
    df_clusters_comp %>% select(iso3c, ward_2024, tipologia_ward_2024, kmeans_2024,
                                coincide_ward_km, silhouette_ward, ward_1995, movimiento_club),
    by = "iso3c"
  ) %>%
  left_join(
    df_tray %>% select(iso3c, impe_1995, rango_1995, cambio_impe_95_24,
                       cambio_rango_95_24, cagr_impe_pct, cuadrante_ocde),
    by = "iso3c"
  ) %>%
  left_join(
    df_hist %>% select(iso3c, impe_geom_1995_2024, rango_final_1995_2024),
    by = "iso3c"
  ) %>%
  left_join(df_vol %>% select(-country), by = "iso3c")

if (tiene_res_pib) {
  df_maestra <- df_maestra %>%
    left_join(
      df_res_pib %>% select(iso3c, impe_esperado_por_pib, residuo_impe_pib),
      by = "iso3c"
    )
}

df_maestra <- df_maestra %>% arrange(rango_impe_geom)

arrow::write_parquet(df_maestra, file.path(dir_pq_out,  "08_tabla_maestra_impe_capitulo4_TEG.parquet"))
saveRDS(df_maestra,              file.path(dir_rds_out, "08_tabla_maestra_impe_capitulo4_TEG.rds"))
write.csv(df_maestra,            file.path(dir_tablas,  "08_tabla_maestra_impe_capitulo4_TEG.csv"), row.names = FALSE)

# ==============================================================================
# 6. GRÁFICOS DEL BLOQUE D (CONVERGENCIA SIGMA/BETA Y SILHOUETTE)
# ==============================================================================
cat("-> [06] Generando gráficos de convergencia Sigma/Beta y evaluación de clusters...\n")

p_sig <- ggplot(df_sigma, aes(x = year)) +
  geom_line(aes(y = sd_impe, color = "IMPE Global"), linewidth = 1.2) +
  geom_line(aes(y = sd_prod, color = "Productiva"),  linewidth = 0.9, linetype = "dashed") +
  geom_line(aes(y = sd_fin,  color = "Financiera"),  linewidth = 0.9, linetype = "dashed") +
  geom_line(aes(y = sd_tech, color = "Tecnológica"), linewidth = 0.9, linetype = "dashed") +
  scale_color_manual(values = c("IMPE Global" = "#111827", "Productiva" = "#0F6E6E",
                                "Financiera" = "#B84A27", "Tecnológica" = "#2B59C3"), name = "Serie") +
  labs(
    title = "Convergencia Sigma (1995-2024): Desviación Estándar entre Países",
    subtitle = "Evolución de la dispersión internacional del IMPE y sus tres pilares",
    x = "Año", y = "Desviación estándar (escala 1 - 100)"
  ) +
  theme_minimal(base_size = 10.5) + theme(legend.position = "top")

ggsave(file.path(dir_plots, "01_convergencia_sigma_1995_2024.png"),
       plot = p_sig, width = 9.5, height = 6, dpi = 300, bg = "white")

p_beta <- ggplot(df_beta_data, aes(x = log(impe_1995), y = crec_impe_anual * 100)) +
  geom_smooth(method = "lm", color = "#B84A27", fill = "#FDE8E2", linewidth = 0.9) +
  geom_point(color = "#0F6E6E", size = 2.4, alpha = 0.85) +
  geom_text(aes(label = iso3c), size = 2.5, vjust = -0.7) +
  labs(
    title = "Convergencia Beta Absoluta del IMPE (1995-2024)",
    subtitle = paste0("Beta = ", df_beta_res$beta_convergencia[1],
                      " | p = ", df_beta_res$p_valor[1],
                      " | R2 = ", df_beta_res$r2[1]),
    x = "log(IMPE inicial en 1995)",
    y = "Tasa de crecimiento promedio anual compuesto (%)"
  ) +
  theme_minimal(base_size = 10.5)

ggsave(file.path(dir_plots, "02_convergencia_beta_1995_2024.png"),
       plot = p_beta, width = 9.5, height = 6.2, dpi = 300, bg = "white")

# ==============================================================================
# 7. EXPORTACIÓN DEL LIBRO EXCEL DEFINITIVO PARA EL CAPÍTULO IV DE LA TEG
# ==============================================================================
cat("-> [07] Generando Excel definitivo con openxlsx...\n")

wb <- openxlsx::createWorkbook()

st_header <- openxlsx::createStyle(
  fontName = "Calibri", fontSize = 11, fontColour = "#FFFFFF",
  fgFill = "#0F4C5C", halign = "center", valign = "center",
  textDecoration = "bold", border = "TopBottomLeftRight", borderColour = "#D1D5DB"
)
st_title <- openxlsx::createStyle(
  fontName = "Calibri", fontSize = 14, fontColour = "#0F4C5C", textDecoration = "bold"
)

hojas_excel <- list(
  "01_Resumen_Maestra_2024"    = df_maestra,
  "02_Pesos_PCA_Varimax"       = df_pesos,
  "03_Panel_Completo_1995_2024" = df_rubin,
  "04_Ranking_Hist_1995_2024"  = df_hist,
  "05_Clusters_y_Transiciones" = df_clusters_comp,
  "06_Matriz_Transiciones"     = df_transiciones,
  "07_Eval_K_Silhouette"       = df_eval_k,
  "08_Convergencia_Sigma_Beta" = df_sigma,
  "09_Convergencia_Beta_OLS"   = df_beta_res,
  "10_Aporte_20Indicadores_24" = df_aporte_ind,
  "11_Sensibilidad_Paso7"      = df_sens,
  "12_Leave_One_Out"           = df_loo,
  "13_Validacion_Externa_P9"   = df_valext,
  "14_Regresion_Pilares"       = df_regpil
)

for (nom_hoja in names(hojas_excel)) {
  openxlsx::addWorksheet(wb, nom_hoja)
  df_h <- hojas_excel[[nom_hoja]]
  openxlsx::writeData(wb, sheet = nom_hoja, x = df_h, startRow = 1, startCol = 1,
                      headerStyle = st_header, borders = "rows", borderColour = "#E5E7EB")
  openxlsx::freezePane(wb, sheet = nom_hoja, firstRow = TRUE)
  openxlsx::setColWidths(wb, sheet = nom_hoja, cols = seq_len(ncol(df_h)), widths = "auto")
}

ruta_xlsx <- file.path(dir_out, "IMPE_Resultados_Definitivos_Capitulo4_TEG.xlsx")
openxlsx::saveWorkbook(wb, ruta_xlsx, overwrite = TRUE)

cat("\n====================================================================\n")
cat("BLOQUE D FINALIZADO CON TRAZABILIDAD COMPLETA (PARQUET + RDS + EXCEL)\n")
cat("Excel definitivo :", ruta_xlsx, "\n")
cat("Parquets         :", dir_pq_out, "\n")
cat("RDS              :", dir_rds_out, "\n")
cat("Tablas CSV       :", dir_tablas, "\n")
cat("====================================================================\n")
cat("\n=== EVALUACIÓN K ÓPTIMO (SILHOUETTE) ===\n")
print(df_eval_k)
cat("\n=== CONVERGENCIA BETA (1995-2024) ===\n")
print(df_beta_res)
cat("\n=== MATRIZ DE TRANSICIONES DE CLUSTER (1995 -> 2024) ===\n")
print(df_transiciones)
