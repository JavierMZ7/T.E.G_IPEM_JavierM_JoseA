# ==============================================================================
# IMPE 1995-2024 — BLOQUE C: DESAGREGACIÓN, VALIDACIÓN EXTERNA Y VISUALIZACIÓN
# (PASOS 8, 9 Y 10 DE LA METODOLOGÍA OCDE/JRC 2008)
# CON TRAZABILIDAD COMPLETA (PARQUET + RDS EN CADA TRANSFORMACIÓN Y CÁLCULO)
# ==============================================================================
# Referencia metodológica:
#   OECD / JRC (2008). Handbook on Constructing Composite Indicators:
#   Methodology and User Guide.
#   - Paso 8 (Back to the Data, pp. 132-136):
#       * Descomposición por pilares (Productiva, Financiera, Tecnológica),
#         brechas frente al líder y equilibrio multidimensional por país.
#       * Contribución estadística de cada pilar al IMPE (regresión
#         estandarizada / coeficientes beta y R2, estilo Fig. 26 OCDE).
#       * Tipologías de poder económico mediante clustering jerárquico de
#         Ward (hclust ward.D2) sobre los 3 pilares estandarizados.
#   - Paso 9 (Links to Other Variables, pp. 137-139):
#       * Validación externa frente a las variables de control reservadas
#         desde el inicio (ctrl_pib_nominal y crtl_eci_rank).
#       * Control estricto de no circularidad (OCDE 2008, p. 40): al validar
#         contra crtl_eci_rank se construye también IMPE_sin_ECI (excluyendo
#         prod_eci) para eliminar cualquier doble conteo.
#       * Residuos IMPE vs. log(PIB nominal) para detectar economías que
#         rinden por encima o por debajo de su tamaño económico bruto.
#   - Paso 10 (Presentation and Dissemination, pp. 140-148):
#       * Series temporales 1995-2024 de potencias y América Latina (Fig. 8).
#       * Cuadrante de nivel actual (2024) vs. cambio histórico 1995-2024
#         (Fig. 9 OCDE: líderes en ascenso, maduros, emergentes, rezagados).
#
# Trazabilidad total:
#   Cada cálculo intermedio y final se guarda simultáneamente en:
#     - DATA/IMPE_OCDE/BLOQUE_C/PARQUETS/  (.parquet)
#     - DATA/IMPE_OCDE/BLOQUE_C/RDS/       (.rds)
#     - DATA/IMPE_OCDE/BLOQUE_C/TABLAS/    (.csv para lectura rápida/tesis)
# ==============================================================================

library(tidyverse)
library(arrow)

# ==============================================================================
# 0. DIRECTORIOS, INSUMOS DEL BLOQUE A Y DETECCIÓN DE VARIABLES DE CONTROL
# ==============================================================================
dir_parquets   <- "DATA/PARQUETS"
dir_bloqueA_pq <- "DATA/IMPE_OCDE/BLOQUE_A/PARQUETS"
dir_out        <- "DATA/IMPE_OCDE/BLOQUE_C"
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

colores_dim <- c(
  "Productiva"  = "#0F6E6E",
  "Financiera"  = "#B84A27",
  "Tecnologica" = "#2B59C3"
)

latam_iso <- c("ARG", "BOL", "BRA", "CHL", "COL", "CRI", "DOM", "ECU",
               "GTM", "HND", "MEX", "PAN", "PER", "PRY", "SLV", "URY", "VEN")

potencias_iso <- c("USA", "CHN", "CHE", "JPN", "KOR", "SGP", "DEU", "GBR", "IND")

# Cargar insumos del Bloque A (modelo principal dep25_2l_pmm)
cat("Cargando insumos del Bloque A (dep25_2l_pmm)...\n")
df_rubin  <- arrow::read_parquet(file.path(dir_bloqueA_pq, "10_impe_panel_rubin_dep25_2l_pmm.parquet"))
df_hist   <- arrow::read_parquet(file.path(dir_bloqueA_pq, "12_ranking_impe_historico_1995_2024_dep25_2l_pmm.parquet"))
df_norm   <- arrow::read_parquet(file.path(dir_bloqueA_pq, "08_panel_normalizado_mm_z_dep25_2l_pmm.parquet"))
df_pesos  <- arrow::read_parquet(file.path(dir_bloqueA_pq, "07_pesos_pca_varimax_ocde_dep25_2l_pmm.parquet"))

anio_min <- min(df_rubin$year, na.rm = TRUE)
anio_max <- max(df_rubin$year, na.rm = TRUE)
anio_obs <- 2023

# ==============================================================================
# 1. PASO 8 OCDE: DESCOMPOSICIÓN POR PILARES, BRECHAS Y CONTRIBUCIÓN ESTADÍSTICA
# ==============================================================================
cat("\n-> [01] Calculando descomposición por pilares y brechas frente al líder...\n")

df_2024 <- df_rubin %>%
  filter(year == anio_max) %>%
  arrange(rango_impe_geom)

lider_2024_score <- max(df_2024$impe_geom_mean, na.rm = TRUE)

df_desc_2024 <- df_2024 %>%
  mutate(
    suma_pilares      = sub_prod_mean + sub_fin_mean + sub_tech_mean,
    aporte_prod_pct   = round((sub_prod_mean / suma_pilares) * 100, 2),
    aporte_fin_pct    = round((sub_fin_mean  / suma_pilares) * 100, 2),
    aporte_tech_pct   = round((sub_tech_mean / suma_pilares) * 100, 2),
    pilar_mas_fuerte  = case_when(
      sub_prod_mean >= sub_fin_mean & sub_prod_mean >= sub_tech_mean ~ "Productiva",
      sub_fin_mean  >= sub_prod_mean & sub_fin_mean >= sub_tech_mean ~ "Financiera",
      TRUE ~ "Tecnologica"
    ),
    pilar_mas_debil   = case_when(
      sub_prod_mean <= sub_fin_mean & sub_prod_mean <= sub_tech_mean ~ "Productiva",
      sub_fin_mean  <= sub_prod_mean & sub_fin_mean <= sub_tech_mean ~ "Financiera",
      TRUE ~ "Tecnologica"
    ),
    ratio_equilibrio  = round(pmin(sub_prod_mean, sub_fin_mean, sub_tech_mean) /
                              pmax(sub_prod_mean, sub_fin_mean, sub_tech_mean), 3),
    brecha_vs_lider   = round(impe_geom_mean - lider_2024_score, 2),
    pct_del_lider     = round((impe_geom_mean / lider_2024_score) * 100, 2),
    es_latam          = iso3c %in% latam_iso
  ) %>%
  select(
    rango_impe_geom, iso3c, country, es_latam, impe_geom_mean, impe_geom_se,
    sub_prod_mean, sub_fin_mean, sub_tech_mean,
    aporte_prod_pct, aporte_fin_pct, aporte_tech_pct,
    pilar_mas_fuerte, pilar_mas_debil, ratio_equilibrio,
    brecha_vs_lider, pct_del_lider
  )

arrow::write_parquet(df_desc_2024, file.path(dir_pq_out,  "01_descomposicion_pilares_2024.parquet"))
saveRDS(df_desc_2024,              file.path(dir_rds_out, "01_descomposicion_pilares_2024.rds"))
write.csv(df_desc_2024,            file.path(dir_tablas,  "01_descomposicion_pilares_2024.csv"), row.names = FALSE)

# Descomposición histórica 1995-2024
lider_hist_score <- max(df_hist$impe_geom_1995_2024, na.rm = TRUE)

df_desc_hist <- df_hist %>%
  mutate(
    suma_pilares      = sub_prod_1995_2024 + sub_fin_1995_2024 + sub_tech_1995_2024,
    aporte_prod_pct   = round((sub_prod_1995_2024 / suma_pilares) * 100, 2),
    aporte_fin_pct    = round((sub_fin_1995_2024  / suma_pilares) * 100, 2),
    aporte_tech_pct   = round((sub_tech_1995_2024 / suma_pilares) * 100, 2),
    ratio_equilibrio  = round(pmin(sub_prod_1995_2024, sub_fin_1995_2024, sub_tech_1995_2024) /
                              pmax(sub_prod_1995_2024, sub_fin_1995_2024, sub_tech_1995_2024), 3),
    brecha_vs_lider   = round(impe_geom_1995_2024 - lider_hist_score, 2),
    pct_del_lider     = round((impe_geom_1995_2024 / lider_hist_score) * 100, 2),
    es_latam          = iso3c %in% latam_iso
  )

arrow::write_parquet(df_desc_hist, file.path(dir_pq_out,  "02_descomposicion_pilares_historico.parquet"))
saveRDS(df_desc_hist,              file.path(dir_rds_out, "02_descomposicion_pilares_historico.rds"))
write.csv(df_desc_hist,            file.path(dir_tablas,  "02_descomposicion_pilares_historico.csv"), row.names = FALSE)

# Contribución estadística de cada pilar al IMPE (Regresión estandarizada, OCDE Fig. 26)
cat("-> [02] Calculando contribución estadística de cada pilar (betas estandarizados)...\n")

periodos_reg <- list(
  "2024"      = df_rubin %>% filter(year == anio_max),
  "2023"      = df_rubin %>% filter(year == anio_obs),
  "1995-2024" = df_rubin
)

lista_reg_pilares <- list()
for (per in names(periodos_reg)) {
  df_p <- periodos_reg[[per]]
  df_z <- tibble(
    y    = as.numeric(scale(df_p$impe_geom_mean)),
    prod = as.numeric(scale(df_p$sub_prod_mean)),
    fin  = as.numeric(scale(df_p$sub_fin_mean)),
    tech = as.numeric(scale(df_p$sub_tech_mean))
  )
  fit_p <- lm(y ~ prod + fin + tech, data = df_z)
  sm_p  <- summary(fit_p)
  coefs <- coef(fit_p)

  lista_reg_pilares[[per]] <- tibble(
    periodo          = per,
    n_obs            = nrow(df_p),
    pilar            = c("Productiva", "Financiera", "Tecnologica"),
    beta_estandariz  = round(as.numeric(coefs[c("prod", "fin", "tech")]), 4),
    peso_beta_rel_pct = round(abs(as.numeric(coefs[c("prod", "fin", "tech")])) /
                              sum(abs(as.numeric(coefs[c("prod", "fin", "tech")]))) * 100, 2),
    cor_pearson_impe = round(c(
      cor(df_p$sub_prod_mean, df_p$impe_geom_mean),
      cor(df_p$sub_fin_mean,  df_p$impe_geom_mean),
      cor(df_p$sub_tech_mean, df_p$impe_geom_mean)
    ), 4),
    cor_spearman_impe = round(c(
      cor(df_p$sub_prod_mean, df_p$impe_geom_mean, method = "spearman"),
      cor(df_p$sub_fin_mean,  df_p$impe_geom_mean, method = "spearman"),
      cor(df_p$sub_tech_mean, df_p$impe_geom_mean, method = "spearman")
    ), 4),
    r2_modelo        = round(sm_p$r.squared, 5)
  )
}

df_reg_pilares <- bind_rows(lista_reg_pilares)
arrow::write_parquet(df_reg_pilares, file.path(dir_pq_out,  "03_contribucion_pilares_regresion.parquet"))
saveRDS(df_reg_pilares,              file.path(dir_rds_out, "03_contribucion_pilares_regresion.rds"))
write.csv(df_reg_pilares,            file.path(dir_tablas,  "03_contribucion_pilares_regresion.csv"), row.names = FALSE)

# ==============================================================================
# 2. PASO 8b OCDE: CLUSTERING JERÁRQUICO DE PAÍSES (MÉTODO DE WARD, 2024)
# ==============================================================================
cat("-> [03] Ejecutando clustering jerárquico (Ward) para tipologías de poder económico...\n")

mat_cl <- df_2024 %>%
  select(sub_prod_mean, sub_fin_mean, sub_tech_mean) %>%
  scale()
rownames(mat_cl) <- df_2024$iso3c

dist_cl <- dist(mat_cl, method = "euclidean")
hc_ward <- hclust(dist_cl, method = "ward.D2")

# Cortar en K = 4 tipologías y reordenar los clusters por IMPE promedio descendente
k_clusters <- 4
grupos_raw <- cutree(hc_ward, k = k_clusters)

df_cl_tmp <- df_2024 %>%
  mutate(cluster_raw = as.integer(grupos_raw))

orden_cl <- df_cl_tmp %>%
  group_by(cluster_raw) %>%
  summarise(impe_medio = mean(impe_geom_mean), .groups = "drop") %>%
  arrange(desc(impe_medio)) %>%
  mutate(
    cluster_id = row_number(),
    tipologia  = c(
      "Nivel 1: Potencias Multidimensionales",
      "Nivel 2: Economías Avanzadas / Especializadas",
      "Nivel 3: Potencias Emergentes / Intermedias",
      "Nivel 4: Economías en Desarrollo / Rezago"
    )
  )

df_clusters_2024 <- df_cl_tmp %>%
  left_join(orden_cl %>% select(cluster_raw, cluster_id, tipologia), by = "cluster_raw") %>%
  select(
    cluster_id, tipologia, rango_impe_geom, iso3c, country,
    impe_geom_mean, sub_prod_mean, sub_fin_mean, sub_tech_mean
  ) %>%
  arrange(cluster_id, rango_impe_geom)

df_perfiles_cl <- df_clusters_2024 %>%
  group_by(cluster_id, tipologia) %>%
  summarise(
    n_paises       = n(),
    impe_medio     = round(mean(impe_geom_mean), 2),
    impe_min       = round(min(impe_geom_mean), 2),
    impe_max       = round(max(impe_geom_mean), 2),
    prod_medio     = round(mean(sub_prod_mean), 2),
    fin_medio      = round(mean(sub_fin_mean), 2),
    tech_medio     = round(mean(sub_tech_mean), 2),
    paises_ejemplo = paste(head(iso3c, 6), collapse = ", "),
    .groups = "drop"
  )

arrow::write_parquet(df_clusters_2024, file.path(dir_pq_out,  "04_clusters_paises_2024.parquet"))
saveRDS(list(clusters = df_clusters_2024, hclust_ward = hc_ward, dist = dist_cl),
        file.path(dir_rds_out, "04_clusters_paises_2024.rds"))
write.csv(df_clusters_2024,            file.path(dir_tablas,  "04_clusters_paises_2024.csv"), row.names = FALSE)

arrow::write_parquet(df_perfiles_cl, file.path(dir_pq_out,  "05_perfiles_clusters_2024.parquet"))
saveRDS(df_perfiles_cl,              file.path(dir_rds_out, "05_perfiles_clusters_2024.rds"))
write.csv(df_perfiles_cl,            file.path(dir_tablas,  "05_perfiles_clusters_2024.csv"), row.names = FALSE)

# ==============================================================================
# 3. PASO 9 OCDE: VALIDACIÓN EXTERNA CON VARIABLES DE CONTROL
#    (ctrl_pib_nominal y crtl_eci_rank + IMPE sin prod_eci para no doble conteo)
# ==============================================================================
cat("-> [04] Construyendo IMPE sin prod_eci (control de no doble conteo OCDE p. 40)...\n")

w_vec <- df_pesos$peso_pca_varimax
names(w_vec) <- df_pesos$variable

w_p_no_eci <- w_vec[setdiff(dimensiones$Productiva, "prod_eci")]
w_p_no_eci <- w_p_no_eci / sum(w_p_no_eci)
w_f_full   <- w_vec[dimensiones$Financiera]
w_t_full   <- w_vec[dimensiones$Tecnologica]

mat_mm_p <- as.matrix(df_norm[, paste0("mm_", names(w_p_no_eci))])
mat_mm_f <- as.matrix(df_norm[, paste0("mm_", names(w_f_full))])
mat_mm_t <- as.matrix(df_norm[, paste0("mm_", names(w_t_full))])

sub_p_no_eci <- as.numeric(mat_mm_p %*% w_p_no_eci)
sub_f_full   <- as.numeric(mat_mm_f %*% w_f_full)
sub_t_full   <- as.numeric(mat_mm_t %*% w_t_full)

df_sin_eci_rubin <- tibble(
  .imp         = df_norm$.imp,
  iso3c        = df_norm$iso3c,
  year         = df_norm$year,
  impe_sin_eci = (sub_p_no_eci * sub_f_full * sub_t_full)^(1 / 3)
) %>%
  group_by(iso3c, year) %>%
  summarise(impe_sin_eci_mean = mean(impe_sin_eci), .groups = "drop")

arrow::write_parquet(df_sin_eci_rubin, file.path(dir_pq_out,  "06_impe_sin_eci_panel_rubin.parquet"))
saveRDS(df_sin_eci_rubin,              file.path(dir_rds_out, "06_impe_sin_eci_panel_rubin.rds"))

# Localizar automáticamente las variables de control (ctrl_pib_nominal, crtl_eci_rank)
cat("-> [05] Localizando variables de control (ctrl_pib_nominal, crtl_eci_rank)...\n")

rutas_candidatas_ctrl <- c(
  file.path(dir_parquets, "paises_dep_25_interp_3ano_log.parquet"),
  file.path(dir_parquets, "paises_dep_25_interp_3ano.parquet"),
  file.path(dir_bloqueA_pq, "01_panel_winsorizado_dep25_2l_pmm.parquet"),
  list.files(dir_parquets, pattern = "\\.parquet$", full.names = TRUE)
)
rutas_candidatas_ctrl <- unique(rutas_candidatas_ctrl[file.exists(rutas_candidatas_ctrl)])

df_ctrl <- NULL
for (rc in rutas_candidatas_ctrl) {
  df_try <- arrow::read_parquet(rc)
  cols_ctrl <- grep("^(ctrl_|crtl_)", colnames(df_try), value = TRUE)
  if (length(cols_ctrl) > 0 && all(c("iso3c", "year") %in% colnames(df_try))) {
    cat("   Controles encontrados en:", basename(rc), "->", paste(cols_ctrl, collapse = ", "), "\n")
    df_ctrl <- df_try %>%
      select(iso3c, year, all_of(cols_ctrl)) %>%
      distinct(iso3c, year, .keep_all = TRUE)
    break
  }
}

if (!is.null(df_ctrl)) {
  df_val_panel <- df_rubin %>%
    left_join(df_sin_eci_rubin, by = c("iso3c", "year")) %>%
    left_join(df_ctrl, by = c("iso3c", "year"))

  # Crear log(PIB nominal) si existe ctrl_pib_nominal
  tiene_pib <- "ctrl_pib_nominal" %in% colnames(df_val_panel)
  tiene_eci <- "crtl_eci_rank"    %in% colnames(df_val_panel)

  if (tiene_pib) {
    df_val_panel <- df_val_panel %>%
      mutate(log_ctrl_pib_nominal = ifelse(ctrl_pib_nominal > 0, log(ctrl_pib_nominal), NA_real_))
  }

  # Evaluar correlaciones y R2 en 2024, 2023 y panel completo 1995-2024
  ventanas_val <- list(
    "2024"      = df_val_panel %>% filter(year == anio_max),
    "2023"      = df_val_panel %>% filter(year == anio_obs),
    "1995-2024" = df_val_panel
  )

  lista_val_ext <- list()
  idx_v <- 1

  for (per in names(ventanas_val)) {
    dv <- ventanas_val[[per]]

    pares_test <- list()
    if (tiene_pib) {
      pares_test[["IMPE vs. log(PIB nominal)"]] <- c("impe_geom_mean", "log_ctrl_pib_nominal")
      pares_test[["IMPE vs. PIB nominal (niveles)"]] <- c("impe_geom_mean", "ctrl_pib_nominal")
    }
    if (tiene_eci) {
      pares_test[["IMPE vs. ECI Rank (completo)"]] <- c("impe_geom_mean", "crtl_eci_rank")
      pares_test[["IMPE_sin_ECI vs. ECI Rank (sin doble conteo OCDE)"]] <- c("impe_sin_eci_mean", "crtl_eci_rank")
    }

    for (nom_test in names(pares_test)) {
      vx <- pares_test[[nom_test]][1]
      vy <- pares_test[[nom_test]][2]
      sub_xy <- dv %>% select(x = all_of(vx), y = all_of(vy)) %>% drop_na()

      if (nrow(sub_xy) >= 10) {
        ct_p <- cor.test(sub_xy$x, sub_xy$y, method = "pearson")
        ct_s <- suppressWarnings(cor.test(sub_xy$x, sub_xy$y, method = "spearman"))
        fit_xy <- lm(x ~ y, data = sub_xy)

        lista_val_ext[[idx_v]] <- tibble(
          periodo       = per,
          prueba        = nom_test,
          n_obs         = nrow(sub_xy),
          cor_pearson   = round(unname(ct_p$estimate), 4),
          p_val_pearson = signif(ct_p$p.value, 3),
          cor_spearman  = round(unname(ct_s$estimate), 4),
          p_val_spearman = signif(ct_s$p.value, 3),
          r2_ols        = round(summary(fit_xy)$r.squared, 4)
        )
        idx_v <- idx_v + 1
      }
    }
  }

  df_val_ext <- bind_rows(lista_val_ext)
  arrow::write_parquet(df_val_ext, file.path(dir_pq_out,  "07_validacion_externa_controles.parquet"))
  saveRDS(df_val_ext,              file.path(dir_rds_out, "07_validacion_externa_controles.rds"))
  write.csv(df_val_ext,            file.path(dir_tablas,  "07_validacion_externa_controles.csv"), row.names = FALSE)

  # Residuos IMPE vs. log(PIB nominal) en el año más reciente con buena cobertura (2023 y 2024)
  if (tiene_pib) {
    dv_res <- df_val_panel %>%
      filter(year == anio_obs) %>%
      drop_na(impe_geom_mean, log_ctrl_pib_nominal)

    if (nrow(dv_res) >= 15) {
      fit_pib <- lm(impe_geom_mean ~ log_ctrl_pib_nominal, data = dv_res)
      df_residuos_pib <- dv_res %>%
        mutate(
          impe_esperado_por_pib = round(predict(fit_pib), 2),
          residuo_impe_pib      = round(impe_geom_mean - predict(fit_pib), 2)
        ) %>%
        select(
          year, rango_impe_geom, iso3c, country, impe_geom_mean,
          ctrl_pib_nominal, log_ctrl_pib_nominal,
          impe_esperado_por_pib, residuo_impe_pib
        ) %>%
        arrange(desc(residuo_impe_pib))

      arrow::write_parquet(df_residuos_pib, file.path(dir_pq_out,  "08_residuos_impe_vs_pib_nominal_2023.parquet"))
      saveRDS(list(tabla = df_residuos_pib, modelo_ols = fit_pib),
              file.path(dir_rds_out, "08_residuos_impe_vs_pib_nominal_2023.rds"))
      write.csv(df_residuos_pib,            file.path(dir_tablas,  "08_residuos_impe_vs_pib_nominal_2023.csv"), row.names = FALSE)
    }
  }
} else {
  message("Aviso: no se encontraron columnas ctrl_pib_nominal / crtl_eci_rank en DATA/PARQUETS/.")
  df_val_panel <- df_rubin %>% left_join(df_sin_eci_rubin, by = c("iso3c", "year"))
  df_val_ext   <- tibble()
  tiene_pib    <- FALSE
  tiene_eci    <- FALSE
}

# ==============================================================================
# 4. PASO 10 OCDE: TRAYECTORIAS 1995-2024 (NIVEL VS. TENDENCIA — FIGURA 9)
# ==============================================================================
cat("-> [06] Calculando trayectorias históricas 1995-2024 (cuadrante Fig. 9 OCDE)...\n")

df_ini <- df_rubin %>%
  filter(year == anio_min) %>%
  select(iso3c, impe_1995 = impe_geom_mean, rango_1995 = rango_impe_geom,
         prod_1995 = sub_prod_mean, fin_1995 = sub_fin_mean, tech_1995 = sub_tech_mean)

df_fin <- df_rubin %>%
  filter(year == anio_max) %>%
  select(iso3c, country, impe_2024 = impe_geom_mean, rango_2024 = rango_impe_geom,
         prod_2024 = sub_prod_mean, fin_2024 = sub_fin_mean, tech_2024 = sub_tech_mean)

df_tray <- df_fin %>%
  left_join(df_ini, by = "iso3c") %>%
  mutate(
    cambio_impe_95_24  = round(impe_2024 - impe_1995, 2),
    cambio_rango_95_24 = round(rango_1995 - rango_2024, 1),   # positivo = subió puestos
    cambio_prod_95_24  = round(prod_2024 - prod_1995, 2),
    cambio_fin_95_24   = round(fin_2024  - fin_1995,  2),
    cambio_tech_95_24  = round(tech_2024 - tech_1995, 2),
    cagr_impe_pct      = round(((impe_2024 / impe_1995)^(1 / (anio_max - anio_min)) - 1) * 100, 3),
    es_latam           = iso3c %in% latam_iso
  )

med_nivel  <- median(df_tray$impe_2024, na.rm = TRUE)
med_cambio <- median(df_tray$cambio_impe_95_24, na.rm = TRUE)

df_tray <- df_tray %>%
  mutate(
    cuadrante_ocde = case_when(
      impe_2024 >= med_nivel & cambio_impe_95_24 >= med_cambio ~ "I. Líderes en ascenso",
      impe_2024 >= med_nivel & cambio_impe_95_24 <  med_cambio ~ "II. Líderes maduros",
      impe_2024 <  med_nivel & cambio_impe_95_24 >= med_cambio ~ "III. Emergentes acelerados",
      TRUE                                                     ~ "IV. Rezagados estructurales"
    )
  ) %>%
  arrange(rango_2024)

arrow::write_parquet(df_tray, file.path(dir_pq_out,  "09_trayectorias_1995_2024_cuadrante.parquet"))
saveRDS(df_tray,              file.path(dir_rds_out, "09_trayectorias_1995_2024_cuadrante.rds"))
write.csv(df_tray,            file.path(dir_tablas,  "09_trayectorias_1995_2024_cuadrante.csv"), row.names = FALSE)

# ==============================================================================
# 5. GRÁFICOS FINALES DE TESIS (PASOS 8, 9 Y 10 OCDE — 300 DPI)
# ==============================================================================
cat("-> [07] Generando gráficos finales de tesis...\n")

# Gráfico 1A: Descomposición por pilares — Top 15 (2024)
df_top15_largo <- df_desc_2024 %>%
  slice_head(n = 15) %>%
  mutate(etiqueta = paste0("#", round(rango_impe_geom), " ", iso3c)) %>%
  select(etiqueta, rango_impe_geom, Productiva = sub_prod_mean,
         Financiera = sub_fin_mean, Tecnologica = sub_tech_mean) %>%
  pivot_longer(cols = c(Productiva, Financiera, Tecnologica),
               names_to = "pilar", values_to = "puntaje")

p_top15 <- ggplot(df_top15_largo, aes(x = reorder(etiqueta, -rango_impe_geom), y = puntaje, fill = pilar)) +
  geom_col(position = position_dodge(width = 0.78), width = 0.72, alpha = 0.92) +
  coord_flip() +
  scale_fill_manual(values = colores_dim, name = "Dimensión") +
  labs(
    title = paste0("Descomposición por pilares del IMPE ", anio_max, " — Top 15 Mundial"),
    subtitle = "Subíndices normalizados [1, 100] ponderados por PCA-Varimax (dep25_2l_pmm)",
    x = NULL, y = "Puntaje del subíndice (1 - 100)"
  ) +
  theme_minimal(base_size = 10.5) +
  theme(legend.position = "top")

ggsave(file.path(dir_plots, "01a_descomposicion_pilares_top15_2024.png"),
       plot = p_top15, width = 9.5, height = 7.5, dpi = 300, bg = "white")

# Gráfico 1B: Descomposición por pilares — América Latina (2024)
df_latam_largo <- df_desc_2024 %>%
  filter(es_latam) %>%
  mutate(etiqueta = paste0("#", round(rango_impe_geom), " ", iso3c)) %>%
  select(etiqueta, rango_impe_geom, Productiva = sub_prod_mean,
         Financiera = sub_fin_mean, Tecnologica = sub_tech_mean) %>%
  pivot_longer(cols = c(Productiva, Financiera, Tecnologica),
               names_to = "pilar", values_to = "puntaje")

if (nrow(df_latam_largo) > 0) {
  p_latam <- ggplot(df_latam_largo, aes(x = reorder(etiqueta, -rango_impe_geom), y = puntaje, fill = pilar)) +
    geom_col(position = position_dodge(width = 0.78), width = 0.72, alpha = 0.92) +
    coord_flip() +
    scale_fill_manual(values = colores_dim, name = "Dimensión") +
    labs(
      title = paste0("Descomposición por pilares del IMPE ", anio_max, " — América Latina"),
      subtitle = "Comparativa de fortalezas y brechas entre pilares (dep25_2l_pmm)",
      x = NULL, y = "Puntaje del subíndice (1 - 100)"
    ) +
    theme_minimal(base_size = 10.5) +
    theme(legend.position = "top")

  ggsave(file.path(dir_plots, "01b_descomposicion_pilares_latam_2024.png"),
         plot = p_latam, width = 9.5, height = 6.5, dpi = 300, bg = "white")
}

# Gráfico 2A: Dendrograma Ward (2024)
png(file.path(dir_plots, "02a_dendrograma_ward_2024.png"), width = 3200, height = 1800, res = 300)
plot(hc_ward, main = paste0("Clustering Jerárquico de Ward sobre los 3 Pilares del IMPE (", anio_max, ")"),
     xlab = "Países (ISO3)", ylab = "Distancia de Ward", sub = "", cex = 0.65)
rect.hclust(hc_ward, k = k_clusters, border = c("#0F6E6E", "#2B59C3", "#D97706", "#B84A27"))
dev.off()

# Gráfico 2B: Mapa de tipologías (Productiva vs. Tecnológica, tamaño = Financiera)
p_cl <- ggplot(df_clusters_2024, aes(x = sub_prod_mean, y = sub_tech_mean,
                                     color = tipologia, size = sub_fin_mean)) +
  geom_point(alpha = 0.85) +
  geom_text(aes(label = iso3c), size = 2.6, vjust = -0.8, show.legend = FALSE) +
  scale_color_manual(values = c("#0F6E6E", "#2B59C3", "#D97706", "#B84A27"), name = "Tipología Ward") +
  scale_size_continuous(range = c(2, 7), name = "Pilar Financiero") +
  labs(
    title = paste0("Tipologías de Poder Económico (Clustering Ward, ", anio_max, ")"),
    subtitle = "Eje X: Pilar Productivo | Eje Y: Pilar Tecnológico | Tamaño: Pilar Financiero",
    x = "Subíndice Productivo [1, 100]",
    y = "Subíndice Tecnológico [1, 100]"
  ) +
  theme_minimal(base_size = 10.5)

ggsave(file.path(dir_plots, "02b_mapa_clusters_tipologias_2024.png"),
       plot = p_cl, width = 10.5, height = 7, dpi = 300, bg = "white")

# Gráfico 3: Validación externa — IMPE vs. log(PIB nominal) (2023)
if (tiene_pib) {
  dv_p3 <- df_val_panel %>%
    filter(year == anio_obs) %>%
    drop_na(impe_geom_mean, log_ctrl_pib_nominal)

  if (nrow(dv_p3) >= 10) {
    r2_p3  <- summary(lm(impe_geom_mean ~ log_ctrl_pib_nominal, data = dv_p3))$r.squared
    rho_p3 <- cor(dv_p3$impe_geom_mean, dv_p3$log_ctrl_pib_nominal, method = "spearman")

    p_val_pib <- ggplot(dv_p3, aes(x = log_ctrl_pib_nominal, y = impe_geom_mean)) +
      geom_smooth(method = "lm", color = "#B84A27", fill = "#FDE8E2", linewidth = 0.9) +
      geom_point(color = "#0F6E6E", size = 2.5, alpha = 0.85) +
      geom_text(aes(label = iso3c), size = 2.6, vjust = -0.7, color = "#222222") +
      labs(
        title = paste0("Validación Externa (Paso 9 OCDE): IMPE vs. log(PIB Nominal) — ", anio_obs),
        subtitle = paste0("R2 = ", round(r2_p3, 3), " | Spearman rho = ", round(rho_p3, 3),
                          " | Economías sobre la recta superan su tamaño económico bruto"),
        x = "log(PIB Nominal en USD corrientes)",
        y = "Puntaje IMPE [1, 100]"
      ) +
      theme_minimal(base_size = 10.5)

    ggsave(file.path(dir_plots, "03_validacion_externa_impe_vs_pib_nominal.png"),
           plot = p_val_pib, width = 10, height = 6.8, dpi = 300, bg = "white")
  }
}

# Gráfico 4: Validación externa sin doble conteo — IMPE_sin_ECI vs. crtl_eci_rank (2023)
if (tiene_eci) {
  dv_p4 <- df_val_panel %>%
    filter(year == anio_obs) %>%
    drop_na(impe_sin_eci_mean, crtl_eci_rank)

  if (nrow(dv_p4) >= 10) {
    r2_p4  <- summary(lm(impe_sin_eci_mean ~ crtl_eci_rank, data = dv_p4))$r.squared
    rho_p4 <- cor(dv_p4$impe_sin_eci_mean, dv_p4$crtl_eci_rank, method = "spearman")

    p_val_eci <- ggplot(dv_p4, aes(x = crtl_eci_rank, y = impe_sin_eci_mean)) +
      geom_smooth(method = "lm", color = "#2B59C3", fill = "#E0E7FF", linewidth = 0.9) +
      geom_point(color = "#0F6E6E", size = 2.5, alpha = 0.85) +
      geom_text(aes(label = iso3c), size = 2.6, vjust = -0.7, color = "#222222") +
      scale_x_reverse() +
      labs(
        title = paste0("Validación Externa sin Doble Conteo (OCDE p. 40): IMPE sin ECI vs. ECI Rank — ", anio_obs),
        subtitle = paste0("R2 = ", round(r2_p4, 3), " | Spearman rho = ", round(rho_p4, 3),
                          " | Eje X invertido: menor rango = mayor complejidad económica"),
        x = "Ranking de Complejidad Económica (crtl_eci_rank, invertido)",
        y = "Puntaje IMPE excluyendo prod_eci [1, 100]"
      ) +
      theme_minimal(base_size = 10.5)

    ggsave(file.path(dir_plots, "04_validacion_externa_impe_sin_eci_vs_eci_rank.png"),
           plot = p_val_eci, width = 10, height = 6.8, dpi = 300, bg = "white")
  }
}

# Gráfico 5: Series temporales 1995-2024 (Potencias y América Latina — OCDE Fig. 8)
df_ts_pot <- df_rubin %>%
  filter(iso3c %in% potencias_iso) %>%
  mutate(panel_grupo = "Grandes Potencias y Líderes")

df_ts_lat <- df_rubin %>%
  filter(iso3c %in% c("BRA", "MEX", "CHL", "ARG", "COL", "URY")) %>%
  mutate(panel_grupo = "América Latina (Principales)")

df_ts_all <- bind_rows(df_ts_pot, df_ts_lat)

p_ts <- ggplot(df_ts_all, aes(x = year, y = impe_geom_mean, color = iso3c)) +
  geom_line(linewidth = 1.05, alpha = 0.9) +
  geom_text(
    data = df_ts_all %>% filter(year == anio_max),
    aes(label = iso3c), hjust = -0.15, size = 3, show.legend = FALSE
  ) +
  facet_wrap(~ panel_grupo, scales = "free_y", ncol = 1) +
  scale_x_continuous(breaks = seq(1995, 2025, by = 5), expand = expansion(mult = c(0.02, 0.08))) +
  labs(
    title = "Evolución Histórica del IMPE (1995-2024) — Estilo OCDE Fig. 8",
    subtitle = "Trayectoria de poder económico multidimensional combinado vía Reglas de Rubin",
    x = "Año", y = "Puntaje IMPE [1, 100]", color = "País"
  ) +
  theme_minimal(base_size = 10.5) +
  theme(strip.text = element_text(face = "bold"))

ggsave(file.path(dir_plots, "05_series_temporales_potencias_y_latam_1995_2024.png"),
       plot = p_ts, width = 10.5, height = 8.5, dpi = 300, bg = "white")

# Gráfico 6: Cuadrante Nivel 2024 vs. Cambio 1995-2024 (OCDE Fig. 9)
p_cuad <- ggplot(df_tray, aes(x = impe_2024, y = cambio_impe_95_24, color = cuadrante_ocde)) +
  geom_vline(xintercept = med_nivel,  linetype = "dashed", color = "#555555") +
  geom_hline(yintercept = med_cambio, linetype = "dashed", color = "#555555") +
  geom_point(size = 2.6, alpha = 0.85) +
  geom_text(aes(label = iso3c), size = 2.5, vjust = -0.7, show.legend = FALSE) +
  scale_color_manual(
    values = c(
      "I. Líderes en ascenso"       = "#0F6E6E",
      "II. Líderes maduros"         = "#2B59C3",
      "III. Emergentes acelerados"  = "#D97706",
      "IV. Rezagados estructurales" = "#B84A27"
    ),
    name = "Cuadrante OCDE (medianas)"
  ) +
  labs(
    title = paste0("Cuadrante de Poder Económico: Nivel (", anio_max, ") vs. Dinámica (", anio_min, "-", anio_max, ") — OCDE Fig. 9"),
    subtitle = paste0("Líneas punteadas = medianas de la muestra (Nivel = ", round(med_nivel, 1),
                      " | Cambio = +", round(med_cambio, 1), " pts)"),
    x = paste0("Nivel IMPE en ", anio_max, " [1, 100]"),
    y = paste0("Cambio absoluto en el IMPE (", anio_min, " -> ", anio_max, ")")
  ) +
  theme_minimal(base_size = 10.5) +
  theme(legend.position = "top")

ggsave(file.path(dir_plots, "06_cuadrante_nivel_vs_tendencia_1995_2024_fig9.png"),
       plot = p_cuad, width = 10.5, height = 7.2, dpi = 300, bg = "white")

# ==============================================================================
# 6. RESUMEN EN CONSOLA
# ==============================================================================
cat("\n====================================================================\n")
cat("BLOQUE C FINALIZADO CON TRAZABILIDAD COMPLETA (PARQUET + RDS + CSV)\n")
cat("Parquets   :", dir_pq_out, "\n")
cat("RDS        :", dir_rds_out, "\n")
cat("Tablas CSV :", dir_tablas, "\n")
cat("Gráficos   :", dir_plots, "\n")
cat("====================================================================\n")
cat("\n=== CONTRIBUCIÓN DE PILARES AL IMPE (REGRESIÓN ESTANDARIZADA) ===\n")
print(df_reg_pilares)
cat("\n=== PERFILES DE CLUSTERS WARD (2024) ===\n")
print(df_perfiles_cl)
if (nrow(df_val_ext) > 0) {
  cat("\n=== VALIDACIÓN EXTERNA (PASO 9 OCDE) ===\n")
  print(df_val_ext)
}
