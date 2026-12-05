library(tidyverse)

# 1. Listar todos los archivos de scores
score_files <- list.files("OUTPUT1.2", pattern = "^score_.*\\.csv$", full.names = TRUE)
modelos     <- gsub("^score_|\\.csv$", "", basename(score_files))

# Países de referencia por código ISO3 (evita problemas de nombres distintos)
paises_ref <- c("CHN", "USA", "HKG", "CHE", "SGP", "DEU")

# 2. Leer, promediar imputaciones (.imp) y alinear signo de PC1 usando USA > 0
leer_scores <- function(f, m) {
  df <- read.csv(f, check.names = FALSE) %>%
    group_by(iso3c, year) %>%
    summarise(PC1 = mean(PC1, na.rm = TRUE), .groups = "drop")
  
  # Alinear signo: si el promedio de USA es negativo, invertir PC1
  media_usa <- mean(df$PC1[df$iso3c == "USA"], na.rm = TRUE)
  if (!is.na(media_usa) && media_usa < 0) df$PC1 <- -df$PC1
  
  df %>% mutate(modelo = m)
}

scores_all <- map2_dfr(score_files, modelos, leer_scores)

# ==========================================================
# A. VALORES DE PC1 POR PAÍS DE REFERENCIA EN CADA MODELO
# (Promedio histórico 1995-2024; cambia a filter(year == 2024) si quieres solo el último año)
# ==========================================================
pc1_ref_modelos <- scores_all %>%
  filter(iso3c %in% paises_ref) %>%
  group_by(modelo, iso3c) %>%
  summarise(PC1_medio = round(mean(PC1, na.rm = TRUE), 3), .groups = "drop") %>%
  pivot_wider(names_from = iso3c, values_from = PC1_medio)

print(pc1_ref_modelos, n = Inf)
write.csv2(pc1_ref_modelos, "OUTPUT1.2/comparacion_pc1_paises_ref.csv", row.names = FALSE)

# ==========================================================
# B. RANKING DE LOS 6 PAÍSES EN CADA MODELO (1 = mayor PC1)
# ==========================================================
ranking_ref <- scores_all %>%
  filter(iso3c %in% paises_ref) %>%
  group_by(modelo, iso3c) %>%
  summarise(PC1_medio = mean(PC1, na.rm = TRUE), .groups = "drop") %>%
  group_by(modelo) %>%
  mutate(rank_6 = rank(-PC1_medio, ties.method = "average")) %>%
  ungroup()

# Tabla ancha de rankings por modelo
ranking_tabla <- ranking_ref %>%
  select(modelo, iso3c, rank_6) %>%
  pivot_wider(names_from = iso3c, values_from = rank_6)

print(ranking_tabla, n = Inf)
write.csv2(ranking_tabla, "OUTPUT1.2/ranking_paises_ref_por_modelo.csv", row.names = FALSE)

# ==========================================================
# C. CORRELACIÓN DE SPEARMAN POR ÍNDICE (entre modelos)
# ==========================================================
# C.1 Usando los 6 países de referencia
mat_indices_6 <- pc1_ref_modelos %>%
  column_to_rownames("modelo") %>%
  t()

spearman_por_indice_6 <- cor(mat_indices_6, method = "spearman", use = "pairwise.complete.obs")
cat("Spearman promedio entre índices (6 países ref):",
    round(mean(spearman_por_indice_6[upper.tri(spearman_por_indice_6)], na.rm = TRUE), 4), "\n")

write.csv2(round(spearman_por_indice_6, 4), "OUTPUT1.2/spearman_entre_indices_6paises.csv")

# C.2 Usando TODOS los países del panel (panel completo)
mat_indices_all <- scores_all %>%
  pivot_wider(names_from = modelo, values_from = PC1) %>%
  select(-iso3c, -year)

spearman_por_indice_all <- cor(mat_indices_all, method = "spearman", use = "pairwise.complete.obs")
cat("Spearman promedio entre índices (panel completo):",
    round(mean(spearman_por_indice_all[upper.tri(spearman_por_indice_all)], na.rm = TRUE), 4), "\n")

write.csv2(round(spearman_por_indice_all, 4), "OUTPUT1.2/spearman_entre_indices_global.csv")

# ==========================================================
# D. CORRELACIÓN DE SPEARMAN POR PAÍS (consistencia temporal 1995-2024 entre modelos)
# ==========================================================
spearman_por_pais <- map_dfr(paises_ref, function(p) {
  mat_p <- scores_all %>%
    filter(iso3c == p) %>%
    pivot_wider(names_from = modelo, values_from = PC1) %>%
    select(-iso3c, -year)
  
  cor_p <- cor(mat_p, method = "spearman", use = "pairwise.complete.obs")
  vals  <- cor_p[upper.tri(cor_p)]
  
  tibble(
    iso3c            = p,
    spearman_media   = round(mean(vals, na.rm = TRUE), 4),
    spearman_min     = round(min(vals, na.rm = TRUE), 4),
    spearman_sd      = round(sd(vals, na.rm = TRUE), 4)
  )
})

print(spearman_por_pais)
write.csv2(spearman_por_pais, "OUTPUT1.2/spearman_por_pais_ref.csv", row.names = FALSE)