library(arrow)
library(tidyverse)
library(psych)

file_list <- list.files("DATA/PARQUETS 1.1/", recursive = TRUE, pattern = ".parquet", full.names = TRUE)
pca_results <- list()

# Crear la carpeta si no existe
dir.create("OUTPUT1.2", showWarnings = FALSE)

# Vector con todas las columnas a separar/excluir (existan o no en el parquet)
cols_excluir <- c("country", "iso2c", "iso3c", "year", "ctrl_pib_nominal", "crtl_eci_rank", ".imp", ".id")

## clean 

for (file in file_list) {
  
  dta <- arrow::read_parquet(file)    
  
  file_name <- tools::file_path_sans_ext(basename(file))
  dta_no_na <- dta[rowSums(is.na(dta))==0,]
  psych::describe(dta_no_na)
  
  id_cols <- dta_no_na %>% 
    select(any_of(cols_excluir))
  
  dta_no_na <- dta_no_na %>% 
    select(-any_of(cols_excluir))
  
  dta_no_na <- as.data.frame(scale(dta_no_na, 
                                   center = TRUE, scale = TRUE))
  
  ## ACP
  
  PCA_1 <- prcomp(dta_no_na)
  pca_results[[file_name]] <- PCA_1
  
  # Unir scores con id
  
  scores_df <- bind_cols(id_cols, as.data.frame(PCA_1$x))
  
  summary(PCA_1)
  
  write.csv(
    scores_df,
    paste0("OUTPUT1.2/score_", file_name, ".csv"),
    row.names = FALSE
  )
  
  write.csv(
    PCA_1$rotation,
    paste0("OUTPUT1.2/rotation_", file_name, ".csv"),
    row.names = TRUE
  )
  
  write.csv(
    summary(PCA_1)$importance,
    paste0("OUTPUT1.2/summary_", file_name, ".csv"),
    row.names = TRUE
  )
}

library(tidyverse)
library(ggrepel)
library(patchwork)

# 0. Verificar archivos en OUTPUT1.2
rot_files <- list.files("OUTPUT1.2", pattern = "^rotation_.*\\.csv$", full.names = TRUE)
cat("Archivos encontrados:", length(rot_files), "\n")
if (length(rot_files) == 0) stop("No se encontraron archivos rotation_*.csv en OUTPUT1.2. Revisa getwd().")

modelos <- gsub("^rotation_|\\.csv$", "", basename(rot_files))

# ==========================================================
# 1. COHERENCIA ENTRE MODELOS (Tucker en PC1, alineando variables)
# ==========================================================
lista_pc1 <- map2(rot_files, modelos, function(f, m) {
  df <- read.csv(f, row.names = 1, check.names = FALSE)
  v  <- as.numeric(df$PC1)
  if (sum(v, na.rm = TRUE) < 0) v <- -v
  tibble(variable = rownames(df), !!m := v)
})

# Unir por nombre de variable (evita errores si algún archivo tiene filas distintas)
mat_pc1 <- reduce(lista_pc1, inner_join, by = "variable") %>%
  column_to_rownames("variable") %>%
  as.matrix()

# Congruencia de Tucker directa (sin el bug de listas de psych)
congruencia <- crossprod(mat_pc1) / sqrt(outer(colSums(mat_pc1^2), colSums(mat_pc1^2)))

cat("Congruencia promedio PC1:", round(mean(congruencia[upper.tri(congruencia)]), 4), "\n")
cat("Congruencia mínima PC1:  ", round(min(congruencia[upper.tri(congruencia)]), 4), "\n")

# ==========================================================
# 2. AGRUPAR MODELOS POR UMBRAL DE CP (3, 4, 5 o 6 CPs)
# ==========================================================
tabla_grupos <- map_dfr(modelos, function(m) {
  s <- read.csv(paste0("OUTPUT1.2/summary_", m, ".csv"), row.names = 1, check.names = FALSE)
  sdev <- as.numeric(s["Standard deviation", ])
  k    <- sum(sdev >= 1)
  
  tibble(
    modelo          = m,
    n_cp            = k,
    var_pc1         = round(as.numeric(s["Proportion of Variance", 1]) * 100, 2),
    var_acum_kaiser = round(as.numeric(s["Cumulative Proportion", k]) * 100, 2)
  )
}) %>%
  arrange(n_cp, desc(var_pc1))

print(tabla_grupos, n = Inf)

grupos_por_cp <- split(tabla_grupos$modelo, paste0(tabla_grupos$n_cp, "_CPs"))
print(grupos_por_cp)

write.csv(tabla_grupos, "OUTPUT1.2/resumen_grupos_cp.csv", row.names = FALSE)

# ==========================================================
# 3. UN PLOT CON FLECHAS POR MODELO (PC1 vs PC2 y PC1 vs PC3)
# ==========================================================
dir.create("OUTPUT1.2/PLOTS_PCA", showWarnings = FALSE)

hacer_biplot_flechas <- function(df, eje_x, eje_y, var_x, var_y) {
  ggplot(df, aes(x = .data[[eje_x]], y = .data[[eje_y]])) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey70") +
    geom_vline(xintercept = 0, linetype = "dashed", color = "grey70") +
    geom_segment(
      aes(x = 0, y = 0, xend = .data[[eje_x]], yend = .data[[eje_y]]),
      arrow = arrow(length = unit(0.2, "cm")),
      color = "#1f5a73", linewidth = 0.7
    ) +
    geom_text_repel(aes(label = variable), size = 3, max.overlaps = 30) +
    labs(
      x = paste0(eje_x, " (", round(var_x * 100, 1), "%)"),
      y = paste0(eje_y, " (", round(var_y * 100, 1), "%)")
    ) +
    theme_minimal(base_size = 11)
}

for (m in modelos) {
  rot <- read.csv(paste0("OUTPUT1.2/rotation_", m, ".csv"), row.names = 1, check.names = FALSE) %>%
    rownames_to_column("variable")
  
  s    <- read.csv(paste0("OUTPUT1.2/summary_", m, ".csv"), row.names = 1, check.names = FALSE)
  vars <- as.numeric(s["Proportion of Variance", 1:3])
  k    <- sum(as.numeric(s["Standard deviation", ]) >= 1)
  
  if (sum(rot$PC1) < 0) rot$PC1 <- -rot$PC1
  
  p12 <- hacer_biplot_flechas(rot, "PC1", "PC2", vars[1], vars[2])
  p13 <- hacer_biplot_flechas(rot, "PC1", "PC3", vars[1], vars[3])
  
  plot_final <- (p12 + p13) +
    plot_annotation(
      title    = paste("Cargas PCA:", m),
      subtitle = paste0("Umbral Kaiser: ", k, " CPs | Varianza PC1–PC3: ", round(sum(vars) * 100, 1), "%")
    )
  
  ggsave(
    filename = paste0("OUTPUT1.2/PLOTS_PCA/flechas_", m, ".png"),
    plot     = plot_final,
    width = 12, height = 5.5, dpi = 300, bg = "white"
  )
}




library(tidyverse)

# 1. Listar modelos a partir de los archivos de rotación
rot_files <- list.files("OUTPUT1.2", pattern = "^rotation_.*\\.csv$", full.names = TRUE)
modelos   <- gsub("^rotation_|\\.csv$", "", basename(rot_files))

# Función auxiliar para extraer variables con carga > |0.3| en cada CP
vars_gt_03 <- function(rot, cp) {
  v <- rot[[cp]]
  paste(rownames(rot)[abs(v) > 0.3], collapse = ", ")
}

# 2. Construir la tabla resumen
tabla_pca <- map_dfr(modelos, function(m) {
  
  rot <- read.csv(paste0("OUTPUT1.2/rotation_", m, ".csv"), row.names = 1, check.names = FALSE)
  sum <- read.csv(paste0("OUTPUT1.2/summary_",  m, ".csv"), row.names = 1, check.names = FALSE)
  
  sdev <- as.numeric(sum["Standard deviation", ])
  prop <- as.numeric(sum["Proportion of Variance", ]) * 100
  acum <- as.numeric(sum["Cumulative Proportion", ]) * 100
  
  k <- sum(sdev >= 1) # Número de CPs por criterio de Kaiser
  
  tibble(
    `Nombre del modelo`                = m,
    `Numero de Componentes Principales` = k,
    `Varianza Acumulada Explicada`     = round(acum[k], 2),
    `Varianza Explicada CP1`           = round(prop[1], 2),
    `Varianza Explicada CP2`           = round(prop[2], 2),
    `Varianza Explicada CP3`           = round(prop[3], 2),
    `Varianza Explicada CP4`           = round(prop[4], 2),
    `Varianza Explicada CP5`           = round(prop[5], 2),
    `Varianza Explicada CP6`           = round(prop[6], 2),
    `Variables CP1 >+/- 0,3`           = vars_gt_03(rot, "PC1"),
    `Variables CP2 >+/- 0,3`           = vars_gt_03(rot, "PC2"),
    `Variables CP3 >+/- 0,3`           = vars_gt_03(rot, "PC3"),
    `Variables CP4 >+/- 0,3`           = vars_gt_03(rot, "PC4"),
    `Variables CP5 >+/- 0,3`           = vars_gt_03(rot, "PC5"),
    `Variables CP6 >+/- 0,3`           = vars_gt_03(rot, "PC6")
  )
})

# 3. Ver y exportar (write.csv2 usa ";" y coma decimal para Excel)
View(tabla_pca)
write.csv2(tabla_pca, "OUTPUT1.2/tabla_resumen_pca.csv", row.names = FALSE)