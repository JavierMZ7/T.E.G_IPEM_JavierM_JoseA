# ==============================================================================
# IMPE 1995-2024: TABLAS DE CORRELACIONES (PARQUET) Y PCA (prcomp + eigen)
# ==============================================================================
# Qué hace este script sobre todos los modelos imputados disponibles en
# DATA/PARQUETS/ (tanto panel 'completo' como 'dep25', y cada método MICE):
#   1. Calcula tablas de correlaciones por tipo de variable (global, productiva,
#      financiera y tecnológica) combinando las m imputaciones vía z de Fisher
#      (Reglas de Rubin) y las guarda en formato .parquet (individual y maestro).
#   2. Ejecuta PCA por DOS vías para cada modelo y tipo de variable:
#        - Vía A: prcomp(center = TRUE, scale. = TRUE) en cada imputación .imp
#                 (con alineación de signos y promedio entre imputaciones).
#        - Vía B: eigen(R_rubin) sobre la matriz de correlaciones combinada.
#      Incluye KMO, test de esfericidad de Bartlett y criterio de Kaiser.
#   3. Genera plots comparativos de Componentes Principales entre imputaciones
#      y tratamientos de datos (completo vs dep25): scree plots, varianza
#      acumulada y estabilidad de cargas de PC1 y PC2.
#   4. Genera plots de vectores de carga en 2D (PC1-PC2, PC1-PC3, PC2-PC3) y
#      en 3D (PC1-PC2-PC3: PNG estático en proyección 3D + HTML interactivo si
#      plotly está instalado) para ver la dirección y fuerza de cada variable.
# ==============================================================================

library(tidyverse)
library(arrow)
library(mice)

# Paquetes opcionales para etiquetas más limpias y gráficos 3D interactivos
tiene_ggrepel <- requireNamespace("ggrepel", quietly = TRUE)
tiene_plotly  <- requireNamespace("plotly", quietly = TRUE) &&
  requireNamespace("htmlwidgets", quietly = TRUE)

if (tiene_ggrepel) library(ggrepel)
if (tiene_plotly)  library(plotly)

# ==============================================================================
# 0. DIRECTORIOS Y CATÁLOGO DE MODELOS DISPONIBLES
# ==============================================================================
dir_parquets <- "DATA/PARQUETS"
dir_out      <- "DATA/ANALISIS_PCA_CORR"
dir_corr_pq  <- file.path(dir_out, "CORRELACIONES_PARQUET")
dir_tablas   <- file.path(dir_out, "TABLAS_PCA")
dir_pl_corr  <- file.path(dir_out, "PLOTS_CORRELACION")
dir_pl_comp  <- file.path(dir_out, "PLOTS_COMPARATIVOS_PCA")
dir_pl_2d    <- file.path(dir_out, "PLOTS_VECTORES_2D")
dir_pl_3d    <- file.path(dir_out, "PLOTS_VECTORES_3D")

for (d in c(dir_out, dir_corr_pq, dir_tablas, dir_pl_corr,
            dir_pl_comp, dir_pl_2d, dir_pl_3d)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

# Catálogo de modelos (detecta automáticamente los que ya existan en disco).
# Prioriza el parquet largo en escala log; si no existe, lee el objeto mids (.rds)
# que ya está en escala log (ideal para no distorsionar correlaciones/PCA con colas USD).
catalogo <- list(
  list(etiqueta = "completo_pmm",    tratamiento = "completo", metodo = "pmm",
       pq_log = "panel_interp3_pmm_m25_long_log.parquet",
       rds    = "panel_interp3_pmm_mids.rds"),
  list(etiqueta = "completo_bayes",  tratamiento = "completo", metodo = "bayes",
       pq_log = "panel_interp3_bayes_m25_long_log.parquet",
       rds    = "panel_interp3_bayes_mids.rds"),
  list(etiqueta = "completo_rf",     tratamiento = "completo", metodo = "rf",
       pq_log = "panel_interp3_rf_m25_long_log.parquet",
       rds    = "panel_interp3_rf_mids.rds"),
  list(etiqueta = "dep25_pmm",       tratamiento = "dep25",    metodo = "pmm",
       pq_log = "panel_dep25_interp3_pmm_m25_long_log.parquet",
       rds    = "panel_dep25_interp3_pmm_mids.rds"),
  list(etiqueta = "dep25_bayes",     tratamiento = "dep25",    metodo = "bayes",
       pq_log = "panel_dep25_interp3_bayes_m25_long_log.parquet",
       rds    = "panel_dep25_interp3_bayes_mids.rds"),
  list(etiqueta = "dep25_rf",        tratamiento = "dep25",    metodo = "rf",
       pq_log = "panel_dep25_interp3_rf_m25_long_log.parquet",
       rds    = "panel_dep25_interp3_rf_mids.rds"),
  list(etiqueta = "dep25_rf_puro",   tratamiento = "dep25",    metodo = "rf_puro",
       pq_log = "panel_dep25_interp3_rf_puro_m25_it20_long_log.parquet",
       rds    = "panel_dep25_interp3_rf_puro_m25_it20_mids.rds"),
  list(etiqueta = "dep25_2l_pmm",    tratamiento = "dep25",    metodo = "2l_pmm",
       pq_log = "panel_dep25_interp3_2l_pmm_m25_it20_long_log.parquet",
       rds    = "panel_dep25_interp3_2l_pmm_m25_it20_mids.rds")
)

# Paleta de colores por dimensión del IMPE
colores_dim <- c(
  "Productiva"  = "#0F6E6E",
  "Financiera"  = "#B84A27",
  "Tecnológica" = "#2B59C3"
)

# Acumuladores globales para comparaciones entre modelos
lista_corr_largo <- list()
lista_autoval    <- list()
lista_cargas     <- list()
lista_kmo        <- list()

# Círculo unitario de referencia para los plots de vectores 2D
ang_circ <- seq(0, 2 * pi, length.out = 200)
df_circ  <- data.frame(x = cos(ang_circ), y = sin(ang_circ))

# ==============================================================================
# 1. BUCLE PRINCIPAL: CORRELACIONES + PCA (prcomp y eigen) + VECTORES 2D Y 3D
# ==============================================================================
for (item in catalogo) {
  
  etiqueta    <- item$etiqueta
  tratamiento <- item$tratamiento
  metodo      <- item$metodo
  
  ruta_pq  <- file.path(dir_parquets, item$pq_log)
  ruta_rds <- file.path(dir_parquets, item$rds)
  
  if (file.exists(ruta_pq)) {
    cat("\n====================================================================\n")
    cat("CARGANDO PARQUET LOG:", etiqueta, "->", basename(ruta_pq), "\n")
    df_long <- arrow::read_parquet(ruta_pq)
  } else if (file.exists(ruta_rds)) {
    cat("\n====================================================================\n")
    cat("CARGANDO MIDS RDS:", etiqueta, "->", basename(ruta_rds), "\n")
    fit_tmp <- readRDS(ruta_rds)
    df_long <- complete(fit_tmp, action = "long", include = FALSE)
    rm(fit_tmp)
  } else {
    cat("\n[OMITIDO]", etiqueta, "no existe todavía en", dir_parquets, "\n")
    next
  }
  
  # Excluir IDs, auxiliares de panel y controles (ctrl_ / crtl_)
  vars_id   <- c(".imp", ".id", "iso3c", "country", "iso2c", "year", "id_pais", "year_c")
  vars_ctrl <- grep("^(ctrl_|crtl_)", colnames(df_long), value = TRUE)
  vars_excl <- unique(c(vars_id, vars_ctrl))
  vars_impe <- setdiff(colnames(df_long), vars_excl)
  
  # Clasificación por tipo de variable (dimensiones del IMPE)
  vars_prod <- grep("^(prod_|pord_)", vars_impe, value = TRUE)
  vars_fin  <- grep("^fin_",          vars_impe, value = TRUE)
  vars_tech <- grep("^tech_",         vars_impe, value = TRUE)
  
  grupos_vars <- list(
    global      = vars_impe,
    productiva  = vars_prod,
    financiera  = vars_fin,
    tecnologica = vars_tech
  )
  
  # Mapa de dimensión por variable (para colorear vectores)
  dim_por_var <- rep("Otra", length(vars_impe))
  names(dim_por_var) <- vars_impe
  dim_por_var[vars_prod] <- "Productiva"
  dim_por_var[vars_fin]  <- "Financiera"
  dim_por_var[vars_tech] <- "Tecnológica"
  
  imps <- sort(unique(df_long$.imp))
  m_imp <- length(imps)
  n_obs_imp <- sum(df_long$.imp == imps[1])
  cat("Imputaciones (m):", m_imp, "| Filas por imputación:", n_obs_imp,
      "| Variables IMPE:", length(vars_impe), "\n")
  
  for (tipo in names(grupos_vars)) {
    v_grupo <- grupos_vars[[tipo]]
    p_vars  <- length(v_grupo)
    if (p_vars < 2) next
    
    clave <- paste0(etiqueta, "_", tipo)
    cat("  -> Procesando:", clave, "(", p_vars, "variables )...\n")
    
    # --------------------------------------------------------------------------
    # A. TABLA DE CORRELACIONES COMBINADA ENTRE LAS m IMPUTACIONES (z de Fisher)
    # --------------------------------------------------------------------------
    arr_r <- array(NA_real_, dim = c(p_vars, p_vars, m_imp),
                   dimnames = list(v_grupo, v_grupo, as.character(imps)))
    
    for (idx_k in seq_along(imps)) {
      df_k <- df_long[df_long$.imp == imps[idx_k], v_grupo, drop = FALSE]
      mat_k <- as.matrix(df_k)
      storage.mode(mat_k) <- "numeric"
      arr_r[, , idx_k] <- suppressWarnings(cor(mat_k, use = "pairwise.complete.obs"))
    }
    
    # Combinación vía transformación z de Fisher (clip en +-0.999999 para evitar Inf)
    arr_clip <- pmin(pmax(arr_r, -0.999999), 0.999999)
    arr_z    <- atanh(arr_clip)
    mat_z    <- apply(arr_z, c(1, 2), mean, na.rm = TRUE)
    R_rubin  <- tanh(mat_z)
    diag(R_rubin) <- 1
    R_rubin <- (R_rubin + t(R_rubin)) / 2
    
    sd_r_imp <- apply(arr_r, c(1, 2), sd, na.rm = TRUE)
    diag(sd_r_imp) <- 0
    
    # Guardar tabla de correlaciones individual en PARQUET (formato matriz)
    df_corr_mat <- as.data.frame(round(R_rubin, 5))
    df_corr_mat <- cbind(variable = rownames(R_rubin), df_corr_mat)
    rownames(df_corr_mat) <- NULL
    arrow::write_parquet(
      df_corr_mat,
      file.path(dir_corr_pq, paste0("corr_", clave, ".parquet"))
    )
    
    # Acumular formato largo para parquet consolidado
    df_r_long <- expand.grid(var1 = v_grupo, var2 = v_grupo, stringsAsFactors = FALSE)
    df_r_long$r_rubin      <- as.vector(R_rubin)
    df_r_long$sd_entre_imp <- as.vector(sd_r_imp)
    df_r_long$modelo       <- etiqueta
    df_r_long$tratamiento  <- tratamiento
    df_r_long$metodo       <- metodo
    df_r_long$tipo_var     <- tipo
    lista_corr_largo[[clave]] <- df_r_long
    
    # Heatmap de correlaciones (PNG)
    df_hm <- df_r_long %>%
      mutate(
        var1 = factor(var1, levels = v_grupo),
        var2 = factor(var2, levels = rev(v_grupo)),
        etiq = sprintf("%.2f", r_rubin)
      )
    
    p_hm <- ggplot(df_hm, aes(x = var1, y = var2, fill = r_rubin)) +
      geom_tile(color = "white", linewidth = 0.4) +
      geom_text(aes(label = etiq), size = ifelse(p_vars > 10, 2.3, 3.4), color = "#111418") +
      scale_fill_gradient2(
        low = "#B84A27", mid = "#FFFFFF", high = "#0F6E6E",
        midpoint = 0, limits = c(-1, 1), name = "r (Rubin)"
      ) +
      labs(
        title = paste("Matriz de correlaciones —", etiqueta, "|", tipo),
        subtitle = paste("Combinada vía z de Fisher sobre m =", m_imp, "imputaciones"),
        x = NULL, y = NULL
      ) +
      theme_minimal(base_size = 11) +
      theme(
        axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1),
        panel.grid = element_blank(),
        plot.background = element_rect(fill = "white", color = NA)
      )
    
    ancho_hm <- ifelse(p_vars > 10, 11, 7.5)
    alto_hm  <- ifelse(p_vars > 10, 9.5, 6.5)
    ggsave(
      file.path(dir_pl_corr, paste0("heatmap_corr_", clave, ".png")),
      plot = p_hm, width = ancho_hm, height = alto_hm, dpi = 150
    )
    
    # --------------------------------------------------------------------------
    # B. ADECUACIÓN MUESTRAL: KMO Y ESFERICIDAD DE BARTLETT (base R exacto)
    # --------------------------------------------------------------------------
    det_R <- det(R_rubin)
    if (!is.na(det_R) && det_R > 0) {
      chi2_bart <- -(n_obs_imp - 1 - (2 * p_vars + 5) / 6) * log(det_R)
      gl_bart   <- p_vars * (p_vars - 1) / 2
      pval_bart <- pchisq(chi2_bart, df = gl_bart, lower.tail = FALSE)
    } else {
      chi2_bart <- NA_real_
      gl_bart   <- p_vars * (p_vars - 1) / 2
      pval_bart <- NA_real_
    }
    
    # KMO exacto vía matriz de correlaciones parciales (inversa de R_rubin)
    kmo_global <- NA_real_
    inv_R <- tryCatch(solve(R_rubin), error = function(e) NULL)
    if (!is.null(inv_R)) {
      d_inv  <- sqrt(diag(inv_R))
      P_part <- -inv_R / outer(d_inv, d_inv)
      diag(P_part) <- 0
      R_off  <- R_rubin
      diag(R_off) <- 0
      sum_r2 <- sum(R_off^2)
      sum_p2 <- sum(P_part^2)
      kmo_global <- sum_r2 / (sum_r2 + sum_p2)
    }
    
    # --------------------------------------------------------------------------
    # C. PCA VÍA 1: prcomp() EN CADA IMPUTACIÓN (CON ALINEACIÓN DE SIGNOS)
    # --------------------------------------------------------------------------
    mat_eigval_pr <- matrix(NA_real_, nrow = m_imp, ncol = p_vars)
    arr_rot_pr    <- array(NA_real_, dim = c(p_vars, p_vars, m_imp),
                           dimnames = list(v_grupo, paste0("PC", seq_len(p_vars)), as.character(imps)))
    arr_load_pr   <- arr_rot_pr
    rot_ref       <- NULL
    
    for (idx_k in seq_along(imps)) {
      df_k <- df_long[df_long$.imp == imps[idx_k], v_grupo, drop = FALSE]
      mat_k <- as.matrix(df_k)
      storage.mode(mat_k) <- "numeric"
      # Filtrar filas completas si hubiera algún NA residual extremo
      mat_k <- mat_k[complete.cases(mat_k), , drop = FALSE]
      
      pca_k <- prcomp(mat_k, center = TRUE, scale. = TRUE)
      rot_k <- pca_k$rotation
      sdev_k <- pca_k$sdev
      
      if (is.null(rot_ref)) {
        # Orientar PC1 para que su suma de cargas sea positiva (convención legible)
        for (j in seq_len(p_vars)) {
          if (sum(rot_k[, j]) < 0) rot_k[, j] <- -rot_k[, j]
        }
        rot_ref <- rot_k
      } else {
        # Alinear signos de cada PC contra la imputación 1
        for (j in seq_len(p_vars)) {
          if (sum(rot_k[, j] * rot_ref[, j]) < 0) {
            rot_k[, j] <- -rot_k[, j]
          }
        }
      }
      
      mat_eigval_pr[idx_k, ] <- sdev_k^2
      arr_rot_pr[, , idx_k]  <- rot_k
      # Cargas factoriales (correlación variable-PC) = autovector * sqrt(autovalor)
      arr_load_pr[, , idx_k] <- sweep(rot_k, 2, sdev_k, `*`)
    }
    
    eigval_pr_med <- colMeans(mat_eigval_pr, na.rm = TRUE)
    eigval_pr_sd  <- apply(mat_eigval_pr, 2, sd, na.rm = TRUE)
    var_pr_pct    <- 100 * eigval_pr_med / sum(eigval_pr_med)
    var_pr_acum   <- cumsum(var_pr_pct)
    
    rot_pr_med  <- apply(arr_rot_pr,  c(1, 2), mean, na.rm = TRUE)
    load_pr_med <- apply(arr_load_pr, c(1, 2), mean, na.rm = TRUE)
    load_pr_sd  <- apply(arr_load_pr, c(1, 2), sd,   na.rm = TRUE)
    
    # --------------------------------------------------------------------------
    # D. PCA VÍA 2: eigen(R_rubin) SOBRE LA MATRIZ DE CORRELACIONES COMBINADA
    # --------------------------------------------------------------------------
    eig_obj   <- eigen(R_rubin, symmetric = TRUE)
    eigval_eg <- pmax(eig_obj$values, 0)
    eigvec_eg <- eig_obj$vectors
    rownames(eigvec_eg) <- v_grupo
    colnames(eigvec_eg) <- paste0("PC", seq_len(p_vars))
    
    # Alinear signos de eigen() contra prcomp() para comparación directa
    for (j in seq_len(p_vars)) {
      if (sum(eigvec_eg[, j] * rot_pr_med[, j]) < 0) {
        eigvec_eg[, j] <- -eigvec_eg[, j]
      }
    }
    
    var_eg_pct  <- 100 * eigval_eg / sum(eigval_eg)
    var_eg_acum <- cumsum(var_eg_pct)
    load_eg     <- sweep(eigvec_eg, 2, sqrt(eigval_eg), `*`)
    
    # Guardar resumen KMO / Bartlett / Kaiser
    lista_kmo[[clave]] <- data.frame(
      modelo            = etiqueta,
      tratamiento       = tratamiento,
      metodo            = metodo,
      tipo_var          = tipo,
      n_vars            = p_vars,
      n_obs_por_imp     = n_obs_imp,
      kmo               = round(kmo_global, 4),
      bartlett_chi2     = round(chi2_bart, 2),
      bartlett_gl       = gl_bart,
      bartlett_pval     = signif(pval_bart, 4),
      n_kaiser_prcomp   = sum(eigval_pr_med > 1),
      n_kaiser_eigen    = sum(eigval_eg > 1),
      var_pc1_prcomp    = round(var_pr_pct[1], 2),
      var_pc1_eigen     = round(var_eg_pct[1], 2),
      var_pc1_3_prcomp  = round(var_pr_acum[min(3, p_vars)], 2),
      var_pc1_3_eigen   = round(var_eg_acum[min(3, p_vars)], 2),
      dif_max_autovalor = round(max(abs(eigval_pr_med - eigval_eg)), 5),
      stringsAsFactors  = FALSE
    )
    
    # Guardar tabla de autovalores prcomp vs eigen
    lista_autoval[[clave]] <- data.frame(
      modelo           = etiqueta,
      tratamiento      = tratamiento,
      metodo           = metodo,
      tipo_var         = tipo,
      pc_num           = seq_len(p_vars),
      pc               = paste0("PC", seq_len(p_vars)),
      eigval_prcomp    = round(eigval_pr_med, 5),
      eigval_prcomp_sd = round(eigval_pr_sd, 5),
      var_pct_prcomp   = round(var_pr_pct, 3),
      var_acum_prcomp  = round(var_pr_acum, 3),
      eigval_eigen     = round(eigval_eg, 5),
      var_pct_eigen    = round(var_eg_pct, 3),
      var_acum_eigen   = round(var_eg_acum, 3),
      dif_abs_eigval   = round(abs(eigval_pr_med - eigval_eg), 5),
      stringsAsFactors = FALSE
    )
    
    # Guardar tabla de cargas y fuerza de vectores (PC1, PC2, PC3)
    pc1_pr <- load_pr_med[, 1]
    pc2_pr <- if (p_vars >= 2) load_pr_med[, 2] else rep(0, p_vars)
    pc3_pr <- if (p_vars >= 3) load_pr_med[, 3] else rep(0, p_vars)
    
    pc1_eg <- load_eg[, 1]
    pc2_eg <- if (p_vars >= 2) load_eg[, 2] else rep(0, p_vars)
    pc3_eg <- if (p_vars >= 3) load_eg[, 3] else rep(0, p_vars)
    
    sd1_pr <- load_pr_sd[, 1]
    sd2_pr <- if (p_vars >= 2) load_pr_sd[, 2] else rep(0, p_vars)
    sd3_pr <- if (p_vars >= 3) load_pr_sd[, 3] else rep(0, p_vars)
    
    df_vec <- data.frame(
      modelo        = etiqueta,
      tratamiento   = tratamiento,
      metodo        = metodo,
      tipo_var      = tipo,
      variable      = v_grupo,
      dimension     = unname(dim_por_var[v_grupo]),
      pc1_prcomp    = round(pc1_pr, 5),
      pc2_prcomp    = round(pc2_pr, 5),
      pc3_prcomp    = round(pc3_pr, 5),
      pc1_sd_imp    = round(sd1_pr, 5),
      pc2_sd_imp    = round(sd2_pr, 5),
      pc3_sd_imp    = round(sd3_pr, 5),
      pc1_eigen     = round(pc1_eg, 5),
      pc2_eigen     = round(pc2_eg, 5),
      pc3_eigen     = round(pc3_eg, 5),
      rot1_prcomp   = round(rot_pr_med[, 1], 5),
      rot2_prcomp   = round(if (p_vars >= 2) rot_pr_med[, 2] else rep(0, p_vars), 5),
      rot3_prcomp   = round(if (p_vars >= 3) rot_pr_med[, 3] else rep(0, p_vars), 5),
      norma_2d_12   = round(sqrt(pc1_pr^2 + pc2_pr^2), 4),
      norma_2d_13   = round(sqrt(pc1_pr^2 + pc3_pr^2), 4),
      norma_3d_123  = round(sqrt(pc1_pr^2 + pc2_pr^2 + pc3_pr^2), 4),
      stringsAsFactors = FALSE
    )
    lista_cargas[[clave]] <- df_vec
    
    # --------------------------------------------------------------------------
    # E. PLOTS DE VECTORES EN 2D (PC1-PC2, PC1-PC3 y PC2-PC3)
    # --------------------------------------------------------------------------
    pares_ejes <- list(
      list(x = "pc1_prcomp", y = "pc2_prcomp", nx = 1, ny = 2, tag = "PC1_vs_PC2"),
      list(x = "pc1_prcomp", y = "pc3_prcomp", nx = 1, ny = 3, tag = "PC1_vs_PC3"),
      list(x = "pc2_prcomp", y = "pc3_prcomp", nx = 2, ny = 3, tag = "PC2_vs_PC3")
    )
    
    for (pe in pares_ejes) {
      if (pe$ny > p_vars) next
      # Para ahorrar espacio, graficar PC1-PC3 y PC2-PC3 en 'global' (y PC1-PC2 en todos)
      if (tipo != "global" && pe$tag != "PC1_vs_PC2") next
      
      df_p2 <- df_vec
      df_p2$vx    <- df_p2[[pe$x]]
      df_p2$vy    <- df_p2[[pe$y]]
      df_p2$fuerza <- sqrt(df_p2$vx^2 + df_p2$vy^2)
      df_p2$etiq   <- paste0(df_p2$variable, " (", sprintf("%.2f", df_p2$fuerza), ")")
      
      lab_x <- sprintf("PC%d (%.1f%% var.)", pe$nx, var_pr_pct[pe$nx])
      lab_y <- sprintf("PC%d (%.1f%% var.)", pe$ny, var_pr_pct[pe$ny])
      
      p2d <- ggplot(df_p2) +
        geom_path(data = df_circ, aes(x = x, y = y),
                  color = "#CBD5E1", linetype = "dashed", linewidth = 0.6) +
        geom_hline(yintercept = 0, color = "#94A3B8", linewidth = 0.4) +
        geom_vline(xintercept = 0, color = "#94A3B8", linewidth = 0.4) +
        geom_segment(
          aes(x = 0, y = 0, xend = vx, yend = vy,
              color = dimension, linewidth = fuerza),
          arrow = arrow(length = unit(0.22, "cm"), type = "closed"),
          alpha = 0.9
        ) +
        scale_color_manual(values = colores_dim, name = "Dimensión") +
        scale_linewidth_continuous(range = c(0.6, 1.8), name = "Fuerza ||v||") +
        coord_fixed(xlim = c(-1.15, 1.15), ylim = c(-1.15, 1.15)) +
        labs(
          title = paste("Vectores PCA 2D (", pe$tag, ") —", etiqueta, "|", tipo),
          subtitle = "Longitud de flecha = fuerza del vector (carga factorial promedio en m imputaciones)",
          x = lab_x, y = lab_y
        ) +
        theme_minimal(base_size = 11) +
        theme(
          plot.background = element_rect(fill = "white", color = NA),
          legend.position = "right"
        )
      
      if (tiene_ggrepel) {
        p2d <- p2d + ggrepel::geom_text_repel(
          aes(x = vx, y = vy, label = etiq, color = dimension),
          size = 3.1, max.overlaps = 40, show.legend = FALSE,
          box.padding = 0.35, segment.alpha = 0.4
        )
      } else {
        p2d <- p2d + geom_text(
          aes(x = vx * 1.07, y = vy * 1.07, label = etiq, color = dimension),
          size = 2.9, check_overlap = TRUE, show.legend = FALSE
        )
      }
      
      ggsave(
        file.path(dir_pl_2d, paste0("vectores_2D_", clave, "_", pe$tag, ".png")),
        plot = p2d, width = 9.5, height = 8.2, dpi = 160
      )
    }
    
    # --------------------------------------------------------------------------
    # F. PLOTS DE VECTORES EN 3D (PC1 vs PC2 vs PC3): PNG ESTÁTICO + HTML 3D
    # --------------------------------------------------------------------------
    if (p_vars >= 3) {
      # Proyección isométrica 3D limpia (no requiere paquetes externos -> nunca falla)
      # Ángulos de cámara: azimut 38° y elevación 24°
      az <- 38 * pi / 180
      el <- 24 * pi / 180
      
      df_p3 <- df_vec
      x3 <- df_p3$pc1_prcomp
      y3 <- df_p3$pc2_prcomp
      z3 <- df_p3$pc3_prcomp
      
      # Coordenadas proyectadas 2D del punto (x3, y3, z3) y de su sombra en z = 0
      df_p3$px      <- x3 * cos(az) - y3 * sin(az)
      df_p3$py      <- (x3 * sin(az) + y3 * cos(az)) * sin(el) + z3 * cos(el)
      df_p3$px_base <- x3 * cos(az) - y3 * sin(az)
      df_p3$py_base <- (x3 * sin(az) + y3 * cos(az)) * sin(el)
      df_p3$etiq3d  <- paste0(df_p3$variable, " (", sprintf("%.2f", df_p3$norma_3d_123), ")")
      
      # Ejes de referencia 3D proyectados (-1 a +1)
      ejes_3d <- data.frame(
        eje = c("PC1", "PC2", "PC3"),
        x0  = c(-1,  0,  0), y0 = c( 0, -1,  0), z0 = c( 0,  0, -1),
        x1  = c( 1,  0,  0), y1 = c( 0,  1,  0), z1 = c( 0,  0,  1)
      )
      ejes_3d$px0 <- ejes_3d$x0 * cos(az) - ejes_3d$y0 * sin(az)
      ejes_3d$py0 <- (ejes_3d$x0 * sin(az) + ejes_3d$y0 * cos(az)) * sin(el) + ejes_3d$z0 * cos(el)
      ejes_3d$px1 <- ejes_3d$x1 * cos(az) - ejes_3d$y1 * sin(az)
      ejes_3d$py1 <- (ejes_3d$x1 * sin(az) + ejes_3d$y1 * cos(az)) * sin(el) + ejes_3d$z1 * cos(el)
      ejes_3d$lbl <- c(
        sprintf("PC1 (%.1f%%)", var_pr_pct[1]),
        sprintf("PC2 (%.1f%%)", var_pr_pct[2]),
        sprintf("PC3 (%.1f%%)", var_pr_pct[3])
      )
      
      p3d <- ggplot(df_p3) +
        # Ejes 3D proyectados
        geom_segment(
          data = ejes_3d,
          aes(x = px0, y = py0, xend = px1, yend = py1),
          color = "#64748B", linewidth = 0.7,
          arrow = arrow(length = unit(0.18, "cm"), type = "open")
        ) +
        geom_text(
          data = ejes_3d,
          aes(x = px1 * 1.12, y = py1 * 1.12, label = lbl),
          fontface = "bold", size = 3.6, color = "#111418"
        ) +
        # Líneas verticales punteadas hacia el plano PC1-PC2 para leer profundidad PC3
        geom_segment(
          aes(x = px_base, y = py_base, xend = px, yend = py, color = dimension),
          linetype = "dotted", linewidth = 0.5, alpha = 0.55, show.legend = FALSE
        ) +
        # Vectores desde el origen (0,0,0)
        geom_segment(
          aes(x = 0, y = 0, xend = px, yend = py,
              color = dimension, linewidth = norma_3d_123),
          arrow = arrow(length = unit(0.22, "cm"), type = "closed"),
          alpha = 0.92
        ) +
        scale_color_manual(values = colores_dim, name = "Dimensión") +
        scale_linewidth_continuous(range = c(0.6, 1.9), name = "Fuerza 3D ||v||") +
        coord_fixed() +
        labs(
          title = paste("Vectores PCA 3D (PC1-PC2-PC3) —", etiqueta, "|", tipo),
          subtitle = "Proyección 3D desde el origen (0,0,0); líneas punteadas muestran altura sobre PC3"
        ) +
        theme_void(base_size = 11) +
        theme(
          plot.title = element_text(face = "bold", margin = margin(b = 4)),
          plot.subtitle = element_text(color = "#4A5564", margin = margin(b = 10)),
          plot.margin = margin(14, 14, 14, 14),
          plot.background = element_rect(fill = "white", color = NA)
        )
      
      if (tiene_ggrepel) {
        p3d <- p3d + ggrepel::geom_text_repel(
          aes(x = px, y = py, label = etiq3d, color = dimension),
          size = 3.0, max.overlaps = 40, show.legend = FALSE,
          box.padding = 0.35, segment.alpha = 0.35
        )
      } else {
        p3d <- p3d + geom_text(
          aes(x = px * 1.07, y = py * 1.07, label = etiq3d, color = dimension),
          size = 2.8, check_overlap = TRUE, show.legend = FALSE
        )
      }
      
      ggsave(
        file.path(dir_pl_3d, paste0("vectores_3D_", clave, ".png")),
        plot = p3d, width = 10, height = 8.5, dpi = 160
      )
      
      # Versión 3D interactiva rotatoria (HTML) si plotly está instalado
      if (tiene_plotly && tipo == "global") {
        fig3d <- plot_ly()
        for (i in seq_len(nrow(df_p3))) {
          col_i <- colores_dim[[df_p3$dimension[i]]]
          if (is.null(col_i)) col_i <- "#334155"
          fig3d <- fig3d %>%
            add_trace(
              type = "scatter3d", mode = "lines+markers+text",
              x = c(0, df_p3$pc1_prcomp[i]),
              y = c(0, df_p3$pc2_prcomp[i]),
              z = c(0, df_p3$pc3_prcomp[i]),
              text = c("", df_p3$variable[i]),
              textposition = "top center",
              name = df_p3$variable[i],
              legendgroup = df_p3$dimension[i],
              line = list(color = col_i, width = 5),
              marker = list(size = c(2, 5), color = col_i),
              hoverinfo = "text",
              hovertext = sprintf(
                "%s (%s)<br>PC1: %.3f | PC2: %.3f | PC3: %.3f<br>Fuerza 3D: %.3f",
                df_p3$variable[i], df_p3$dimension[i],
                df_p3$pc1_prcomp[i], df_p3$pc2_prcomp[i], df_p3$pc3_prcomp[i],
                df_p3$norma_3d_123[i]
              )
            )
        }
        fig3d <- fig3d %>%
          layout(
            title = paste("Vectores PCA 3D Interactivo —", etiqueta),
            scene = list(
              xaxis = list(title = sprintf("PC1 (%.1f%%)", var_pr_pct[1]), range = c(-1, 1)),
              yaxis = list(title = sprintf("PC2 (%.1f%%)", var_pr_pct[2]), range = c(-1, 1)),
              zaxis = list(title = sprintf("PC3 (%.1f%%)", var_pr_pct[3]), range = c(-1, 1))
            )
          )
        htmlwidgets::saveWidget(
          fig3d,
          file = normalizePath(
            file.path(dir_pl_3d, paste0("vectores_3D_interactivo_", clave, ".html")),
            mustWork = FALSE
          ),
          selfcontained = TRUE
        )
      }
    }
  }
}

# ==============================================================================
# 2. GUARDADO DE TABLAS CONSOLIDADAS (PARQUET + CSV)
# ==============================================================================
if (length(lista_corr_largo) == 0) {
  stop("No se encontró ningún archivo de imputación en ", dir_parquets)
}

df_corr_todo   <- bind_rows(lista_corr_largo)
df_autoval_all <- bind_rows(lista_autoval)
df_cargas_all  <- bind_rows(lista_cargas)
df_kmo_all     <- bind_rows(lista_kmo)

arrow::write_parquet(df_corr_todo,   file.path(dir_corr_pq, "00_correlaciones_todas_largo.parquet"))
arrow::write_parquet(df_autoval_all, file.path(dir_tablas,  "01_pca_autovalores_prcomp_vs_eigen.parquet"))
arrow::write_parquet(df_cargas_all,  file.path(dir_tablas,  "02_pca_cargas_vectores_prcomp_vs_eigen.parquet"))
arrow::write_parquet(df_kmo_all,     file.path(dir_tablas,  "03_pca_adecuacion_kmo_bartlett.parquet"))

write.csv(df_autoval_all, file.path(dir_tablas, "01_pca_autovalores_prcomp_vs_eigen.csv"), row.names = FALSE)
write.csv(df_cargas_all,  file.path(dir_tablas, "02_pca_cargas_vectores_prcomp_vs_eigen.csv"), row.names = FALSE)
write.csv(df_kmo_all,     file.path(dir_tablas, "03_pca_adecuacion_kmo_bartlett.csv"), row.names = FALSE)

cat("\n=== RESUMEN KMO / BARTLETT / KAISER (prcomp vs eigen) ===\n")
print(df_kmo_all %>% select(modelo, tipo_var, kmo, n_kaiser_prcomp, var_pc1_prcomp, var_pc1_3_prcomp, dif_max_autovalor))

# ==============================================================================
# 3. PLOTS COMPARATIVOS DE COMPONENTES PRINCIPALES ENTRE IMPUTACIONES Y PANELES
# ==============================================================================
colores_met <- c(
  "pmm"     = "#2B59C3",
  "rf"      = "#0F6E6E",
  "bayes"   = "#B84A27",
  "rf_puro" = "#064E3B",
  "2l_pmm"  = "#7C3AED"
)

# 3.1 Scree Plot comparativo por tipo de variable (completo vs dep25 x método)
for (tp in unique(df_autoval_all$tipo_var)) {
  df_sc <- df_autoval_all %>%
    filter(tipo_var == tp, pc_num <= 10)
  
  p_scree <- ggplot(df_sc, aes(x = pc_num, y = eigval_prcomp,
                               color = metodo, linetype = tratamiento, group = modelo)) +
    geom_hline(yintercept = 1, color = "#111418", linetype = "dotted", linewidth = 0.7) +
    geom_line(linewidth = 0.95, alpha = 0.9) +
    geom_point(size = 2.3) +
    scale_color_manual(values = colores_met, name = "Método") +
    scale_linetype_manual(values = c("completo" = "dashed", "dep25" = "solid"), name = "Panel") +
    scale_x_continuous(breaks = seq_len(max(df_sc$pc_num))) +
    labs(
      title = paste("Scree Plot comparativo entre imputaciones —", tp),
      subtitle = "Línea punteada horizontal = criterio de Kaiser (autovalor = 1)",
      x = "Componente Principal", y = "Autovalor promedio (prcomp)"
    ) +
    theme_minimal(base_size = 11) +
    theme(plot.background = element_rect(fill = "white", color = NA))
  
  ggsave(
    file.path(dir_pl_comp, paste0("01_scree_comparativo_", tp, ".png")),
    plot = p_scree, width = 9.5, height = 6, dpi = 150
  )
}

# 3.2 Varianza acumulada en PC1, PC2 y PC3 por modelo y tipo de variable
df_var3 <- df_autoval_all %>%
  filter(pc_num %in% c(1, 2, 3)) %>%
  mutate(pc_lbl = factor(paste0("Hasta ", pc), levels = c("Hasta PC1", "Hasta PC2", "Hasta PC3")))

p_var_acum <- ggplot(df_var3, aes(x = modelo, y = var_acum_prcomp, fill = pc_lbl)) +
  geom_col(position = position_dodge(width = 0.78), width = 0.72) +
  facet_wrap(~ tipo_var, scales = "free_y") +
  scale_fill_manual(values = c("Hasta PC1" = "#0F6E6E", "Hasta PC2" = "#3B82F6", "Hasta PC3" = "#94A3B8"),
                    name = "Varianza acumulada") +
  labs(
    title = "Varianza explicada acumulada (PC1 a PC3) según imputación y panel",
    subtitle = "Comparación entre panel completo y dep25 por dimensión del IMPE",
    x = NULL, y = "% de varianza acumulada"
  ) +
  theme_minimal(base_size = 10.5) +
  theme(
    axis.text.x = element_text(angle = 35, hjust = 1),
    plot.background = element_rect(fill = "white", color = NA)
  )

ggsave(
  file.path(dir_pl_comp, "02_varianza_acumulada_comparativa.png"),
  plot = p_var_acum, width = 12, height = 8, dpi = 150
)

# 3.3 Estabilidad de cargas (loadings) de PC1 y PC2 en el PCA global entre modelos
df_cg_glob <- df_cargas_all %>%
  filter(tipo_var == "global")

orden_pc1 <- df_cg_glob %>%
  group_by(variable) %>%
  summarise(m1 = mean(pc1_prcomp, na.rm = TRUE), .groups = "drop") %>%
  arrange(m1) %>%
  pull(variable)

df_cg_plot <- df_cg_glob %>%
  select(modelo, tratamiento, metodo, variable, dimension, pc1_prcomp, pc2_prcomp) %>%
  pivot_longer(cols = c(pc1_prcomp, pc2_prcomp), names_to = "comp", values_to = "carga") %>%
  mutate(
    comp     = ifelse(comp == "pc1_prcomp", "PC1 (Carga factorial)", "PC2 (Carga factorial)"),
    variable = factor(variable, levels = orden_pc1)
  )

p_estab <- ggplot(df_cg_plot, aes(x = carga, y = variable, color = metodo, shape = tratamiento)) +
  geom_vline(xintercept = 0, color = "#94A3B8", linetype = "dashed") +
  geom_point(size = 2.8, alpha = 0.88, position = position_dodge(width = 0.45)) +
  facet_wrap(~ comp, ncol = 2) +
  scale_color_manual(values = colores_met, name = "Método") +
  scale_shape_manual(values = c("completo" = 1, "dep25" = 16), name = "Panel") +
  labs(
    title = "Estabilidad de cargas factoriales (PC1 y PC2) entre imputaciones y paneles",
    subtitle = "Círculo hueco = completo (215 países) | Círculo sólido = dep25 (75 países)",
    x = "Carga factorial promedio (prcomp)", y = NULL
  ) +
  theme_minimal(base_size = 10.5) +
  theme(plot.background = element_rect(fill = "white", color = NA))

ggsave(
  file.path(dir_pl_comp, "03_estabilidad_cargas_PC1_PC2_global.png"),
  plot = p_estab, width = 12, height = 8.5, dpi = 150
)

cat("\nListo. Todos los parquets y gráficos fueron guardados en:", dir_out, "\n")