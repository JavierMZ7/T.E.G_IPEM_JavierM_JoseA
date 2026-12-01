library(tidyverse)
library(mice)
library(lattice)

# ==============================================================================
# SCRIPT DE DIAGNÓSTICOS COMPARATIVOS DE VAN BUUREN (PMM vs BAYES vs RF)
# Lee directamente los objetos *_mids.rds ya guardados sin volver a correr MICE.
# ==============================================================================
dir_parquets <- "DATA/PARQUETS"
dir_diag     <- "DATA/DIAGNOSTICOS_MICE"
dir.create(dir_diag, recursive = TRUE, showWarnings = FALSE)

# Catálogo de archivos mids generados por el script de imputación
archivos_mids <- list(
  completo_pmm   = file.path(dir_parquets, "panel_interp3_pmm_mids.rds"),
  completo_bayes = file.path(dir_parquets, "panel_interp3_bayes_mids.rds"),
  completo_rf    = file.path(dir_parquets, "panel_interp3_rf_mids.rds"),
  dep25_pmm      = file.path(dir_parquets, "panel_dep25_interp3_pmm_mids.rds"),
  dep25_bayes    = file.path(dir_parquets, "panel_dep25_interp3_bayes_mids.rds"),
  dep25_rf       = file.path(dir_parquets, "panel_dep25_interp3_rf_mids.rds")
)

# Tabla acumulada para comparar la eficiencia distribucional entre métodos
resumen_comparativo <- list()

for (etiqueta in names(archivos_mids)) {
  
  ruta_rds <- archivos_mids[[etiqueta]]
  
  if (!file.exists(ruta_rds)) {
    cat("\n[OMITIDO] No se encontró:", ruta_rds, "\n")
    next
  }
  
  cat("\n====================================================================\n")
  cat("GENERANDO DIAGNÓSTICOS PARA:", etiqueta, "\n")
  cat("====================================================================\n")
  
  fit_mice <- readRDS(ruta_rds)
  df_orig  <- fit_mice$data
  
  # Variables efectivamente imputadas (excluye IDs y variables ctrl_/crtl_)
  vars_imputar <- names(fit_mice$method)[fit_mice$method != ""]
  vars_graf    <- names(fit_mice$nmis)[fit_mice$method != "" & fit_mice$nmis >= 2]
  n_eventos    <- if (is.null(fit_mice$loggedEvents)) 0L else nrow(fit_mice$loggedEvents)
  
  # 1) Guardar loggedEvents si existen
  if (n_eventos > 0) {
    write.csv(fit_mice$loggedEvents,
              file.path(dir_diag, paste0("00_loggedEvents_", etiqueta, ".csv")),
              row.names = FALSE)
  }
  
  # 2) Tabla numérica de comparación observado vs. imputado (todas las m imputaciones)
  for (v in vars_graf) {
    x_obs <- as.numeric(df_orig[[v]][!is.na(df_orig[[v]])])
    x_imp <- as.numeric(unlist(fit_mice$imp[[v]]))
    x_imp <- x_imp[!is.na(x_imp)]
    
    if (length(x_obs) >= 2 && length(x_imp) >= 2) {
      resumen_comparativo[[paste0(etiqueta, "_", v)]] <- data.frame(
        modelo         = etiqueta,
        variable       = v,
        metodo_var     = unname(fit_mice$method[v]),
        n_obs          = length(x_obs),
        n_na           = unname(fit_mice$nmis[v]),
        pct_na         = round(100 * unname(fit_mice$nmis[v]) / nrow(df_orig), 2),
        media_obs      = round(mean(x_obs), 4),
        media_imp      = round(mean(x_imp), 4),
        dif_media      = round(mean(x_imp) - mean(x_obs), 4),
        sd_obs         = round(sd(x_obs), 4),
        sd_imp         = round(sd(x_imp), 4),
        ratio_sd       = round(sd(x_imp) / sd(x_obs), 3),
        min_obs        = round(min(x_obs), 4),
        min_imp        = round(min(x_imp), 4),
        max_obs        = round(max(x_obs), 4),
        max_imp        = round(max(x_imp), 4),
        logged_events  = n_eventos,
        stringsAsFactors = FALSE
      )
    }
  }
  
  # 3) Gráficos en bloques de 6 variables
  if (length(vars_graf) > 0) {
    bloques <- split(vars_graf, ceiling(seq_along(vars_graf) / 6))
    
    for (b in seq_along(bloques)) {
      vars_b   <- bloques[[b]]
      form_den <- as.formula(paste("~", paste(vars_b, collapse = " + ")))
      # Fórmula corregida para bwplot (incluye ~ .imp para que no salga en blanco)
      form_bw  <- as.formula(paste(paste(vars_b, collapse = " + "), "~ .imp"))
      
      # 3a) Convergencia (trace plots de media y DE)
      tryCatch({
        p_conv <- eval(bquote(plot(fit_mice, .(vars_b))))
        png(file.path(dir_diag, paste0("01_convergencia_", etiqueta, "_parte", b, ".png")),
            width = 1400, height = 1000, res = 120)
        print(p_conv)
        dev.off()
      }, error = function(e) {
        if (dev.cur() > 1) dev.off()
        cat("Aviso convergencia [", etiqueta, "parte", b, "]:", conditionMessage(e), "\n")
      })
      
      # 3b) Densidades: observado (azul) vs imputado (rojo)
      tryCatch({
        p_dens <- eval(bquote(densityplot(fit_mice, .(form_den))))
        png(file.path(dir_diag, paste0("02_densidad_", etiqueta, "_parte", b, ".png")),
            width = 1400, height = 950, res = 120)
        print(p_dens)
        dev.off()
      }, error = function(e) {
        if (dev.cur() > 1) dev.off()
        cat("Aviso densidad [", etiqueta, "parte", b, "]:", conditionMessage(e), "\n")
      })
      
      # 3c) Boxplots: observado (0) vs imputaciones (1..m)
      tryCatch({
        p_bw <- eval(bquote(bwplot(fit_mice, .(form_bw))))
        png(file.path(dir_diag, paste0("03_boxplot_", etiqueta, "_parte", b, ".png")),
            width = 1600, height = 1000, res = 120)
        print(p_bw)
        dev.off()
      }, error = function(e) {
        if (dev.cur() > 1) dev.off()
        cat("Aviso boxplot [", etiqueta, "parte", b, "]:", conditionMessage(e), "\n")
      })
    }
    
    # 3d) Dispersión bivariada de referencia (imp 0 a 5)
    if (all(c("prod_exp_total", "prod_pib_pcap_ppa") %in% colnames(df_orig))) {
      tryCatch({
        p_biv <- xyplot(fit_mice, prod_exp_total ~ prod_pib_pcap_ppa | .imp,
                        subset = as.integer(.imp) <= 6, pch = c(1, 20),
                        main = paste("Relación bivariada (imp 0-5) —", etiqueta))
        png(file.path(dir_diag, paste0("04_bivariado_", etiqueta, ".png")),
            width = 1400, height = 1000, res = 120)
        print(p_biv)
        dev.off()
      }, error = function(e) {
        if (dev.cur() > 1) dev.off()
        cat("Aviso bivariado [", etiqueta, "]:", conditionMessage(e), "\n")
      })
    }
    
    # 3e) Diagnóstico condicional por Propensity Score (Raghunathan & Bondarenko, §5.6.2)
    incompleto_impe <- as.integer(ici(df_orig[, vars_imputar, drop = FALSE]))
    if (length(unique(incompleto_impe)) == 2) {
      vars_ps <- intersect(
        c("prod_manuf_pib", "prod_exp_total", "prod_pib_pcap_ppa",
          "fin_cred_priv_pib", "tech_id_pib"),
        vars_imputar
      )
      if (length(vars_ps) >= 2 && "tech_id_pib" %in% vars_graf) {
        tryCatch({
          form_ps <- as.formula(paste("incompleto_impe ~", paste(vars_ps, collapse = " + ")))
          ps_mat  <- matrix(NA_real_, nrow = nrow(df_orig), ncol = fit_mice$m)
          for (k in seq_len(fit_mice$m)) {
            df_k <- complete(fit_mice, k)
            df_k$incompleto_impe <- incompleto_impe
            mod_ps <- suppressWarnings(glm(form_ps, data = df_k, family = binomial))
            ps_mat[, k] <- fitted.values(mod_ps)
          }
          ps_prom <- rowMeans(ps_mat, na.rm = TRUE)
          ps_rep  <- rep(ps_prom, fit_mice$m + 1)
          
          p_ps <- xyplot(fit_mice, tech_id_pib ~ ps_rep | .imp,
                         subset = as.integer(.imp) <= 6,
                         xlab = "Probabilidad de registro incompleto (Propensity Score)",
                         ylab = "tech_id_pib", pch = c(1, 19),
                         main = paste("Diagnóstico condicional MAR —", etiqueta))
          png(file.path(dir_diag, paste0("05_propensity_score_", etiqueta, ".png")),
              width = 1400, height = 1000, res = 120)
          print(p_ps)
          dev.off()
        }, error = function(e) {
          if (dev.cur() > 1) dev.off()
          cat("Aviso propensity score [", etiqueta, "]:", conditionMessage(e), "\n")
        })
      }
    }
  }
}

# ==============================================================================
# 4. EXPORTAR TABLA COMPARATIVA ENTRE MÉTODOS (PMM vs BAYES vs RF)
# ==============================================================================
if (length(resumen_comparativo) > 0) {
  df_comp <- bind_rows(resumen_comparativo)
  ruta_comp <- file.path(dir_diag, "06_comparacion_metodos_imputacion.csv")
  write.csv(df_comp, ruta_comp, row.names = FALSE)
  cat("\nTabla comparativa guardada en:", ruta_comp, "\n")
} else {
  cat("\nNo se encontraron archivos *_mids.rds para diagnosticar.\n")
}