# ==============================================================================
# IMPE 1995-2024: VALIDACIÓN AVANZADA (VAN BUUREN 2012) Y MODELO MULTINIVEL
# ==============================================================================
# Qué hace este script sobre el panel dep25 en escala log (sin estandarizar):
#   1. Audita el % de NA por año (1995-2024) en las variables con >25% NA.
#   2. Corre validación cruzada por amputación (15% enmascarado) comparando:
#        - pmm_hibrido (pmm + cart en *_pib)
#        - rf_puro     (rf en las 20 variables del IMPE)
#        - 2l_pmm      (imputación multinivel por país con miceadds)
#      Calcula NRMSE, MAE, sesgo medio y cobertura del IC al 95%.
#   3. Corre los modelos definitivos mejorados (m = 25, maxit = 20) y guarda
#      tanto el objeto mids (.rds) como los 25 datasets en escala original (.parquet).
#   4. Ejecuta la prueba de sensibilidad MNAR (delta-adjustment: 0%, -10%, -20%)
#      sobre las 3 variables con >42% NA y mide la estabilidad del ranking.
# ==============================================================================

library(tidyverse)
library(arrow)
library(mice)
library(lattice)

# Activa o desactiva cada bloque según necesites
correr_validacion     <- TRUE
correr_rf_puro_final  <- TRUE
correr_2lpmm_final    <- TRUE
correr_mnar_delta     <- TRUE

# Verifica si miceadds está instalado para el método multinivel 2l.pmm
tiene_miceadds <- requireNamespace("miceadds", quietly = TRUE)
if (tiene_miceadds) {
  library(miceadds)
} else {
  message("AVISO: El paquete 'miceadds' no está instalado. ",
          "Instálalo con install.packages('miceadds') para ejecutar 2l.pmm.")
}

dir_parquets <- "DATA/PARQUETS"
dir_diag     <- "DATA/DIAGNOSTICOS_MICE"
dir.create(dir_parquets, recursive = TRUE, showWarnings = FALSE)
dir.create(dir_diag,     recursive = TRUE, showWarnings = FALSE)

# ==============================================================================
# 0. CARGA DEL PANEL dep25 EN ESCALA LOG (PREVIO A MICE)
# ==============================================================================
ruta_dep25_log <- file.path(dir_parquets, "paises_dep_25_interp_3ano_log.parquet")
if (!file.exists(ruta_dep25_log)) {
  stop("No se encontró ", ruta_dep25_log, ". Ejecuta primero IMPE_Imputacion_MICE_Log.R.")
}

df_log <- arrow::read_parquet(ruta_dep25_log) %>%
  arrange(iso3c, year)

# Columnas excluidas de imputación y predicción (IDs y controles ctrl_/crtl_)
vars_id   <- c("iso3c", "country", "iso2c", "year")
vars_ctrl <- grep("^(ctrl_|crtl_)", colnames(df_log), value = TRUE)
vars_excl <- unique(c(vars_id, vars_ctrl))

# Variables del IMPE (las que sí participan en MICE)
vars_impe <- setdiff(colnames(df_log), vars_excl)

# Variables transformadas con sign(x) * log1p(abs(x))
vars_log <- intersect(
  c("prod_exp_total", "prod_pib_pcap_ppa", "fin_regalias_rec",
    "tech_investigad", "tech_exp_serv_dig", "tech_imp_serv_dig",
    "tech_patentes_tic", "tech_mnf_val_added", "fin_exp_serv_fin_seg"),
  vars_impe
)

# Variables share del PIB (usadas con cart solo en pmm_hibrido)
vars_share_pib <- intersect(
  c("prod_manuf_pib", "prod_fbcf_pib", "fin_ied_sal_pib",
    "fin_mkt_cap_pib", "fin_cred_priv_pib", "tech_id_pib"),
  vars_impe
)

# Pares/tríos redundantes que no deben predecirse entre sí
pares_duplicados <- list(
  c("prod_manuf_pib", "tech_mnf_val_added"),
  c("prod_exp_total", "pord_exp_fuel", "pord_exp_food")
)

# Columnas auxiliares para el modelo multinivel (sin NAs, no se imputan)
df_work <- df_log %>%
  mutate(
    id_pais = as.integer(as.factor(iso3c)),
    year_c  = as.numeric(year - 2010)
  )

vars_aux_panel <- c("id_pais", "year_c")

# ==============================================================================
# 1. AUDITORÍA TEMPORAL DE NA POR AÑO (1995-2024)
# ==============================================================================
vars_altos_na <- intersect(
  c("tech_exp_serv_dig", "tech_imp_serv_dig", "tech_exp_alta",
    "fin_mkt_cap_pib", "tech_patentes_tic", "tech_investigad"),
  vars_impe
)

tabla_na_anio <- df_log %>%
  group_by(year) %>%
  summarise(
    n_paises = n(),
    across(all_of(vars_altos_na), ~ round(100 * mean(is.na(.x)), 1)),
    .groups = "drop"
  )

write.csv(
  tabla_na_anio,
  file.path(dir_diag, "07_na_por_anio_dep25.csv"),
  row.names = FALSE
)
cat("Guardado: 07_na_por_anio_dep25.csv\n")

# ==============================================================================
# 2. VALIDACIÓN CRUZADA POR AMPUTACIÓN (15% OBSERVADO ENMASCARADO)
# ==============================================================================
if (correr_validacion) {
  cat("\n--- Iniciando validación cruzada por amputación (15% observado) ---\n")
  set.seed(2026)
  
  df_val <- df_work
  mascara_val <- list()
  
  for (v in vars_impe) {
    idx_obs <- which(!is.na(df_val[[v]]))
    if (length(idx_obs) >= 30) {
      n_ocultar <- max(10L, round(0.15 * length(idx_obs)))
      idx_mask  <- sort(sample(idx_obs, size = n_ocultar, replace = FALSE))
      mascara_val[[v]] <- list(
        idx   = idx_mask,
        real  = as.numeric(df_val[[v]][idx_mask]),
        sd_v  = sd(as.numeric(df_work[[v]]), na.rm = TRUE)
      )
      df_val[[v]][idx_mask] <- NA
    }
  }
  
  # Matriz de predictores base (sin IDs ni controles)
  pred_base <- quickpred(df_val, mincor = 0.10, minpuc = 0.25)
  for (col_e in intersect(c(vars_excl, vars_aux_panel), colnames(pred_base))) {
    pred_base[, col_e] <- 0
    pred_base[col_e, ] <- 0
  }
  for (grupo in pares_duplicados) {
    g_ok <- intersect(grupo, colnames(pred_base))
    if (length(g_ok) >= 2) {
      for (a in g_ok) {
        for (b in g_ok) {
          if (a != b) pred_base[a, b] <- 0
        }
      }
    }
  }
  diag(pred_base) <- 0
  
  # Respaldo por si alguna variable queda sin predictores
  for (v in vars_impe) {
    if (sum(is.na(df_val[[v]])) > 0 && sum(pred_base[v, ]) == 0) {
      cors <- suppressWarnings(abs(cor(
        df_val[, setdiff(vars_impe, v), drop = FALSE],
        df_val[[v]],
        use = "pairwise.complete.obs"
      )))
      cors[is.na(cors)] <- 0
      top_preds <- names(sort(cors[, 1], decreasing = TRUE))[1:min(5, nrow(cors))]
      pred_base[v, top_preds] <- 1
    }
  }
  
  # Lista de modelos a competir en la validación
  modelos_val <- c("pmm_hibrido", "rf_puro")
  if (tiene_miceadds) {
    modelos_val <- c(modelos_val, "2l_pmm")
  }
  
  resultados_var <- list()
  
  for (mod in modelos_val) {
    cat("\nCorriendo validación [", mod, "] (m = 10, maxit = 10)...\n")
    
    meth <- rep("", ncol(df_val))
    names(meth) <- colnames(df_val)
    pred_mod <- pred_base
    
    for (v in vars_impe) {
      if (sum(is.na(df_val[[v]])) > 0) {
        if (mod == "pmm_hibrido") {
          meth[v] <- ifelse(v %in% vars_share_pib, "cart", "pmm")
        } else if (mod == "rf_puro") {
          meth[v] <- "rf"
        } else if (mod == "2l_pmm") {
          meth[v] <- "2l.pmm"
          pred_mod[v, "id_pais"] <- -2
          pred_mod[v, "year_c"]  <- 1
        }
      }
    }
    
    fit_val <- mice(
      df_val,
      m               = 10,
      maxit           = 10,
      method          = meth,
      predictorMatrix = pred_mod,
      seed            = 2026,
      printFlag       = FALSE
    )
    
    for (v in names(mascara_val)) {
      idx_m  <- mascara_val[[v]]$idx
      y_real <- mascara_val[[v]]$real
      sd_ref <- mascara_val[[v]]$sd_v
      
      # Matriz (n_ocultar x m) con los valores imputados en cada una de las m bases
      mat_imp <- matrix(NA_real_, nrow = length(idx_m), ncol = fit_val$m)
      for (k in seq_len(fit_val$m)) {
        comp_k <- complete(fit_val, action = k)
        mat_imp[, k] <- as.numeric(comp_k[[v]][idx_m])
      }
      
      y_hat  <- rowMeans(mat_imp, na.rm = TRUE)
      q025   <- apply(mat_imp, 1, quantile, probs = 0.025, na.rm = TRUE)
      q975   <- apply(mat_imp, 1, quantile, probs = 0.975, na.rm = TRUE)
      
      rmse   <- sqrt(mean((y_hat - y_real)^2, na.rm = TRUE))
      nrmse  <- ifelse(sd_ref > 0, rmse / sd_ref, NA_real_)
      mae    <- mean(abs(y_hat - y_real), na.rm = TRUE)
      sesgo  <- mean(y_hat - y_real, na.rm = TRUE)
      cob95  <- mean(y_real >= q025 & y_real <= q975, na.rm = TRUE)
      rat_sd <- sd(as.vector(mat_imp), na.rm = TRUE) / sd(y_real, na.rm = TRUE)
      
      resultados_var[[paste0(mod, "_", v)]] <- data.frame(
        modelo      = mod,
        variable    = v,
        n_enmascar  = length(idx_m),
        nrmse       = round(nrmse, 4),
        mae         = round(mae, 4),
        sesgo_medio = round(sesgo, 4),
        cobertura95 = round(cob95, 4),
        ratio_sd    = round(rat_sd, 4),
        stringsAsFactors = FALSE
      )
    }
  }
  
  df_val_var <- bind_rows(resultados_var)
  write.csv(
    df_val_var,
    file.path(dir_diag, "08_validacion_amputacion_por_variable.csv"),
    row.names = FALSE
  )
  
  df_val_resumen <- df_val_var %>%
    group_by(modelo) %>%
    summarise(
      n_vars           = n(),
      nrmse_promedio   = round(mean(nrmse, na.rm = TRUE), 4),
      nrmse_mediano    = round(median(nrmse, na.rm = TRUE), 4),
      cobertura95_prom = round(mean(cobertura95, na.rm = TRUE), 4),
      ratio_sd_mediano = round(median(ratio_sd, na.rm = TRUE), 4),
      desv_ratio_sd    = round(mean(abs(ratio_sd - 1), na.rm = TRUE), 4),
      .groups          = "drop"
    ) %>%
    arrange(nrmse_promedio)
  
  write.csv(
    df_val_resumen,
    file.path(dir_diag, "09_validacion_amputacion_resumen.csv"),
    row.names = FALSE
  )
  
  cat("\n=== RESUMEN DE VALIDACIÓN POR AMPUTACIÓN (menor NRMSE = mejor) ===\n")
  print(df_val_resumen)
}

# ==============================================================================
# 3. MODELOS DEFINITIVOS MEJORADOS EN dep25 (m = 25, maxit = 20)
# ==============================================================================
modelos_finales <- character(0)
if (correr_rf_puro_final) modelos_finales <- c(modelos_finales, "rf_puro")
if (correr_2lpmm_final && tiene_miceadds) modelos_finales <- c(modelos_finales, "2l_pmm")

if (length(modelos_finales) > 0) {
  pred_def <- quickpred(df_work, mincor = 0.10, minpuc = 0.25)
  for (col_e in intersect(c(vars_excl, vars_aux_panel), colnames(pred_def))) {
    pred_def[, col_e] <- 0
    pred_def[col_e, ] <- 0
  }
  for (grupo in pares_duplicados) {
    g_ok <- intersect(grupo, colnames(pred_def))
    if (length(g_ok) >= 2) {
      for (a in g_ok) {
        for (b in g_ok) {
          if (a != b) pred_def[a, b] <- 0
        }
      }
    }
  }
  diag(pred_def) <- 0
  
  for (v in vars_impe) {
    if (sum(is.na(df_work[[v]])) > 0 && sum(pred_def[v, ]) == 0) {
      cors <- suppressWarnings(abs(cor(
        df_work[, setdiff(vars_impe, v), drop = FALSE],
        df_work[[v]],
        use = "pairwise.complete.obs"
      )))
      cors[is.na(cors)] <- 0
      top_preds <- names(sort(cors[, 1], decreasing = TRUE))[1:min(5, nrow(cors))]
      pred_def[v, top_preds] <- 1
    }
  }
  
  for (mod in modelos_finales) {
    cat("\n--- Corriendo modelo definitivo dep25 [", mod, "] (m = 25, maxit = 20) ---\n")
    
    meth_def <- rep("", ncol(df_work))
    names(meth_def) <- colnames(df_work)
    pred_m <- pred_def
    
    for (v in vars_impe) {
      if (sum(is.na(df_work[[v]])) > 0) {
        if (mod == "rf_puro") {
          meth_def[v] <- "rf"
        } else if (mod == "2l_pmm") {
          meth_def[v] <- "2l.pmm"
          pred_m[v, "id_pais"] <- -2
          pred_m[v, "year_c"]  <- 1
        }
      }
    }
    
    fit_def <- mice(
      df_work,
      m               = 25,
      maxit           = 20,
      method          = meth_def,
      predictorMatrix = pred_m,
      seed            = 123,
      printFlag       = TRUE
    )
    
    # Guardar objeto mids (en escala log, para diagnósticos y reglas de Rubin)
    ruta_rds <- file.path(dir_parquets, paste0("panel_dep25_interp3_", mod, "_m25_it20_mids.rds"))
    saveRDS(fit_def, ruta_rds)
    
    # Exportar las 25 bases apiladas en escala ORIGINAL (sin promediar)
    df_long <- complete(fit_def, action = "long", include = FALSE) %>%
      select(-any_of(vars_aux_panel))
    
    for (v in vars_log) {
      x_log <- as.numeric(df_long[[v]])
      df_long[[v]] <- sign(x_log) * expm1(abs(x_log))
    }
    
    ruta_pq <- file.path(dir_parquets, paste0("panel_dep25_interp3_", mod, "_m25_it20_long.parquet"))
    arrow::write_parquet(df_long, ruta_pq)
    cat("Guardados:", basename(ruta_rds), "y", basename(ruta_pq), "\n")
    
    # Gráfico rápido de convergencia (primeras 6 variables con NA)
    vars_conv <- names(which(fit_def$method != "" & fit_def$nmis >= 2))
    if (length(vars_conv) > 0) {
      bloques <- split(vars_conv, ceiling(seq_along(vars_conv) / 6))
      for (b in seq_along(bloques)) {
        png(
          file.path(dir_diag, paste0("01_convergencia_dep25_", mod, "_it20_parte", b, ".png")),
          width = 1400, height = 1000, res = 130
        )
        print(plot(fit_def, y = bloques[[b]]))
        dev.off()
      }
    }
  }
}

# ==============================================================================
# 4. PRUEBA DE SENSIBILIDAD MNAR (DELTA-ADJUSTMENT, VAN BUUREN §6.2)
# ==============================================================================
if (correr_mnar_delta) {
  cat("\n--- Ejecutando prueba de sensibilidad MNAR (delta-adjustment) ---\n")
  
  # Usa rf_puro definitivo si existe; si no, usa el dep25_rf ya guardado
  ruta_rds_base <- file.path(dir_parquets, "panel_dep25_interp3_rf_puro_m25_it20_mids.rds")
  if (!file.exists(ruta_rds_base)) {
    ruta_rds_base <- file.path(dir_parquets, "panel_dep25_interp3_rf_mids.rds")
  }
  
  if (!file.exists(ruta_rds_base)) {
    message("No se encontró un archivo mids de dep25_rf para la prueba MNAR.")
  } else {
    fit_base <- readRDS(ruta_rds_base)
    df_long_base <- complete(fit_base, action = "long", include = FALSE)
    
    # Variables con >40% NA en dep25
    vars_mnar <- intersect(
      c("tech_exp_serv_dig", "tech_imp_serv_dig", "tech_exp_alta"),
      colnames(df_long_base)
    )
    
    # Indicador de celdas originalmente faltantes (repetido m veces en formato long)
    m_total <- fit_base$m
    es_na_orig <- list()
    for (v in vars_mnar) {
      es_na_orig[[v]] <- rep(is.na(fit_base$data[[v]]), times = m_total)
    }
    
    deltas <- c(0, -0.10, -0.20)
    rankings_delta <- list()
    
    for (d in deltas) {
      df_d <- df_long_base
      for (v in vars_mnar) {
        idx_na <- which(es_na_orig[[v]])
        if (v %in% vars_log) {
          # En escala log, sumar log(1 + d) equivale a multiplicar la variable original por (1 + d)
          df_d[[v]][idx_na] <- df_d[[v]][idx_na] + log(1 + d)
        } else {
          df_d[[v]][idx_na] <- df_d[[v]][idx_na] * (1 + d)
        }
      }
      
      # Índice proxy estandarizado post-imputación para medir estabilidad del ranking por país
      df_z <- df_d %>%
        group_by(.imp) %>%
        mutate(across(
          all_of(vars_impe),
          ~ as.numeric(scale(.x))
        )) %>%
        ungroup()
      
      df_z$score_proxy <- rowMeans(as.matrix(df_z[, vars_impe]), na.rm = TRUE)
      
      rank_pais <- df_z %>%
        group_by(iso3c) %>%
        summarise(score_medio = mean(score_proxy, na.rm = TRUE), .groups = "drop") %>%
        mutate(rango = rank(-score_medio, ties.method = "average"))
      
      rankings_delta[[as.character(d)]] <- rank_pais
    }
    
    r0 <- rankings_delta[["0"]]
    res_mnar <- list()
    for (d in deltas) {
      rd <- rankings_delta[[as.character(d)]]
      unido <- inner_join(r0, rd, by = "iso3c", suffix = c("_base", "_delta"))
      res_mnar[[as.character(d)]] <- data.frame(
        delta_pct        = paste0(round(d * 100), "%"),
        cor_spearman     = round(cor(unido$rango_base, unido$rango_delta, method = "spearman"), 5),
        cor_pearson_score = round(cor(unido$score_medio_base, unido$score_medio_delta), 5),
        cambio_rango_med = round(median(abs(unido$rango_base - unido$rango_delta)), 2),
        cambio_rango_max = round(max(abs(unido$rango_base - unido$rango_delta)), 2),
        stringsAsFactors = FALSE
      )
    }
    
    df_mnar <- bind_rows(res_mnar)
    write.csv(
      df_mnar,
      file.path(dir_diag, "10_sensibilidad_mnar_delta.csv"),
      row.names = FALSE
    )
    
    cat("\n=== SENSIBILIDAD MNAR (estabilidad del ranking ante caídas de -10% y -20%) ===\n")
    print(df_mnar)
  }
}

cat("\nProceso finalizado. Revisa los archivos 07 a 10 en:", dir_diag, "\n")