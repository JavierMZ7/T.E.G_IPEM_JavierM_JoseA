# IMPE (1995–2024) — Guía Metodológica y Manual de Ejecución del Pipeline en R

Este repositorio documenta la construcción, validación estadística, análisis de sensibilidad y visualización del **Índice Multidimensional de Poder Económico (IMPE, 1995–2024)** para un panel balanceado de **75 países** a lo largo de **30 años** ($N = 2{,}250$ observaciones), desarrollado como Trabajo Especial de Grado (T.E.G.) en la Escuela de Economía de la Universidad Central de Venezuela (UCV).

Todo el flujo econométrico sigue dos estándares:

1. **Imputación múltiple de datos faltantes**: Stef van Buuren (*Flexible Imputation of Missing Data*, 2012) y Reglas de Rubin (1987).

2. **Construcción de indicadores compuestos**: Manual de la **OCDE / JRC (2008)** (*Handbook on Constructing Composite Indicators: Methodology and User Guide*).

## 1. Arquitectura de Datos y Reglas de Diseño

### Estructura de variables (20 indicadores + 2 controles externos)

| Dimensión (Paso 1 OCDE) | N.º | Variables incluidas | Escala antes de MICE | 
| ----- | ----- | ----- | ----- | 
| **Productiva** | 7 | `prod_manuf_pib`, `prod_exp_total`*, `prod_fbcf_pib`, `prod_pib_pcap_ppa`*, `prod_eci`, `pord_exp_fuel`, `pord_exp_food` | Nivel / % (`*` en $\text{sign}(x)\ln(1+\vert{}x\vert{})$) | 
| **Financiera** | 5 | `fin_ied_sal_pib`, `fin_mkt_cap_pib`, `fin_cred_priv_pib`, `fin_regalias_rec`*, `fin_exp_serv_fin_seg`* | Nivel / % (`*` en $\text{sign}(x)\ln(1+\vert{}x\vert{})$) | 
| **Tecnológica** | 8 | `tech_id_pib`, `tech_investigad`*, `tech_exp_alta`, `tech_serv_ict_pct`, `tech_exp_serv_dig`*, `tech_imp_serv_dig`*, `tech_patentes_tic`*, `tech_mnf_val_added`\* | Nivel / % (`*` en $\text{sign}(x)\ln(1+\vert{}x\vert{})$) | 
| **Controles externos** | 2 | `ctrl_pib_nominal`, `crtl_eci_rank` | **Excluidos** de MICE, PCA y cálculo del IMPE; usados solo en el Paso 9 (validación externa) | 

### Cuatro reglas metodológicas innegociables del pipeline

1. **Cero estandarización previa a MICE**: las variables no se estandarizan (`scale()`) antes de imputar; solo se aplica transformación logarítmica simétrica a las 9 variables de nivel/flujo con colas muy largas.

2. **Combinación estricta por Reglas de Rubin (**$m = 25$**)**: nunca se promedian las 25 bases imputadas antes de analizar. Cada correlación (vía $z$ de Fisher), cada PCA y cada puntaje del IMPE se calcula por separado en `.imp = 1..25` y se combina al final obteniendo media, varianza entre imputaciones ($B$), error estándar (EE) e intervalos de confianza al 95%.

3. **Polaridad natural y tratamiento uniforme de extremos**: no se invierte artificialmente el signo de `pord_exp_food` ni `pord_exp_fuel`. Se aplica winsorización uniforme `[p2.5, p97.5]` a las 20 variables del panel antes de normalizar.

4. **Trazabilidad dual obligatoria**: en los Bloques A, B, C y D, cada transformación y cálculo intermedio o final se guarda simultáneamente en `.parquet` (`PARQUETS/`), `.rds` (`RDS/`) y `.csv` (`TABLAS/`).

## 2. Orden Exacto de Ejecución de los Scripts

Ejecuta los scripts en RStudio **en el siguiente orden estricto** desde la raíz del proyecto (donde vive la carpeta `DATA/`):

| Orden | Archivo `.R` | Qué hace exactamente | Insumos principales | Salidas principales | 
| ----- | ----- | ----- | ----- | ----- | 
| **1** | `HAND MADE IMPUTACION COMPROBATION.R` | Auditoría visual y distribucional de Van Buuren (PMM vs. Bayes vs. RF en paneles `completo` y `dep25`): convergencia, densidades, boxplots, dispersión bivariada y *propensity score*. | `DATA/PARQUETS/*_mids.rds` | `DATA/DIAGNOSTICOS_MICE/` (`00` a `06_*.csv` y PNGs) | 
| **2** | `HAND MADE IMPUTACIONE ADICIONALEs.R` | Auditoría de NAs por año, validación cruzada por amputación (15%) comparando `pmm_hibrido`, `rf_puro` y `2l_pmm` (`miceadds`), corridas definitivas (`m = 25, maxit = 20`) y prueba MNAR (*delta-adjustment*: `0%`, `-10%`, `-20%`). | `DATA/PARQUETS/paises_dep_25_interp_3ano_log.parquet` | `panel_dep25_interp3_2l_pmm_m25_it20_mids.rds`, `*_rf_puro_*`, `07` a `10_*.csv` | 
| **3** | `HAND MADE CORREL & PCA.R` | Correlaciones combinadas por Fisher-$z$ (Parquet), PCA dual (`prcomp` por `.imp` + `eigen(R_rubin)`), KMO, Bartlett, Kaiser, y gráficos de vectores en 2D y 3D. | `DATA/PARQUETS/*_long_log.parquet` o `*_mids.rds` | `DATA/ANALISIS_PCA_CORR/` (Parquets de correlación, tablas PCA y gráficos 2D/3D) | 
| **4** | `HAND MADE Construccion IMPE OCDE .R` *(Bloque A)* | **Pasos 4b, 5 y 6 OCDE**: winsorización `[p2.5, p97.5]`, Alfa de Cronbach, pesos PCA-Varimax (Nicoletti et al., 2000), normalización `[1, 100]` + Z-score, agregación híbrida lineal-geométrica por `.imp = 1..25` y combinación Rubin (`dep25_2l_pmm` y `dep25_rf_puro`). | `DATA/PARQUETS/PARQUETS_DEP_25_NAS/INTERPOLADO3ANOS/MICE/` | `DATA/IMPE_OCDE/BLOQUE_A/` (`PARQUETS/`, `RDS/`, `TABLAS/`, `PLOTS/`) | 
| **5** | `IMPE_BloqueB_Sensibilidad_OCDE.R` *(Bloque B)* | **Paso 7 OCDE**: matriz de 10 escenarios (imputación × normalización × ponderación × agregación, incluyendo **PCA Global 20 vars**), *leave-one-out* de 20 indicadores, submuestra temporal `2010–2023`, métrica $\bar{R}_S$ y bandas Fig. 24. | `DATA/IMPE_OCDE/BLOQUE_A/PARQUETS/` | `DATA/IMPE_OCDE/BLOQUE_B/` (`PARQUETS/`, `RDS/`, `TABLAS/`, `PLOTS/`) | 
| **6** | `IMPE_BloqueC_Validacion_y_Visualizacion_OCDE.R` *(Bloque C)* | **Pasos 8, 9 y 10 OCDE**: descomposición por pilares, regresión estandarizada, clustering Ward, validación externa vs. `ctrl_pib_nominal` y `crtl_eci_rank` (con `IMPE_sin_ECI`), residuos, series 1995–2024 y cuadrante Fig. 9. | `DATA/IMPE_OCDE/BLOQUE_A/PARQUETS/` + controles en `DATA/PARQUETS/` | `DATA/IMPE_OCDE/BLOQUE_C/` (`PARQUETS/`, `RDS/`, `TABLAS/`, `PLOTS/`) | 
| **7** | `IMPE_BloqueD_Analisis_Profundo_Clusters_y_Excel.R` *(Bloque D)* | **Análisis profundo y Excel final de TEG**: clustering comparado (Ward + K-means + Silhouette + Codo + transiciones de cluster 1995→2024), convergencia $\sigma$ y $\beta$, aporte ponderado por indicador, volatilidad y exportación del libro Excel definitivo (`openxlsx`). | `BLOQUE_A`, `BLOQUE_B` y `BLOQUE_C` (`PARQUETS/`) | `DATA/IMPE_OCDE/BLOQUE_D/` + Excel `IMPE_Resultados_Definitivos_Capitulo4_TEG.xlsx` | 

## 3. Cómo se Construyó el Índice Óptimo y Por Qué

### A. Elección del panel y método de imputación (`dep25_2l_pmm`)

* **Panel depurado (`dep25`, 75 países × 30 años)**: se descartó el panel `completo` (215 países) porque la alta proporción de faltantes generó un artefacto de reciclaje de donantes en `tech_id_pib` que desapareció por completo en `dep25`.

* **Descarte de `bayes` (`norm`)**: produjo porcentajes negativos imposibles en 5–9 variables, extrapolaciones irreales (`prod_exp_total` en escala log hasta `42.01` vs. máximo observado `28.91`) y destruyó la multimodalidad de `prod_pib_pcap_ppa`.

* **Victoria empírica de `2l_pmm` (imputación multinivel por país con `miceadds`)**: en validación cruzada por amputación al 15%, `2l_pmm` ganó en **15 de 20 variables** con `NRMSE = 0.363` (reducción de **23.1%** frente a `rf_puro = 0.473` y **39.8%** frente a `pmm_hibrido = 0.603`), mejor cobertura del IC 95% (`90.6%`) y conservación exacta de la varianza (`ratio_sd = 1.0015`). `rf_puro` se mantuvo como modelo de sensibilidad.

* **Inmunidad MNAR**: desplazamientos artificiales de `-10%` y `-20%` sobre las 3 variables con >40% NA arrojaron $\rho \ge 0.99989$ y cambio máximo de **1 puesto**.

### B. Construcción OCDE/JRC (2008) del IMPE Óptimo

1. **Winsorización uniforme `[p2.5, p97.5]`**: contiene extremos severos (ej. `fin_ied_sal_pib` de `[-382.7%, +453.2%]` a `[-3.25%, +37.75%]`, y `fin_mkt_cap_pib` de `1,777.2%` a `253.8%`) sin sesgar ninguna dimensión.

2. **Normalización Min-Max global `[1, 100]` (1995–2024)**: preserva comparabilidad intertemporal estricta en los 30 años y garantiza un piso positivo (`1`) necesario para la media geométrica.

3. **Ponderación objetiva PCA-Varimax por dimensión (Nicoletti et al., 2000; OCDE 2008, Tablas 17–18)**: calcula pesos fijos en el tiempo sobre la matriz de correlaciones combinada vía Fisher-$z$, reteniendo factores por criterio de Kaiser ($\lambda > 1$: 3 factores en Productiva, 1 en Financiera, 2 en Tecnológica).

4. **Agregación híbrida (OCDE 2008, §6.2)**:

   * **Nivel 1 (Indicadores** $\rightarrow$ **Subíndice)**: media aritmética ponderada por PCA-Varimax dentro de cada dimensión.

   * **Nivel 2 (3 Subíndices** $\rightarrow$ **IMPE)**: media geométrica con pesos iguales ($1/3$ cada pilar):
     

     $$
     \text{IMPE}_{it} = \left(S^{\text{Prod}}_{it} \cdot S^{\text{Fin}}_{it} \cdot S^{\text{Tech}}_{it}\right)^{1/3}
     $$

     
     Esta regla impide que un país compense totalmente el colapso de un pilar con otro (compensación parcial), premiando el poder económico verdaderamente multidimensional.

## 4. Síntesis de Resultados Clave (Capítulo IV de la TEG)

* **Consistencia interna (Alfa de Cronbach)**: Tecnológica ($\alpha = 0.869$) y Financiera ($\alpha = 0.746$) superan el umbral OCDE ($\ge 0.70$). Productiva ($\alpha = 0.180$) refleja su naturaleza tridimensional (sofisticación/escala en F1, manufactura/FBCF en F2 y especialización primaria en F3).

* **Liderazgo mundial 2024 (`dep25_2l_pmm`)**: #1 Estados Unidos (`70.42`), #2 Suiza (`70.09`), #3 Japón (`69.20`), #4 Corea del Sur (`67.81`), #5 Singapur (`65.95`), #6 China (`63.56`), #7 Suecia (`61.75`), #8 Alemania (`61.49`), #9 Canadá (`61.12`), #10 Reino Unido (`59.74`).

* **Dinámica 1995–2024**: mayores ascensos en **India** (+20 puestos), **Corea del Sur** (+19, +25.7 pts) y **China** (+16, +20.6 pts). En América Latina lideran **Brasil** (#32, `45.85`) y **México** (#35, `43.25`), mientras **Uruguay** (+10 puestos) y **Costa Rica** (+8) registran el mayor dinamismo regional.

* **Robustez extrema (Paso 7 OCDE)**:

  * Entre los 8 escenarios de 3 dimensiones (`2l_pmm` vs. `rf_puro`, Min-Max vs. Z-score, Varimax vs. pesos iguales, geométrica vs. lineal): $\rho \in [0.9946, 0.9974]$ y cambio promedio $\bar{R}_S \in [0.96, 1.60]$ puestos.

  * Frente al **PCA Global de 20 variables** sin imponer dimensiones: $\rho = 0.9829$ ($\bar{R}_S = 2.93$ puestos).

  * **Leave-one-out (20 indicadores)**: $\rho \ge 0.9816$ en todos los casos (excluir `pord_exp_fuel` apenas mueve 1.79 puestos).

  * **Submuestra 2010–2023 (sin años con 100% NA estructural)**: $\rho = 0.99946$, $\bar{R}_S = 0.40$ puestos, cambio máximo de 2 puestos.

* **Descomposición y Clustering (Paso 8)**: Financiera (`40.2%` del impulso relativo en 2024) y Tecnológica (`34.5%`) explican casi tres cuartas partes de la diferenciación mundial; en **53 de 75 países (70.7%)** el pilar Financiero es el más débil. El clustering Ward identifica 4 clubes nítidos (14 Potencias Multidimensionales, 21 Avanzadas/Especializadas, 22 Emergentes/Intermedias y 18 en Desarrollo).

* **Validación externa (Paso 9)**: contra `log(PIB nominal)` alcanza $r = 0.754$ ($R^2 = 0.568$ en 1995–2024), dejando \~43% de poder cualitativo propio; contra `crtl_eci_rank` alcanza $\rho = -0.799$ (y $\rho = -0.770$ con `IMPE_sin_ECI`, descartando doble conteo).

## 5. Requisitos de Paquetes en R

