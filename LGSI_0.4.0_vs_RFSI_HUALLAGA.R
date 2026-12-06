# ==============================================================================
# COMPARACION LIMPIA: LGSI 0.4.0 vs RFSI (meteo::rfsi)
# prcp en Huallaga, mismos folds kNNDM, mismos predictores, mismo clamp a 0
# LGSI = LightGBM Spatial / Spatio-Temporal Interpolation
# ==============================================================================

# ------------------------------------------------------------------------------
# 0. PAQUETES
# ------------------------------------------------------------------------------
if (!requireNamespace("lgsi", quietly = TRUE) ||
    utils::packageVersion("lgsi") < "0.4.0") {
  stop("Se requiere lgsi >= 0.4.0. Corre primero el constructor/instalador de LGSI.",
       call. = FALSE)
}

paquetes_necesarios <- c(
  "sf", "dplyr", "terra", "lubridate", "meteo", "ggplot2", "tidyr"
)
for (pkg in paquetes_necesarios) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, quiet = TRUE)
  }
  suppressPackageStartupMessages(library(pkg, character.only = TRUE))
}

suppressPackageStartupMessages(library(lgsi))

# ------------------------------------------------------------------------------
# 1. PARAMETROS
# ------------------------------------------------------------------------------
EPSG_UTM         <- 32718L
N_TREES          <- 250L  # Iteraciones boosting LGSI y numero de arboles RFSI
N_OBS            <- 5L
K_FOLDS          <- 5L
UMBRAL_LLUVIA_MM <- 1.0
SEED             <- 42L

# LightGBM: parametros del motor LGSI.
LGSI_LEARNING_RATE <- 0.05
LGSI_MAX_DEPTH     <- 6L
LGSI_NUM_LEAVES    <- 31L
n_cores_detected <- parallel::detectCores(logical = TRUE)
if (is.na(n_cores_detected) || n_cores_detected < 1L) n_cores_detected <- 1L
LGSI_NUM_THREADS <- max(1L, n_cores_detected - 1L)

# Guardar resultados en una carpeta distinta para no sobrescribir los de XGSI.
dir_salida <- "D:/R/RFSI paper/BlockVC/Output/LGSI040_RFSI/"
dir_salida_folds <- "D:/R/RFSI paper/BlockVC/Output/XGSI040_PURO/"
dir_raster_5km <- "D:/R/RFSI paper/BlockVC/raster_7kmv2/"
path_region_shp <- "D:/R/RFSI paper/clima/clasif_clima_peru/region.shp"
archivo_datos <- "D:/S/Serbia1km/Interpolation/RFSI777_huallaga.csv"

# Se reutiliza el archivo de folds generado anteriormente para XGSI/RFSI.
# Los folds son independientes del algoritmo y no se vuelven a calcular aquí.
archivo_folds <- file.path(dir_salida_folds, "folds_kNNDM_XGSI_RFSI.csv")

for (p in c(archivo_datos, archivo_folds, path_region_shp)) {
  if (!file.exists(p)) stop("Falta archivo: ", p, call. = FALSE)
}
dir.create(dir_salida, recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------------------------
# 2. FUNCIONES DE METRICAS
# ------------------------------------------------------------------------------
calcular_metricas <- function(obs, sim, label, region = NULL) {
  idx <- complete.cases(obs, sim)
  obs <- as.numeric(obs[idx])
  sim <- as.numeric(sim[idx])
  if (length(obs) < 10L) return(NULL)

  rmse  <- sqrt(mean((obs - sim)^2))
  mae   <- mean(abs(obs - sim))
  r_cor <- suppressWarnings(stats::cor(obs, sim))
  r2    <- r_cor^2
  bias  <- if (sum(obs) != 0) (sum(sim) - sum(obs)) / sum(obs) * 100 else NA_real_
  alpha <- if (stats::sd(obs) > 0) stats::sd(sim) / stats::sd(obs) else NA_real_
  beta  <- if (mean(obs) != 0) mean(sim) / mean(obs) else NA_real_
  kge   <- if (all(is.finite(c(r_cor, alpha, beta)))) {
    1 - sqrt((r_cor - 1)^2 + (alpha - 1)^2 + (beta - 1)^2)
  } else NA_real_
  den_nse <- sum((obs - mean(obs))^2)
  nse <- if (den_nse > 0) 1 - sum((obs - sim)^2) / den_nse else NA_real_

  thr <- UMBRAL_LLUVIA_MM
  hits <- sum(obs >= thr & sim >= thr)
  fals <- sum(obs < thr & sim >= thr)
  miss <- sum(obs >= thr & sim < thr)
  cneg <- sum(obs < thr & sim < thr)
  pod <- if (hits + miss > 0) hits / (hits + miss) else NA_real_
  far <- if (hits + fals > 0) fals / (hits + fals) else NA_real_
  csi <- if (hits + fals + miss > 0) hits / (hits + fals + miss) else NA_real_
  acc <- (hits + cneg) / (hits + fals + miss + cneg)

  data.frame(
    Fold = label,
    Region = if (!is.null(region)) region else "ALL",
    N = length(obs), RMSE = rmse, MAE = mae, R2 = r2,
    KGE = kge, NSE = nse, BIAS_pct = bias,
    POD = pod, FAR = far, CSI = csi, ACC = acc,
    Negative_prediction_pct = mean(sim < 0) * 100,
    Rain_threshold_mm = thr
  )
}

metricas_por_region <- function(df, col_pred, label) {
  regs <- unique(as.character(df$Region))
  out <- lapply(regs, function(r) {
    sub <- df[df$Region == r, , drop = FALSE]
    calcular_metricas(
      sub$prcp, sub[[col_pred]],
      label = paste0(label, " | ", r), region = r
    )
  })
  glob <- calcular_metricas(
    df$prcp, df[[col_pred]],
    label = paste0(label, " | ALL"), region = NULL
  )
  do.call(rbind, c(out, list(glob)))
}

# ------------------------------------------------------------------------------
# 3. CARGAR DATOS Y FOLDS kNNDM
# ------------------------------------------------------------------------------
cat("[1/5] Cargando datos y folds...\n")
data_raw <- read.csv(archivo_datos, stringsAsFactors = FALSE)

for (v in intersect(
  c("prcp", "precland", "dem", "tmax", "tmin", "lon", "lat"),
  names(data_raw)
)) {
  data_raw[[v]] <- suppressWarnings(as.numeric(as.character(data_raw[[v]])))
}

zonas_clima <- sf::st_read(path_region_shp, quiet = TRUE) %>%
  sf::st_transform(EPSG_UTM)

data <- data_raw %>%
  dplyr::mutate(
    date = as.Date(time, format = "%m/%d/%Y"),
    doy = lubridate::yday(date),
    month = lubridate::month(date),
    year = lubridate::year(date),
    staid = sp.ID
  ) %>%
  dplyr::filter(
    !is.na(date), !is.na(staid),
    is.finite(prcp), is.finite(lon), is.finite(lat),
    is.finite(precland), is.finite(dem),
    is.finite(tmax), is.finite(tmin), prcp >= 0
  ) %>%
  dplyr::distinct()

if (!nrow(data)) stop("No quedan registros validos despues del filtrado.", call. = FALSE)

fecha_min <- min(data$date)
data <- data %>% dplyr::mutate(z = as.numeric(date - fecha_min))

data_sf <- sf::st_as_sf(data, coords = c("lon", "lat"), crs = 4326) %>%
  sf::st_transform(EPSG_UTM)
coords_utm <- sf::st_coordinates(data_sf)
data <- data %>% dplyr::mutate(
  x_utm = coords_utm[, "X"],
  y_utm = coords_utm[, "Y"]
)

data_sf_trabajo <- sf::st_as_sf(
  data, coords = c("x_utm", "y_utm"), crs = EPSG_UTM, remove = FALSE
)
data_con_zona <- sf::st_join(
  data_sf_trabajo, zonas_clima["Region"], join = sf::st_intersects
)
data <- data_con_zona %>%
  as.data.frame() %>%
  dplyr::select(-geometry) %>%
  dplyr::filter(!is.na(Region)) %>%
  dplyr::mutate(
    doy_sin = sin(2 * pi * doy / 365.25),
    doy_cos = cos(2 * pi * doy / 365.25)
  )

folds_ref <- read.csv(archivo_folds, stringsAsFactors = FALSE)
if (!all(c("staid", "fold_spatial") %in% names(folds_ref))) {
  stop("El archivo de folds debe contener las columnas staid y fold_spatial.", call. = FALSE)
}
if (anyDuplicated(folds_ref$staid)) {
  stop("El archivo de folds tiene mas de un fold por staid.", call. = FALSE)
}

data <- data %>%
  dplyr::left_join(
    folds_ref %>% dplyr::select(staid, fold_spatial),
    by = "staid"
  ) %>%
  dplyr::filter(
    !is.na(fold_spatial), fold_spatial >= 1, fold_spatial <= K_FOLDS
  )

cat(
  "  Filas utiles:", nrow(data),
  "| Estaciones:", dplyr::n_distinct(data$staid),
  "| Folds:", paste(sort(unique(data$fold_spatial)), collapse = ","), "\n"
)
print(table(data$Region, data$fold_spatial))

# ------------------------------------------------------------------------------
# 4. PREDICTORES (IDENTICOS PARA AMBOS MODELOS)
# ------------------------------------------------------------------------------
r_base <- terra::rast(file.path(
  dir_raster_5km,
  c(
    "dem_7km.tif", "dem_sd_7km.tif", "slope_7km.tif",
    "sin_7km.tif", "cos_7km.tif", "twi_7km.tif"
  )
))
names(r_base) <- c("demav", "demsd", "slope", "sin", "cos", "twi")

predictores_candidatos <- c(
  "precland", "tmax", "tmin", "swvl1",
  "demav", "demsd", "twi", "slope", "sin", "cos"
)
vars_posibles <- unique(c(names(r_base), c("precland", "tmax", "tmin")))
predictores_finales <- intersect(
  predictores_candidatos,
  intersect(names(data), vars_posibles)
)
predictores_finales <- unique(c(predictores_finales, "doy_sin", "doy_cos"))

if (!length(predictores_finales)) {
  stop("No se encontraron predictores comunes para los modelos.", call. = FALSE)
}

for (v in predictores_finales) {
  if (!is.numeric(data[[v]])) {
    data[[v]] <- suppressWarnings(as.numeric(as.character(data[[v]])))
  }
}

fm_modelo <- stats::as.formula(
  paste("prcp ~", paste(predictores_finales, collapse = " + "))
)
cat("  Formula:", deparse(fm_modelo), "\n")
cat("  Predictores:", paste(predictores_finales, collapse = ", "), "\n")

# ------------------------------------------------------------------------------
# 5. CV LOOP: LGSI Y RFSI LADO A LADO
# ------------------------------------------------------------------------------
cat("\n[2/5] Validacion cruzada (mismos folds, mismos predictores)...\n")
cat("  LGSI engine: LightGBM | rounds:", N_TREES,
    "| learning_rate:", LGSI_LEARNING_RATE,
    "| max_depth:", LGSI_MAX_DEPTH,
    "| num_leaves:", LGSI_NUM_LEAVES, "\n")

pred_list <- list()
res_lgsi_list <- list()
res_rfsi_list <- list()

for (f in seq_len(K_FOLDS)) {
  cat(sprintf("\n  === Fold %d/%d ===\n", f, K_FOLDS))
  train_cv <- data[data$fold_spatial != f, , drop = FALSE]
  test_cv <- data[data$fold_spatial == f, , drop = FALSE] %>%
    dplyr::filter(!is.na(prcp))

  if (!nrow(train_cv) || !nrow(test_cv)) {
    warning("Fold ", f, " vacio, se omite.", call. = FALSE)
    next
  }

  # ---- LGSI (LightGBM) ---------------------------------------------------
  cat("    LGSI (LightGBM)...\n")
  set.seed(SEED)
  mod_lgsi <- lgsi::lgsi(
    formula = fm_modelo,
    data = as.data.frame(train_cv),
    data.staid.x.y.z = c("staid", "x_utm", "y_utm", "z"),
    n.obs = N_OBS,
    nrounds = N_TREES,
    learning_rate = LGSI_LEARNING_RATE,
    max_depth = LGSI_MAX_DEPTH,
    num_leaves = LGSI_NUM_LEAVES,
    num_threads = LGSI_NUM_THREADS,
    seed = SEED,
    diff_vars = NULL,
    use_sectors = FALSE,
    time_features = FALSE,
    quantiles = NULL,
    verbose = TRUE
  )

  pred_lgsi <- stats::predict(
    object = mod_lgsi,
    newdata = as.data.frame(test_cv),
    newdata.staid.x.y.z = c("staid", "x_utm", "y_utm", "z"),
    observations = as.data.frame(train_cv),
    block.size = 5000L,
    clamp = NULL
  )
  test_cv$pred_lgsi_raw <- as.numeric(pred_lgsi$pred)
  test_cv$pred_lgsi <- pmax(0, test_cv$pred_lgsi_raw)

  # ---- RFSI (meteo) ------------------------------------------------------
  cat("    RFSI...\n")
  set.seed(SEED)
  mod_rfsi <- tryCatch(
    meteo::rfsi(
      formula = fm_modelo,
      data = as.data.frame(train_cv),
      data.staid.x.y.z = c("staid", "x_utm", "y_utm", "z"),
      n.obs = N_OBS,
      num.trees = N_TREES,
      seed = SEED
    ),
    error = function(e) {
      stop("RFSI fallo en fold ", f, ": ", conditionMessage(e), call. = FALSE)
    }
  )

  pred_rfsi <- meteo::pred.rfsi(
    mod_rfsi, as.data.frame(train_cv), "prcp",
    c("staid", "x_utm", "y_utm", "z"),
    newdata = as.data.frame(test_cv),
    newdata.staid.x.y.z = c("staid", "x_utm", "y_utm", "z")
  )
  test_cv$pred_rfsi_raw <- as.numeric(pred_rfsi$pred)
  test_cv$pred_rfsi <- pmax(0, test_cv$pred_rfsi_raw)

  # ---- Metricas por fold -------------------------------------------------
  res_lgsi_list[[as.character(f)]] <- metricas_por_region(
    test_cv, "pred_lgsi", paste0("Fold ", f)
  )
  res_rfsi_list[[as.character(f)]] <- metricas_por_region(
    test_cv, "pred_rfsi", paste0("Fold ", f)
  )

  # ---- Guardar predicciones ---------------------------------------------
  cols_keep <- c(
    "staid", "date", "Region", "fold_spatial", "x_utm", "y_utm", "prcp",
    "pred_lgsi_raw", "pred_lgsi", "pred_rfsi_raw", "pred_rfsi"
  )
  pred_list[[as.character(f)]] <- test_cv %>%
    dplyr::select(dplyr::all_of(cols_keep))

  rm(mod_lgsi, pred_lgsi, mod_rfsi, pred_rfsi)
  invisible(gc())
}

if (!length(pred_list)) {
  stop("No se genero ninguna prediccion: revise los folds y los datos.", call. = FALSE)
}

res_lgsi <- dplyr::bind_rows(res_lgsi_list) %>%
  dplyr::mutate(Model = "LGSI") %>%
  dplyr::select(Model, dplyr::everything())
res_rfsi <- dplyr::bind_rows(res_rfsi_list) %>%
  dplyr::mutate(Model = "RFSI") %>%
  dplyr::select(Model, dplyr::everything())
pred_tot <- dplyr::bind_rows(pred_list) %>%
  dplyr::arrange(fold_spatial, date, staid)

# ------------------------------------------------------------------------------
# 6. TABLAS COMPARATIVAS
# ------------------------------------------------------------------------------
cat("\n[3/5] Tablas comparativas...\n")

metricas_fold <- dplyr::bind_rows(res_lgsi, res_rfsi) %>%
  dplyr::arrange(Model, Fold, Region)
utils::write.csv(
  metricas_fold,
  file.path(dir_salida, "comparacion_metricas_por_fold_LGSI_RFSI.csv"),
  row.names = FALSE
)

cat("\n=== PROMEDIO SOBRE 5 FOLDS (Region == ALL) ===\n")
resumen_all <- metricas_fold %>%
  dplyr::filter(grepl("\\| ALL$", Fold)) %>%
  dplyr::group_by(Model) %>%
  dplyr::summarise(
    N = sum(N),
    RMSE = mean(RMSE, na.rm = TRUE),
    MAE = mean(MAE, na.rm = TRUE),
    R2 = mean(R2, na.rm = TRUE),
    KGE = mean(KGE, na.rm = TRUE),
    NSE = mean(NSE, na.rm = TRUE),
    BIAS_pct = mean(BIAS_pct, na.rm = TRUE),
    POD = mean(POD, na.rm = TRUE),
    FAR = mean(FAR, na.rm = TRUE),
    CSI = mean(CSI, na.rm = TRUE),
    ACC = mean(ACC, na.rm = TRUE),
    Neg_pred_pct = mean(Negative_prediction_pct, na.rm = TRUE),
    .groups = "drop"
  )
print(as.data.frame(resumen_all), digits = 4)
utils::write.csv(
  resumen_all,
  file.path(dir_salida, "comparacion_metricas_global_LGSI_RFSI.csv"),
  row.names = FALSE
)

resumen_region <- metricas_fold %>%
  dplyr::filter(!grepl("\\| ALL$", Fold)) %>%
  dplyr::group_by(Model, Region) %>%
  dplyr::summarise(
    N = sum(N),
    RMSE = mean(RMSE, na.rm = TRUE),
    MAE = mean(MAE, na.rm = TRUE),
    R2 = mean(R2, na.rm = TRUE),
    KGE = mean(KGE, na.rm = TRUE),
    NSE = mean(NSE, na.rm = TRUE),
    BIAS_pct = mean(BIAS_pct, na.rm = TRUE),
    .groups = "drop"
  )
cat("\n=== METRICAS POR REGION (promedio sobre folds) ===\n")
print(as.data.frame(resumen_region), digits = 4)
utils::write.csv(
  resumen_region,
  file.path(dir_salida, "comparacion_metricas_por_region_LGSI_RFSI.csv"),
  row.names = FALSE
)

# ------------------------------------------------------------------------------
# 7. DIAGNOSTICO POR GRUPO DE PRCP
# ------------------------------------------------------------------------------
cat("\n[4/5] Diagnostico por grupo de prcp...\n")
diag_grupo <- pred_tot %>%
  dplyr::mutate(
    grupo = cut(
      prcp, c(-Inf, 0, 1, 5, 20, Inf),
      labels = c("0", "(0,1]", "(1,5]", "(5,20]", ">20"),
      include.lowest = TRUE
    )
  ) %>%
  dplyr::group_by(grupo) %>%
  dplyr::summarise(
    n = dplyr::n(),
    obs_media = mean(prcp),
    lgsi_media = mean(pred_lgsi),
    rfsi_media = mean(pred_rfsi),
    lgsi_bias = mean(pred_lgsi - prcp),
    rfsi_bias = mean(pred_rfsi - prcp),
    lgsi_rmse = sqrt(mean((prcp - pred_lgsi)^2)),
    rfsi_rmse = sqrt(mean((prcp - pred_rfsi)^2)),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    lgsi_bias_pct = 100 * (lgsi_media - obs_media) /
      ifelse(obs_media > 0, obs_media, NA_real_),
    rfsi_bias_pct = 100 * (rfsi_media - obs_media) /
      ifelse(obs_media > 0, obs_media, NA_real_)
  )
cat("\n=== SESGO POR GRUPO DE PRCP OBSERVADA ===\n")
print(as.data.frame(diag_grupo), digits = 3)
utils::write.csv(
  diag_grupo,
  file.path(dir_salida, "comparacion_diagnostico_por_grupo_LGSI_RFSI.csv"),
  row.names = FALSE
)

utils::write.csv(
  pred_tot,
  file.path(dir_salida, "comparacion_predicciones_LGSI_RFSI.csv"),
  row.names = FALSE
)

# ------------------------------------------------------------------------------
# 8. GRAFICO RESUMEN
# ------------------------------------------------------------------------------
cat("\n[5/5] Grafico resumen...\n")
p <- diag_grupo %>%
  dplyr::select(grupo, obs_media, lgsi_media, rfsi_media) %>%
  tidyr::pivot_longer(-grupo) %>%
  ggplot2::ggplot(ggplot2::aes(x = grupo, y = value, fill = name)) +
  ggplot2::geom_col(position = "dodge") +
  ggplot2::labs(
    x = "Grupo de prcp observada (mm)",
    y = "Media (mm)",
    title = "Regresion a la media: LGSI vs RFSI",
    fill = "Serie"
  ) +
  ggplot2::scale_fill_manual(values = c(
    obs_media = "grey30",
    lgsi_media = "#1f77b4",
    rfsi_media = "#ff7f0e"
  )) +
  ggplot2::theme_minimal()

ggplot2::ggsave(
  file.path(dir_salida, "comparacion_por_grupo_LGSI_RFSI.png"),
  p, width = 8, height = 5, dpi = 150
)

cat("\n=== LISTO ===\n")
cat("Archivos guardados en:", dir_salida, "\n")
cat(" - comparacion_metricas_por_fold_LGSI_RFSI.csv\n")
cat(" - comparacion_metricas_global_LGSI_RFSI.csv\n")
cat(" - comparacion_metricas_por_region_LGSI_RFSI.csv\n")
cat(" - comparacion_diagnostico_por_grupo_LGSI_RFSI.csv\n")
cat(" - comparacion_predicciones_LGSI_RFSI.csv\n")
cat(" - comparacion_por_grupo_LGSI_RFSI.png\n")



























# ==============================================================================
# ABLACION: LGSI base vs LGSI extendido (diff_vars + sectores) vs RFSI
# Reutiliza LGSI base y RFSI si ya existen, o los calcula en los mismos folds
# ==============================================================================

# ---- 0. PAQUETES -------------------------------------------------------------
if (!requireNamespace("lgsi", quietly = TRUE) ||
    utils::packageVersion("lgsi") < "0.4.0") {
  stop("Se requiere lgsi >= 0.4.0.", call. = FALSE)
}

paquetes_necesarios <- c(
  "sf", "dplyr", "terra", "lubridate", "meteo", "lightgbm",
  "ggplot2", "tidyr"
)
for (pkg in paquetes_necesarios) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, quiet = TRUE)
  }
  suppressPackageStartupMessages(library(pkg, character.only = TRUE))
}
suppressPackageStartupMessages(library(lgsi))

# ---- 1. PARAMETROS (identicos a la comparacion LGSI vs RFSI) ---------------
EPSG_UTM         <- 32718L
N_TREES          <- 250L
N_OBS            <- 5L
K_FOLDS          <- 5L
UMBRAL_LLUVIA_MM <- 1.0
SEED             <- 42L

LGSI_LEARNING_RATE <- 0.05
LGSI_MAX_DEPTH     <- 6L
LGSI_NUM_LEAVES    <- 31L
n_cores_detected <- parallel::detectCores(logical = TRUE)
if (is.na(n_cores_detected) || n_cores_detected < 1L) n_cores_detected <- 1L
LGSI_NUM_THREADS <- max(1L, n_cores_detected - 1L)

dir_salida       <- "D:/R/RFSI paper/BlockVC/Output/LGSI040_RFSI/"
dir_salida_folds <- "D:/R/RFSI paper/BlockVC/Output/XGSI040_PURO/"
dir_raster_5km   <- "D:/R/RFSI paper/BlockVC/raster_7kmv2/"
path_region_shp  <- "D:/R/RFSI paper/clima/clasif_clima_peru/region.shp"
archivo_datos    <- "D:/S/Serbia1km/Interpolation/RFSI777_huallaga.csv"
archivo_folds    <- file.path(dir_salida_folds, "folds_kNNDM_XGSI_RFSI.csv")

# Si ya guardaste un CSV previo de predicciones LGSI+RFSI, pon su ruta aqui
# Si no existe, el script calculara LGSI_base y RFSI en los 5 folds.
archivo_preds_prev <- file.path(dir_salida, "comparacion_predicciones_LGSI_y_RFSI.csv")

for (p in c(archivo_datos, archivo_folds, path_region_shp)) {
  if (!file.exists(p)) stop("Falta archivo: ", p, call. = FALSE)
}
dir.create(dir_salida, recursive = TRUE, showWarnings = FALSE)

# ---- 2. FUNCIONES DE METRICAS ----------------------------------------------
calcular_metricas <- function(obs, sim, label, region = NULL) {
  idx <- complete.cases(obs, sim)
  obs <- as.numeric(obs[idx])
  sim <- as.numeric(sim[idx])
  if (length(obs) < 10L) return(NULL)
  
  rmse  <- sqrt(mean((obs - sim)^2))
  mae   <- mean(abs(obs - sim))
  r_cor <- suppressWarnings(stats::cor(obs, sim))
  r2    <- r_cor^2
  bias  <- if (sum(obs) != 0) (sum(sim) - sum(obs)) / sum(obs) * 100 else NA_real_
  alpha <- if (stats::sd(obs) > 0) stats::sd(sim) / stats::sd(obs) else NA_real_
  beta  <- if (mean(obs) != 0) mean(sim) / mean(obs) else NA_real_
  kge   <- if (all(is.finite(c(r_cor, alpha, beta)))) {
    1 - sqrt((r_cor - 1)^2 + (alpha - 1)^2 + (beta - 1)^2)
  } else NA_real_
  den_nse <- sum((obs - mean(obs))^2)
  nse <- if (den_nse > 0) 1 - sum((obs - sim)^2) / den_nse else NA_real_
  
  thr  <- UMBRAL_LLUVIA_MM
  hits <- sum(obs >= thr & sim >= thr)
  fals <- sum(obs < thr & sim >= thr)
  miss <- sum(obs >= thr & sim < thr)
  cneg <- sum(obs < thr & sim < thr)
  pod  <- if (hits + miss > 0) hits / (hits + miss) else NA_real_
  far  <- if (hits + fals > 0) fals / (hits + fals) else NA_real_
  csi  <- if (hits + fals + miss > 0) hits / (hits + fals + miss) else NA_real_
  acc  <- (hits + cneg) / (hits + fals + miss + cneg)
  
  data.frame(
    Fold = label,
    Region = if (!is.null(region)) region else "ALL",
    N = length(obs), RMSE = rmse, MAE = mae, R2 = r2,
    KGE = kge, NSE = nse, BIAS_pct = bias,
    POD = pod, FAR = far, CSI = csi, ACC = acc,
    Negative_prediction_pct = mean(sim < 0) * 100,
    stringsAsFactors = FALSE
  )
}

metricas_por_region <- function(df, col_pred, label) {
  regs <- unique(as.character(df$Region))
  out <- lapply(regs, function(r) {
    sub <- df[df$Region == r, , drop = FALSE]
    calcular_metricas(
      sub$prcp, sub[[col_pred]],
      label = paste0(label, " | ", r), region = r
    )
  })
  glob <- calcular_metricas(
    df$prcp, df[[col_pred]],
    label = paste0(label, " | ALL"), region = NULL
  )
  do.call(rbind, c(out, list(glob)))
}

# ---- 3. RECONSTRUIR DATA Y PREDICTORES ---------------------------------------
cat("[1/4] Reconstruyendo datos y predictores...\n")
data_raw <- read.csv(archivo_datos, stringsAsFactors = FALSE)
for (v in intersect(
  c("prcp", "precland", "dem", "tmax", "tmin", "lon", "lat"),
  names(data_raw)
)) {
  data_raw[[v]] <- suppressWarnings(as.numeric(as.character(data_raw[[v]])))
}

zonas_clima <- sf::st_read(path_region_shp, quiet = TRUE) %>%
  sf::st_transform(EPSG_UTM)

data <- data_raw %>%
  dplyr::mutate(
    date  = as.Date(time, format = "%m/%d/%Y"),
    doy   = lubridate::yday(date),
    month = lubridate::month(date),
    year  = lubridate::year(date),
    staid = sp.ID
  ) %>%
  dplyr::filter(
    !is.na(date), !is.na(staid),
    is.finite(prcp), is.finite(lon), is.finite(lat),
    is.finite(precland), is.finite(dem),
    is.finite(tmax), is.finite(tmin), prcp >= 0
  ) %>%
  dplyr::distinct()

fecha_min <- min(data$date)
data <- data %>% dplyr::mutate(z = as.numeric(date - fecha_min))

data_sf <- sf::st_as_sf(data, coords = c("lon", "lat"), crs = 4326) %>%
  sf::st_transform(EPSG_UTM)
coords_utm <- sf::st_coordinates(data_sf)
data <- data %>% dplyr::mutate(x_utm = coords_utm[, "X"], y_utm = coords_utm[, "Y"])

data_sf_trabajo <- sf::st_as_sf(
  data, coords = c("x_utm", "y_utm"), crs = EPSG_UTM, remove = FALSE
)
data_con_zona <- sf::st_join(
  data_sf_trabajo, zonas_clima["Region"], join = sf::st_intersects
)
data <- data_con_zona %>%
  as.data.frame() %>%
  dplyr::select(-geometry) %>%
  dplyr::filter(!is.na(Region)) %>%
  dplyr::mutate(
    doy_sin = sin(2 * pi * doy / 365.25),
    doy_cos = cos(2 * pi * doy / 365.25)
  )

folds_ref <- read.csv(archivo_folds, stringsAsFactors = FALSE)
data <- data %>%
  dplyr::left_join(
    folds_ref %>% dplyr::select(staid, fold_spatial),
    by = "staid"
  ) %>%
  dplyr::filter(!is.na(fold_spatial), fold_spatial >= 1, fold_spatial <= K_FOLDS)

r_base <- terra::rast(file.path(
  dir_raster_5km,
  c(
    "dem_7km.tif", "dem_sd_7km.tif", "slope_7km.tif",
    "sin_7km.tif", "cos_7km.tif", "twi_7km.tif"
  )
))
names(r_base) <- c("demav", "demsd", "slope", "sin", "cos", "twi")

predictores_candidatos <- c(
  "precland", "tmax", "tmin", "swvl1",
  "demav", "demsd", "twi", "slope", "sin", "cos"
)
vars_posibles <- unique(c(names(r_base), c("precland", "tmax", "tmin")))
predictores_finales <- intersect(
  predictores_candidatos,
  intersect(names(data), vars_posibles)
)
predictores_finales <- unique(c(predictores_finales, "doy_sin", "doy_cos"))

for (v in predictores_finales) {
  if (!is.numeric(data[[v]])) {
    data[[v]] <- suppressWarnings(as.numeric(as.character(data[[v]])))
  }
}

fm_modelo <- stats::as.formula(
  paste("prcp ~", paste(predictores_finales, collapse = " + "))
)
diff_vars_ext <- intersect(c("demav", "demsd", "slope", "twi"), predictores_finales)
cat("  Formula:", deparse(fm_modelo), "\n")
cat("  diff_vars:", paste(diff_vars_ext, collapse = ", "), "\n")

# Helper para entrenar LGSI con configuracion base o extendida
ajustar_lgsi <- function(train_df, test_df, diff_v, use_sec, seed = SEED) {
  set.seed(seed)
  mod <- lgsi::lgsi(
    formula = fm_modelo,
    data = as.data.frame(train_df),
    data.staid.x.y.z = c("staid", "x_utm", "y_utm", "z"),
    n.obs = N_OBS,
    nrounds = N_TREES,
    learning_rate = LGSI_LEARNING_RATE,
    max_depth = LGSI_MAX_DEPTH,
    num_leaves = LGSI_NUM_LEAVES,
    num_threads = LGSI_NUM_THREADS,
    seed = seed,
    diff_vars = diff_v,
    use_sectors = isTRUE(use_sec),
    sector_method = "cardinal",
    sector_n = 1L,
    density_k = 5L,
    time_features = FALSE,
    quantiles = NULL,
    verbose = FALSE
  )
  pred <- stats::predict(
    object = mod,
    newdata = as.data.frame(test_df),
    newdata.staid.x.y.z = c("staid", "x_utm", "y_utm", "z"),
    observations = as.data.frame(train_df),
    block.size = 5000L,
    clamp = NULL
  )
  list(
    model = mod,
    pred_raw = as.numeric(pred$pred),
    pred_clamped = pmax(0, as.numeric(pred$pred))
  )
}

# ---- 4. BASELINE (RFSI + LGSI BASE) Y LGSI EXTENDIDO ------------------------
cat("[2/4] Obteniendo baseline (RFSI + LGSI base) y entrenando LGSI extendido...\n")

usar_previo <- file.exists(archivo_preds_prev)
if (usar_previo) {
  pred_base_df <- read.csv(archivo_preds_prev, stringsAsFactors = FALSE) %>%
    dplyr::mutate(
      date = as.Date(date),
      staid = as.character(staid),
      fold_spatial = as.integer(fold_spatial)
    )
  necesarias <- c("staid", "date", "Region", "fold_spatial", "prcp", "pred_rfsi", "pred_lgsi")
  if (!all(necesarias %in% names(pred_base_df))) {
    usar_previo <- FALSE
  }
}

pred_ext_list  <- list()
pred_base_list <- list()
imp_list       <- list()

for (f in seq_len(K_FOLDS)) {
  cat(sprintf("\n  Fold %d/%d\n", f, K_FOLDS))
  train_cv <- data[data$fold_spatial != f, , drop = FALSE]
  test_cv  <- data[data$fold_spatial == f, , drop = FALSE] %>%
    dplyr::filter(!is.na(prcp))
  if (!nrow(train_cv) || !nrow(test_cv)) next
  
  # Si no hay CSV previo, calcular LGSI base y RFSI en el mismo fold
  if (!usar_previo) {
    res_b <- ajustar_lgsi(train_cv, test_cv, diff_v = NULL, use_sec = FALSE, seed = SEED)
    
    set.seed(SEED)
    mod_rfsi <- meteo::rfsi(
      formula = fm_modelo,
      data = as.data.frame(train_cv),
      data.staid.x.y.z = c("staid", "x_utm", "y_utm", "z"),
      n.obs = N_OBS,
      num.trees = N_TREES,
      seed = SEED
    )
    pred_rfsi <- meteo::pred.rfsi(
      mod_rfsi, as.data.frame(train_cv), "prcp",
      c("staid", "x_utm", "y_utm", "z"),
      newdata = as.data.frame(test_cv),
      newdata.staid.x.y.z = c("staid", "x_utm", "y_utm", "z")
    )
    
    pred_base_list[[as.character(f)]] <- test_cv %>%
      dplyr::mutate(
        pred_lgsi_raw = res_b$pred_raw,
        pred_lgsi     = res_b$pred_clamped,
        pred_rfsi_raw = as.numeric(pred_rfsi$pred),
        pred_rfsi     = pmax(0, as.numeric(pred_rfsi$pred))
      ) %>%
      dplyr::select(
        staid, date, Region, fold_spatial, prcp,
        pred_lgsi_raw, pred_lgsi, pred_rfsi_raw, pred_rfsi
      )
    rm(res_b, mod_rfsi, pred_rfsi)
  }
  
  # LGSI extendido (diff_vars + sectores)
  res_ext <- ajustar_lgsi(
    train_cv, test_cv,
    diff_v = if (length(diff_vars_ext)) diff_vars_ext else NULL,
    use_sec = TRUE,
    seed = SEED
  )
  
  # Importancia LightGBM
  booster_obj <- if (!is.null(res_ext$model$model)) res_ext$model$model else res_ext$model
  imp_fold <- tryCatch(
    lightgbm::lgb.importance(booster_obj),
    error = function(e) NULL
  )
  if (!is.null(imp_fold) && nrow(imp_fold) > 0L) {
    imp_fold$fold <- f
    imp_list[[as.character(f)]] <- imp_fold
  }
  
  pred_ext_list[[as.character(f)]] <- test_cv %>%
    dplyr::mutate(
      pred_lgsi_ext_raw = res_ext$pred_raw,
      pred_lgsi_ext     = res_ext$pred_clamped
    ) %>%
    dplyr::select(staid, date, fold_spatial, pred_lgsi_ext_raw, pred_lgsi_ext)
  
  rm(res_ext, booster_obj)
  invisible(gc())
}

if (!usar_previo) {
  pred_base_df <- dplyr::bind_rows(pred_base_list) %>%
    dplyr::mutate(
      date = as.Date(date),
      staid = as.character(staid),
      fold_spatial = as.integer(fold_spatial)
    )
}

pred_ext_tot <- dplyr::bind_rows(pred_ext_list) %>%
  dplyr::mutate(
    date = as.Date(date),
    staid = as.character(staid),
    fold_spatial = as.integer(fold_spatial)
  )

# ---- 5. IMPORTANCIA PROMEDIO EN 5 FOLDS --------------------------------------
if (length(imp_list) > 0L) {
  imp_tot <- dplyr::bind_rows(imp_list)
  col_gain <- intersect(c("Gain", "gain", "TotalGain"), names(imp_tot))[1]
  col_cov  <- intersect(c("Cover", "cover", "TotalCover"), names(imp_tot))[1]
  col_freq <- intersect(c("Frequency", "frequency", "Split"), names(imp_tot))[1]
  
  imp_mean <- imp_tot %>%
    dplyr::group_by(Feature) %>%
    dplyr::summarise(
      Gain_mean = if (!is.na(col_gain)) mean(.data[[col_gain]], na.rm = TRUE) else NA_real_,
      Cover_mean = if (!is.na(col_cov)) mean(.data[[col_cov]], na.rm = TRUE) else NA_real_,
      Freq_mean = if (!is.na(col_freq)) mean(.data[[col_freq]], na.rm = TRUE) else NA_real_,
      .groups = "drop"
    ) %>%
    dplyr::arrange(dplyr::desc(Gain_mean))
  
  utils::write.csv(
    imp_mean,
    file.path(dir_salida, "ablacion_importancia_LGSI_ext.csv"),
    row.names = FALSE
  )
} else {
  imp_mean <- data.frame(Feature = character(0), Gain_mean = numeric(0))
}

# ---- 6. CONSOLIDAR Y CALCULAR METRICAS (3 MODELOS) -------------------------
cat("\n[3/4] Consolidando metricas de los 3 modelos...\n")
comp <- pred_base_df %>%
  dplyr::left_join(pred_ext_tot, by = c("staid", "date", "fold_spatial"))

res_3m <- dplyr::bind_rows(
  metricas_por_region(comp, "pred_rfsi",     "RFSI")      %>% dplyr::mutate(Model = "RFSI"),
  metricas_por_region(comp, "pred_lgsi",     "LGSI_base") %>% dplyr::mutate(Model = "LGSI_base"),
  metricas_por_region(comp, "pred_lgsi_ext", "LGSI_ext")  %>% dplyr::mutate(Model = "LGSI_ext")
) %>%
  dplyr::select(Model, dplyr::everything())

utils::write.csv(
  res_3m,
  file.path(dir_salida, "ablacion_metricas_3modelos_LGSI_por_fold.csv"),
  row.names = FALSE
)

cat("\n=== PROMEDIO 5 FOLDS (Region == ALL) ===\n")
resumen_3m <- res_3m %>%
  dplyr::filter(grepl("\\| ALL$", Fold)) %>%
  dplyr::group_by(Model) %>%
  dplyr::summarise(
    N = sum(N), RMSE = mean(RMSE, na.rm = TRUE), MAE = mean(MAE, na.rm = TRUE),
    R2 = mean(R2, na.rm = TRUE), KGE = mean(KGE, na.rm = TRUE),
    NSE = mean(NSE, na.rm = TRUE), BIAS_pct = mean(BIAS_pct, na.rm = TRUE),
    POD = mean(POD, na.rm = TRUE), FAR = mean(FAR, na.rm = TRUE),
    CSI = mean(CSI, na.rm = TRUE), ACC = mean(ACC, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::arrange(Model)
print(as.data.frame(resumen_3m), digits = 4)
utils::write.csv(
  resumen_3m,
  file.path(dir_salida, "ablacion_metricas_3modelos_LGSI_global.csv"),
  row.names = FALSE
)

cat("\n=== METRICAS POR REGION ===\n")
resumen_3m_reg <- res_3m %>%
  dplyr::filter(!grepl("\\| ALL$", Fold)) %>%
  dplyr::group_by(Model, Region) %>%
  dplyr::summarise(
    N = sum(N), RMSE = mean(RMSE, na.rm = TRUE), MAE = mean(MAE, na.rm = TRUE),
    R2 = mean(R2, na.rm = TRUE), KGE = mean(KGE, na.rm = TRUE),
    NSE = mean(NSE, na.rm = TRUE), BIAS_pct = mean(BIAS_pct, na.rm = TRUE),
    .groups = "drop"
  )
print(as.data.frame(resumen_3m_reg), digits = 4)
utils::write.csv(
  resumen_3m_reg,
  file.path(dir_salida, "ablacion_metricas_3modelos_LGSI_region.csv"),
  row.names = FALSE
)

# ---- 7. DIAGNOSTICO POR GRUPO DE PRCP --------------------------------------
diag_3m <- comp %>%
  dplyr::mutate(
    grupo = cut(
      prcp, c(-Inf, 0, 1, 5, 20, Inf),
      labels = c("0", "(0,1]", "(1,5]", "(5,20]", ">20"),
      include.lowest = TRUE
    )
  ) %>%
  dplyr::group_by(grupo) %>%
  dplyr::summarise(
    n = dplyr::n(),
    obs = mean(prcp),
    rfsi = mean(pred_rfsi),
    lgsi = mean(pred_lgsi),
    lgsi_ext = mean(pred_lgsi_ext),
    bias_rfsi = mean(pred_rfsi - prcp),
    bias_lgsi = mean(pred_lgsi - prcp),
    bias_lgsi_ext = mean(pred_lgsi_ext - prcp),
    rmse_rfsi = sqrt(mean((prcp - pred_rfsi)^2)),
    rmse_lgsi = sqrt(mean((prcp - pred_lgsi)^2)),
    rmse_lgsi_ext = sqrt(mean((prcp - pred_lgsi_ext)^2)),
    .groups = "drop"
  )
cat("\n=== DIAGNOSTICO POR GRUPO (3 MODELOS LGSI) ===\n")
print(as.data.frame(diag_3m), digits = 3)
utils::write.csv(
  diag_3m,
  file.path(dir_salida, "ablacion_diagnostico_3modelos_LGSI.csv"),
  row.names = FALSE
)

# ---- 8. GRAFICOS COMPARATIVOS ------------------------------------------------
cat("\n[4/4] Generando graficos...\n")
p <- diag_3m %>%
  dplyr::select(grupo, obs, rfsi, lgsi, lgsi_ext) %>%
  tidyr::pivot_longer(-grupo) %>%
  ggplot2::ggplot(ggplot2::aes(x = grupo, y = value, fill = name)) +
  ggplot2::geom_col(position = "dodge") +
  ggplot2::labs(
    x = "Grupo de prcp observada (mm)", y = "Media (mm)",
    title = "Ablacion: RFSI vs LGSI base vs LGSI extendido",
    fill = "Modelo"
  ) +
  ggplot2::scale_fill_manual(values = c(
    obs = "grey30", rfsi = "#ff7f0e", lgsi = "#1f77b4", lgsi_ext = "#2ca02c"
  )) +
  ggplot2::theme_minimal()
ggplot2::ggsave(
  file.path(dir_salida, "ablacion_por_grupo_LGSI.png"),
  p, width = 9, height = 5, dpi = 150
)

if (nrow(imp_mean) > 0L) {
  p_imp <- imp_mean %>%
    head(25) %>%
    ggplot2::ggplot(ggplot2::aes(x = reorder(Feature, Gain_mean), y = Gain_mean)) +
    ggplot2::geom_col(fill = "#2ca02c") +
    ggplot2::coord_flip() +
    ggplot2::labs(
      x = NULL, y = "Gain medio (5 folds)",
      title = "Importancia de variables - LGSI extendido"
    ) +
    ggplot2::theme_minimal()
  ggplot2::ggsave(
    file.path(dir_salida, "ablacion_importancia_LGSI.png"),
    p_imp, width = 8, height = 7, dpi = 150
  )
}


















































# ==============================================================================
# LGSI 0.4.0 PURO - ENTRENAMIENTO FINAL Y MAPEO DIARIO A NetCDF
# SIN VALIDACION CRUZADA | CON NetCDF ANUAL | LIGHTGBM
# ==============================================================================
# Objetivo:
#   1) Preparar observaciones y predictores de la cuenca Huallaga.
#   2) Ajustar un unico modelo LGSI 0.4.0 con todas las estaciones disponibles.
#   3) Guardar el modelo final y la importancia de variables.
#   4) Predecir la grilla diariamente con los rasters dinamicos.
#   5) Crear un NetCDF por ano, compatible con QGIS y herramientas CF.
#
# No se crean folds kNNDM ni se ejecuta validacion cruzada.
# No se aplica CASgammaPC-R, gamma, p99, umbrales, clamp ni otro postproceso.
# Las predicciones negativas, si aparecen, se conservan tal cual.
#
# NOTA METODOLOGICA:
#   Al entrenar con todo el dataset no se obtiene una estimacion independiente
#   del error predictivo. Las predicciones sobre las estaciones de entrenamiento
#   son diagnosticos de ajuste, no validacion ni evidencia de generalizacion.
# ==============================================================================

# ------------------------------------------------------------------------------
# 0. VERIFICACION DE LGSI 0.4.0 Y PAQUETES
# ------------------------------------------------------------------------------
if (!requireNamespace("lgsi", quietly = TRUE) ||
    utils::packageVersion("lgsi") < "0.4.0") {
  stop(
    "Se requiere lgsi >= 0.4.0. Ejecuta primero el constructor/instalador LGSI 0.4.0.",
    call. = FALSE
  )
}

if (!requireNamespace("lightgbm", quietly = TRUE) ||
    utils::packageVersion("lightgbm") < "4.0.0") {
  stop("LGSI 0.4.0 requiere lightgbm >= 4.0.0.", call. = FALSE)
}

paquetes_necesarios <- c("sf", "dplyr", "terra", "lubridate", "ncdf4")
for (pkg in paquetes_necesarios) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, quiet = TRUE)
  }
  suppressPackageStartupMessages(library(pkg, character.only = TRUE))
}
suppressPackageStartupMessages(library(lgsi))

# Verificar que el paquete instalado realmente expone la interfaz LGSI.
formals_lgsi <- names(formals(lgsi::lgsi))
args_requeridos <- c(
  "diff_vars", "use_sectors", "sector_method", "sector_n", "density_k",
  "time_features", "time_feature_col", "time_scale", "quantiles"
)
args_faltantes <- setdiff(args_requeridos, formals_lgsi)
if (length(args_faltantes)) {
  stop(
    "La interfaz instalada de LGSI no corresponde a 0.4.0. Faltan: ",
    paste(args_faltantes, collapse = ", "), call. = FALSE
  )
}

# ------------------------------------------------------------------------------
# 1. PARAMETROS Y RUTAS
# ------------------------------------------------------------------------------
EPSG_UTM <- 32718L

# LightGBM
N_TREES <- 250L
LGSI_LEARNING_RATE <- 0.05
LGSI_MAX_DEPTH <- 6L
LGSI_NUM_LEAVES <- 31L
LGSI_MAX_BIN <- 255L
cores_detectados <- parallel::detectCores(logical = TRUE)
if (is.na(cores_detectados) || cores_detectados < 1L) cores_detectados <- 1L
LGSI_NUM_THREADS <- max(1L, cores_detectados - 1L)

# LGSI: numero de observaciones vecinas y modulos v0.4.0
N_OBS_LGSI <- 5L
DIFF_VARS_CANDIDATAS <- c("demav", "demsd", "slope", "twi")
LGSI_USE_SECTORS <- TRUE
LGSI_SECTOR_METHOD <- "cardinal"  # "quadrant" o "cardinal"
LGSI_SECTOR_N <- 1L
LGSI_DENSITY_K <- 5L
LGSI_TIME_FEATURES <- TRUE
LGSI_TIME_COLUMN <- "date"
LGSI_TIME_SCALE <- "doy"          # "doy" o "month"
LGSI_QUANTILES <- NULL             # Comparacion puntual; alternativa: c(0.10, 0.50, 0.90)

# Mapeo: TRUE predice diariamente y crea un NetCDF anual.
# FALSE solo ajusta y guarda el modelo LGSI.
GENERAR_NETCDF <- TRUE
ANIOS_PROCESAR <- 2000:2001
FECHA_INICIO_RASTER <- as.Date("2000-01-01")

PAIS <- "Peru"
INSTITUCION <- "Your Institution"

dir_datos <- "D:/S/Serbia1km/Interpolation/"
dir_salida <- "D:/R/RFSI paper/BlockVC/Output/LGSI040_PURO_NETCDF_SIN_CV/"
dir_raster_5km <- "D:/R/RFSI paper/BlockVC/raster_7kmv2/"
path_region_shp <- "D:/R/RFSI paper/clima/clasif_clima_peru/region.shp"
archivo_datos <- file.path(dir_datos, "RFSI777_huallaga.csv")

# Los rasters dinamicos se usan solo si GENERAR_NETCDF = TRUE.
rutas_base <- file.path(
  dir_raster_5km,
  c("dem_7km.tif", "dem_sd_7km.tif", "slope_7km.tif",
    "sin_7km.tif", "cos_7km.tif", "twi_7km.tif")
)
rutas_dinamicas <- file.path(
  dir_raster_5km,
  c("preclands18.tif", "tmaxs18.tif", "tmins18.tif")
)

if (!file.exists(archivo_datos)) {
  stop("No existe el archivo de datos: ", archivo_datos, call. = FALSE)
}
if (!file.exists(path_region_shp)) {
  stop("No existe el shapefile regional: ", path_region_shp, call. = FALSE)
}
if (any(!file.exists(rutas_base))) {
  stop("Faltan rasters estaticos: ",
       paste(rutas_base[!file.exists(rutas_base)], collapse = ", "),
       call. = FALSE)
}
if (isTRUE(GENERAR_NETCDF) && any(!file.exists(rutas_dinamicas))) {
  stop("Faltan rasters dinamicos: ",
       paste(rutas_dinamicas[!file.exists(rutas_dinamicas)], collapse = ", "),
       call. = FALSE)
}

dir.create(dir_salida, recursive = TRUE, showWarnings = FALSE)
options(warn = 1, stringsAsFactors = FALSE)

# ------------------------------------------------------------------------------
# 2. FUNCIONES AUXILIARES
# ------------------------------------------------------------------------------
.extraer_valores_xy <- function(r, xy) {
  ex <- terra::extract(r, xy)
  if ("ID" %in% names(ex)) ex$ID <- NULL
  as.data.frame(ex)
}

.rasterizar_grilla <- function(plantilla, tabla, valores, nombre_capa) {
  r <- terra::rast(plantilla)
  terra::values(r) <- NA_real_
  xy <- as.matrix(tabla[, c("x", "y"), drop = FALSE])
  celdas <- terra::cellFromXY(r, xy)
  valores <- as.numeric(valores)
  ok <- !is.na(celdas) & is.finite(valores)
  if (any(ok)) r[celdas[ok]] <- valores[ok]
  names(r) <- nombre_capa
  r
}

.extraer_pred_central <- function(pred_obj) {
  if (is.data.frame(pred_obj) && "pred" %in% names(pred_obj)) {
    return(as.numeric(pred_obj$pred))
  }
  if (is.data.frame(pred_obj) && "pred_p50" %in% names(pred_obj)) {
    return(as.numeric(pred_obj$pred_p50))
  }
  stop("predict.lgsi no devolvio la columna 'pred' ni 'pred_p50'.", call. = FALSE)
}

.extraer_pred_cuantil <- function(pred_obj, nombre) {
  if (!is.data.frame(pred_obj) || !nombre %in% names(pred_obj)) {
    stop("predict.lgsi no devolvio la columna '", nombre, "'.", call. = FALSE)
  }
  as.numeric(pred_obj[[nombre]])
}

# ------------------------------------------------------------------------------
# 3. CARGA DE RASTERS ESTATICOS Y DATOS OBSERVADOS
# ------------------------------------------------------------------------------
cat("\n[1/5] Cargando rasters estaticos y observaciones...\n")
r_base <- terra::rast(rutas_base)
names(r_base) <- c("demav", "demsd", "slope", "sin", "cos", "twi")

# Revisa que el raster base use el CRS UTM esperado.
crs_raster <- terra::crs(r_base)
if (is.na(crs_raster) || !nzchar(crs_raster)) {
  stop("El raster estatico no tiene CRS definido.", call. = FALSE)
}

# Cargar observaciones.
data_raw <- read.csv(archivo_datos, stringsAsFactors = FALSE)
columnas_obligatorias <- c(
  "time", "sp.ID", "prcp", "precland", "dem", "tmax", "tmin", "lon", "lat"
)
columnas_faltantes <- setdiff(columnas_obligatorias, names(data_raw))
if (length(columnas_faltantes)) {
  stop("Faltan columnas en el CSV: ",
       paste(columnas_faltantes, collapse = ", "), call. = FALSE)
}

columnas_numericas <- c("prcp", "precland", "dem", "tmax", "tmin", "lon", "lat")
for (v in intersect(columnas_numericas, names(data_raw))) {
  data_raw[[v]] <- suppressWarnings(as.numeric(as.character(data_raw[[v]])))
}

zonas_clima <- sf::st_read(path_region_shp, quiet = TRUE) %>%
  sf::st_transform(EPSG_UTM)
if (!"Region" %in% names(zonas_clima)) {
  stop("El shapefile debe contener el campo 'Region'.", call. = FALSE)
}

data <- data_raw %>%
  dplyr::mutate(
    date = as.Date(time, format = "%m/%d/%Y"),
    doy = lubridate::yday(date),
    month = lubridate::month(date),
    year = lubridate::year(date),
    staid = sp.ID
  ) %>%
  dplyr::filter(
    !is.na(date), !is.na(staid),
    is.finite(prcp), is.finite(lon), is.finite(lat),
    is.finite(precland), is.finite(dem),
    is.finite(tmax), is.finite(tmin), prcp >= 0
  ) %>%
  dplyr::distinct()

if (!nrow(data)) {
  stop("No quedaron observaciones validas despues del filtrado.", call. = FALSE)
}

fecha_min <- min(data$date)
data <- data %>% dplyr::mutate(z = as.numeric(date - fecha_min))

# LGSI requiere una observacion por estacion y paso temporal.
duplicados <- data %>%
  dplyr::count(staid, z, name = "n_registros") %>%
  dplyr::filter(n_registros > 1L)
if (nrow(duplicados)) {
  stop("Hay registros duplicados por estacion y dia.", call. = FALSE)
}

# Convertir coordenadas WGS84 a UTM 18S.
data_sf <- sf::st_as_sf(data, coords = c("lon", "lat"), crs = 4326) %>%
  sf::st_transform(EPSG_UTM)
coords_utm <- sf::st_coordinates(data_sf)
data <- data %>% dplyr::mutate(
  x_utm = coords_utm[, "X"],
  y_utm = coords_utm[, "Y"]
)

# Extraer predictores estaticos desde los mismos rasters que se usaran en la grilla.
valores_estaticos <- .extraer_valores_xy(
  r_base, as.matrix(data[, c("x_utm", "y_utm")])
)
for (v in names(r_base)) {
  data[[v]] <- suppressWarnings(as.numeric(valores_estaticos[[v]]))
}

# Asignar region climatica.
data_sf_trabajo <- sf::st_as_sf(
  data, coords = c("x_utm", "y_utm"), crs = EPSG_UTM, remove = FALSE
)
data_con_zona <- sf::st_join(
  data_sf_trabajo, zonas_clima["Region"], join = sf::st_intersects
)
data <- data_con_zona %>%
  as.data.frame() %>%
  dplyr::select(-geometry) %>%
  dplyr::filter(!is.na(Region)) %>%
  dplyr::select(-dplyr::any_of(c("doy_sin", "doy_cos", "month_sin", "month_cos")))

if (!nrow(data)) {
  stop("Ninguna estacion quedo dentro de las regiones climaticas.", call. = FALSE)
}

cat("  Registros:", nrow(data),
    "| Estaciones:", dplyr::n_distinct(data$staid),
    "| Periodo:", as.character(min(data$date)), "a", as.character(max(data$date)), "\n")
cat("  Regiones:", paste(unique(data$Region), collapse = ", "), "\n")

# ------------------------------------------------------------------------------
# 4. FORMULA Y MODULOS LGSI 0.4.0
# ------------------------------------------------------------------------------
cat("\n[2/5] Preparando predictores y modulos LGSI 0.4.0...\n")
predictores_candidatos <- c(
  "precland", "tmax", "tmin", "swvl1",
  "demav", "demsd", "twi", "slope", "sin", "cos"
)

# swvl1 no se incorpora porque no hay una capa diaria swvl1 en la grilla indicada.
# Si se agrega su raster diario, se puede incluir en vars_dinamicas_grilla.
vars_dinamicas_grilla <- c("precland", "tmax", "tmin")
vars_posibles_grilla <- unique(c(names(r_base), vars_dinamicas_grilla))
predictores_finales <- intersect(
  predictores_candidatos,
  intersect(names(data), vars_posibles_grilla)
)
if (!length(predictores_finales)) {
  stop("No hay predictores disponibles en comun entre estaciones y grilla.", call. = FALSE)
}

for (v in predictores_finales) {
  if (!is.numeric(data[[v]])) {
    data[[v]] <- suppressWarnings(as.numeric(as.character(data[[v]])))
  }
}

# Contrastes ambientales/topograficos por vecino.
diff_vars_lgsi <- intersect(DIFF_VARS_CANDIDATAS, predictores_finales)
for (v in diff_vars_lgsi) {
  if (!is.numeric(data[[v]])) {
    data[[v]] <- suppressWarnings(as.numeric(as.character(data[[v]])))
  }
}

if (isTRUE(LGSI_TIME_FEATURES)) {
  if (!LGSI_TIME_COLUMN %in% names(data)) {
    stop("No existe la columna temporal LGSI_TIME_COLUMN: ", LGSI_TIME_COLUMN, call. = FALSE)
  }
  if (!inherits(data[[LGSI_TIME_COLUMN]], "Date")) {
    data[[LGSI_TIME_COLUMN]] <- as.Date(data[[LGSI_TIME_COLUMN]])
  }
}

fm.LGSI <- stats::as.formula(
  paste("prcp ~", paste(predictores_finales, collapse = " + ")),
  env = .GlobalEnv
)

cat("  Formula:", paste(deparse(fm.LGSI), collapse = " "), "\n")
cat("  Predictores:", paste(predictores_finales, collapse = ", "), "\n")
cat("  diff_vars:", if (length(diff_vars_lgsi)) paste(diff_vars_lgsi, collapse = ", ") else "desactivado", "\n")
cat("  Sectores:", LGSI_USE_SECTORS, "| metodo:", LGSI_SECTOR_METHOD,
    "| vecinos/sector:", LGSI_SECTOR_N, "| density_k:", LGSI_DENSITY_K, "\n")
cat("  Tiempo ciclico:", LGSI_TIME_FEATURES, "| columna:", LGSI_TIME_COLUMN,
    "| escala:", LGSI_TIME_SCALE, "\n")
cat("  Cuantiles:", if (is.null(LGSI_QUANTILES)) "desactivados" else paste(LGSI_QUANTILES, collapse = ", "), "\n")

# ------------------------------------------------------------------------------
# 5. ENTRENAMIENTO FINAL CON TODAS LAS ESTACIONES Y GUARDADO DEL MODELO
# ------------------------------------------------------------------------------
cat("\n[3/5] Entrenando LGSI 0.4.0 con todos los datos...\n")
cat("  Motor: LightGBM | rounds:", N_TREES,
    "| learning_rate:", LGSI_LEARNING_RATE,
    "| max_depth:", LGSI_MAX_DEPTH,
    "| num_leaves:", LGSI_NUM_LEAVES,
    "| num_threads:", LGSI_NUM_THREADS, "\n")

argumentos_modulos_lgsi <- list(
  diff_vars = diff_vars_lgsi,
  use_sectors = LGSI_USE_SECTORS,
  sector_method = LGSI_SECTOR_METHOD,
  sector_n = LGSI_SECTOR_N,
  density_k = LGSI_DENSITY_K,
  time_features = LGSI_TIME_FEATURES,
  time_feature_col = LGSI_TIME_COLUMN,
  time_scale = LGSI_TIME_SCALE,
  quantiles = LGSI_QUANTILES
)

args_final <- c(
  list(
    formula = fm.LGSI,
    data = as.data.frame(data),
    data.staid.x.y.z = c("staid", "x_utm", "y_utm", "z"),
    n.obs = N_OBS_LGSI,
    nrounds = N_TREES,
    verbose = TRUE,
    learning_rate = LGSI_LEARNING_RATE,
    max_depth = LGSI_MAX_DEPTH,
    num_leaves = LGSI_NUM_LEAVES,
    max_bin = LGSI_MAX_BIN,
    num_threads = LGSI_NUM_THREADS
  ),
  argumentos_modulos_lgsi
)

set.seed(42)
lgsi_final <- do.call(lgsi::lgsi, args_final)
print(lgsi_final)

archivo_modelo <- file.path(dir_salida, "modelo_LGSI040_PURO_FINAL.rds")
saveRDS(lgsi_final, archivo_modelo)
cat("  Modelo guardado en:", archivo_modelo, "\n")

# Importancia nativa de LightGBM.
imp_lgsi <- tryCatch(
  lightgbm::lgb.importance(lgsi_final$model, percentage = TRUE),
  error = function(e) {
    warning("No se pudo calcular la importancia LightGBM: ", conditionMessage(e))
    NULL
  }
)
if (!is.null(imp_lgsi) && nrow(imp_lgsi)) {
  utils::write.csv(
    imp_lgsi,
    file.path(dir_salida, "importancia_variables_LGSI040_PURO.csv"),
    row.names = FALSE
  )
}

# Guardar la configuracion del modelo para reproducibilidad.
configuracion_lgsi <- data.frame(
  metodo = "LGSI 0.4.0",
  motor = "LightGBM",
  respuesta = "prcp",
  n_estaciones = dplyr::n_distinct(data$staid),
  n_registros = nrow(data),
  n_obs = N_OBS_LGSI,
  nrounds = N_TREES,
  learning_rate = LGSI_LEARNING_RATE,
  max_depth = LGSI_MAX_DEPTH,
  num_leaves = LGSI_NUM_LEAVES,
  max_bin = LGSI_MAX_BIN,
  num_threads = LGSI_NUM_THREADS,
  use_sectors = LGSI_USE_SECTORS,
  sector_method = LGSI_SECTOR_METHOD,
  sector_n = LGSI_SECTOR_N,
  density_k = LGSI_DENSITY_K,
  diff_vars = paste(diff_vars_lgsi, collapse = ";"),
  time_features = LGSI_TIME_FEATURES,
  time_feature_col = LGSI_TIME_COLUMN,
  time_scale = LGSI_TIME_SCALE,
  quantiles = if (is.null(LGSI_QUANTILES)) "NULL" else paste(LGSI_QUANTILES, collapse = ";"),
  stringsAsFactors = FALSE
)
utils::write.csv(
  configuracion_lgsi,
  file.path(dir_salida, "configuracion_LGSI040_PURO.csv"),
  row.names = FALSE
)

# ------------------------------------------------------------------------------
# 6. PREDICCION EN ESTACIONES (DIAGNOSTICO DE AJUSTE, NO VALIDACION)
# ------------------------------------------------------------------------------
cat("\n[4/5] Calculando diagnostico de ajuste en estaciones (no es validacion)...\n")
cols_estaciones_pred <- unique(c(
  "staid", "x_utm", "y_utm", "z", LGSI_TIME_COLUMN,
  predictores_finales, diff_vars_lgsi
))
pred_estaciones <- stats::predict(
  object = lgsi_final,
  newdata = as.data.frame(data[, cols_estaciones_pred, drop = FALSE]),
  newdata.staid.x.y.z = c("staid", "x_utm", "y_utm", "z"),
  observations = lgsi_final$station_data,
  block.size = 5000L,
  clamp = NULL
)

data_ajuste <- data %>%
  dplyr::mutate(pred_lgsi_fit = .extraer_pred_central(pred_estaciones)) %>%
  dplyr::select(staid, date, Region, x_utm, y_utm, prcp, pred_lgsi_fit)
utils::write.csv(
  data_ajuste,
  file.path(dir_salida, "diagnostico_ajuste_estaciones_LGSI040_NO_VALIDACION.csv"),
  row.names = FALSE
)
cat("  Diagnostico exportado. No interpretar sus metricas como error independiente.\n")

# ------------------------------------------------------------------------------
# 7. GRILLA, PREDICCION DIARIA Y CREACION DE NetCDF ANUAL
# ------------------------------------------------------------------------------
if (isTRUE(GENERAR_NETCDF)) {
  cat("\n[5/5] Preparando prediccion diaria de grilla y exportacion NetCDF...\n")
  
  # Construir la grilla desde el raster estatico de referencia.
  grid_base_rast <- r_base[[1]]
  grid_cells <- as.data.frame(grid_base_rast, xy = TRUE, na.rm = TRUE) %>%
    dplyr::select(x, y)
  grid_cells$grid_id <- seq_len(nrow(grid_cells))
  
  grid_cells_sf <- sf::st_as_sf(
    grid_cells, coords = c("x", "y"), crs = EPSG_UTM, remove = FALSE
  )
  grid_con_region <- sf::st_join(
    grid_cells_sf, zonas_clima["Region"], join = sf::st_intersects, left = TRUE
  )
  grid_cells$Region <- grid_con_region$Region
  grid_cells <- grid_cells %>% dplyr::filter(!is.na(Region))
  if (!nrow(grid_cells)) stop("No hay celdas de grilla dentro de las regiones.", call. = FALSE)
  
  # Extraer covariables estaticas en las celdas de prediccion.
  valores_grid_estaticos <- .extraer_valores_xy(
    r_base, as.matrix(grid_cells[, c("x", "y")])
  )
  for (v in names(r_base)) {
    grid_cells[[v]] <- suppressWarnings(as.numeric(valores_grid_estaticos[[v]]))
  }
  
  # Abrir las tres series dinamicas diarias.
  r_precland <- terra::rast(rutas_dinamicas[1])
  r_tmax <- terra::rast(rutas_dinamicas[2])
  r_tmin <- terra::rast(rutas_dinamicas[3])
  n_capas_comunes <- min(
    terra::nlyr(r_precland), terra::nlyr(r_tmax), terra::nlyr(r_tmin)
  )
  if (n_capas_comunes < 1L) stop("Los rasters dinamicos no contienen capas.", call. = FALSE)
  
  fechas_raster <- seq(
    FECHA_INICIO_RASTER, by = "day", length.out = n_capas_comunes
  )
  fechas_procesar <- fechas_raster[
    lubridate::year(fechas_raster) %in% ANIOS_PROCESAR
  ]
  if (!length(fechas_procesar)) {
    stop("No hay fechas disponibles para ANIOS_PROCESAR.", call. = FALSE)
  }
  
  # Asegurar que la grilla contiene todos los predictores requeridos.
  vars_diarias <- c("precland", "tmax", "tmin")
  faltantes_estaticos <- setdiff(predictores_finales, c(names(grid_cells), vars_diarias))
  if (length(faltantes_estaticos)) {
    stop("Faltan predictores en la grilla: ", paste(faltantes_estaticos, collapse = ", "), call. = FALSE)
  }
  faltantes_diff <- setdiff(diff_vars_lgsi, c(names(grid_cells), vars_diarias))
  if (length(faltantes_diff)) {
    stop("Faltan variables diff_vars en la grilla: ", paste(faltantes_diff, collapse = ", "), call. = FALSE)
  }
  
  coordenadas_fijas <- as.matrix(grid_cells[, c("x", "y")])
  
  # El modelo ya fue ajustado con todo el conjunto. Se desactivan mensajes por
  # bloque durante las miles de predicciones diarias, sin cambiar sus parametros.
  lgsi_final$verbose <- FALSE
  
  # Procesar año por año y escribir directamente un NetCDF por año.
  anios_disponibles <- sort(unique(lubridate::year(fechas_procesar)))
  resumen_netcdf <- vector("list", length(anios_disponibles))
  names(resumen_netcdf) <- as.character(anios_disponibles)
  
  for (iy in seq_along(anios_disponibles)) {
    anio <- anios_disponibles[iy]
    fechas_anio <- fechas_procesar[lubridate::year(fechas_procesar) == anio]
    cat(sprintf("\nLGSI: año %d | %d dias | %d celdas\n",
                anio, length(fechas_anio), nrow(grid_cells)))
    t_ini_anio <- Sys.time()
    
    rasters_prcp <- vector("list", length(fechas_anio))
    rasters_p10 <- if (!is.null(LGSI_QUANTILES)) vector("list", length(fechas_anio)) else NULL
    rasters_p90 <- if (!is.null(LGSI_QUANTILES)) vector("list", length(fechas_anio)) else NULL
    
    for (fi in seq_along(fechas_anio)) {
      fecha <- fechas_anio[fi]
      idx <- as.integer(as.numeric(fecha - FECHA_INICIO_RASTER) + 1L)
      if (idx < 1L || idx > n_capas_comunes) {
        stop("Indice raster fuera de rango para la fecha ", as.character(fecha), call. = FALSE)
      }
      
      if (fi == 1L || fi %% max(1L, floor(length(fechas_anio) / 10L)) == 0L ||
          fi == length(fechas_anio)) {
        cat(sprintf("  Año %d: %d/%d dias (%.1f%%) - %s\n",
                    anio, fi, length(fechas_anio),
                    100 * fi / length(fechas_anio), format(fecha, "%Y-%m-%d")))
        flush.console()
      }
      
      # Variables dinamicas del dia sobre todas las celdas validas.
      grid_day <- grid_cells
      ex_p <- terra::extract(r_precland[[idx]], coordenadas_fijas)
      ex_tx <- terra::extract(r_tmax[[idx]], coordenadas_fijas)
      ex_tn <- terra::extract(r_tmin[[idx]], coordenadas_fijas)
      grid_day$precland <- as.numeric(ex_p[[ncol(ex_p)]])
      grid_day$tmax <- as.numeric(ex_tx[[ncol(ex_tx)]])
      grid_day$tmin <- as.numeric(ex_tn[[ncol(ex_tn)]])
      
      grid_day$staid <- grid_day$grid_id
      grid_day$z <- as.numeric(fecha - fecha_min)
      grid_day$date <- as.Date(fecha)
      grid_day$month <- lubridate::month(fecha)
      grid_day$year <- lubridate::year(fecha)
      grid_day$doy <- lubridate::yday(fecha)
      
      cols_requeridas <- unique(c(
        "staid", "x", "y", "z", LGSI_TIME_COLUMN,
        predictores_finales, diff_vars_lgsi
      ))
      cols_requeridas <- intersect(cols_requeridas, names(grid_day))
      ok <- stats::complete.cases(grid_day[, cols_requeridas, drop = FALSE])
      grid_pred <- grid_day[ok, , drop = FALSE]
      if (!nrow(grid_pred)) {
        stop("No hay celdas con predictores completos para ", as.character(fecha), call. = FALSE)
      }
      
      cols_predict <- unique(c(
        "staid", "x", "y", "z", LGSI_TIME_COLUMN,
        predictores_finales, diff_vars_lgsi
      ))
      cols_predict <- intersect(cols_predict, names(grid_pred))
      
      pred_obj <- stats::predict(
        object = lgsi_final,
        newdata = as.data.frame(grid_pred[, cols_predict, drop = FALSE]),
        newdata.staid.x.y.z = c("staid", "x", "y", "z"),
        observations = lgsi_final$station_data,
        block.size = 5000L,
        clamp = NULL
      )
      
      # Salida pura: no se aplica pmax(0), CAS, gamma, p99 ni umbral de lluvia.
      pred_central <- .extraer_pred_central(pred_obj)
      nombre_capa <- paste0("d_", format(fecha, "%Y%m%d"))
      rasters_prcp[[fi]] <- .rasterizar_grilla(
        grid_base_rast, grid_pred, pred_central, nombre_capa
      )
      
      if (!is.null(LGSI_QUANTILES)) {
        pred_p10 <- .extraer_pred_cuantil(pred_obj, "pred_p10")
        pred_p90 <- .extraer_pred_cuantil(pred_obj, "pred_p90")
        rasters_p10[[fi]] <- .rasterizar_grilla(
          grid_base_rast, grid_pred, pred_p10, paste0(nombre_capa, "_p10")
        )
        rasters_p90[[fi]] <- .rasterizar_grilla(
          grid_base_rast, grid_pred, pred_p90, paste0(nombre_capa, "_p90")
        )
      }
      
      rm(grid_day, grid_pred, pred_obj, pred_central)
      if (fi %% 30L == 0L) invisible(gc())
    }
    
    # Todas las fechas del año deben haberse calculado correctamente.
    if (any(vapply(rasters_prcp, is.null, logical(1)))) {
      stop("Hay dias sin raster de precipitacion en el año ", anio, call. = FALSE)
    }
    raster_anual <- terra::rast(rasters_prcp)
    names(raster_anual) <- paste0("d_", format(fechas_anio, "%Y%m%d"))
    
    # Terra entrega [fila, columna, capa]; NetCDF se define como [x, y, time].
    nrows <- terra::nrow(raster_anual)
    ncols <- terra::ncol(raster_anual)
    x_values <- terra::xFromCol(raster_anual, seq_len(ncols))
    y_values <- terra::yFromRow(raster_anual, seq_len(nrows))
    if (any(diff(x_values) <= 0)) stop("La coordenada x del raster no es creciente.", call. = FALSE)
    # Se mantiene el orden norte-sur de las filas del raster y del eje y.
    
    array_prcp <- aperm(terra::as.array(raster_anual), c(2, 1, 3))
    array_prcp[!is.finite(array_prcp)] <- -9999.0
    
    # Definiciones de dimensiones y variable principal.
    dim_x <- ncdf4::ncdim_def("x", "m", vals = as.double(x_values), create_dimvar = TRUE)
    dim_y <- ncdf4::ncdim_def("y", "m", vals = as.double(y_values), create_dimvar = TRUE)
    time_days <- as.double(as.numeric(fechas_anio - fechas_anio[1L]))
    dim_time <- ncdf4::ncdim_def(
      "time", paste0("days since ", format(fechas_anio[1L], "%Y-%m-%d"), " 00:00:00"),
      vals = time_days, unlim = TRUE, calendar = "proleptic_gregorian"
    )
    dims <- list(dim_x, dim_y, dim_time)
    
    nc_vars <- list(
      ncdf4::ncvar_def(
        name = "prcp", units = "mm", dim = dims,
        missval = -9999.0,
        longname = "Daily precipitation predicted by pure LGSI 0.4.0",
        prec = "float", compression = 3
      )
    )
    arrays_to_write <- list(prcp = array_prcp)
    
    if (!is.null(LGSI_QUANTILES)) {
      if (any(vapply(rasters_p10, is.null, logical(1))) ||
          any(vapply(rasters_p90, is.null, logical(1)))) {
        stop("Faltan capas cuantiles p10/p90 para el año ", anio, call. = FALSE)
      }
      raster_p10 <- terra::rast(rasters_p10)
      raster_p90 <- terra::rast(rasters_p90)
      names(raster_p10) <- paste0("d_", format(fechas_anio, "%Y%m%d"), "_p10")
      names(raster_p90) <- paste0("d_", format(fechas_anio, "%Y%m%d"), "_p90")
      array_p10 <- aperm(terra::as.array(raster_p10), c(2, 1, 3))
      array_p90 <- aperm(terra::as.array(raster_p90), c(2, 1, 3))
      array_p10[!is.finite(array_p10)] <- -9999.0
      array_p90[!is.finite(array_p90)] <- -9999.0
      nc_vars <- c(nc_vars, list(
        ncdf4::ncvar_def(
          name = "prcp_p10", units = "mm", dim = dims,
          missval = -9999.0,
          longname = "Daily precipitation lower quantile p10 predicted by LGSI 0.4.0",
          prec = "float", compression = 3
        ),
        ncdf4::ncvar_def(
          name = "prcp_p90", units = "mm", dim = dims,
          missval = -9999.0,
          longname = "Daily precipitation upper quantile p90 predicted by LGSI 0.4.0",
          prec = "float", compression = 3
        )
      ))
      arrays_to_write$prcp_p10 <- array_p10
      arrays_to_write$prcp_p90 <- array_p90
    }
    
    var_crs <- ncdf4::ncvar_def(name = "crs", units = "", dim = list(), prec = "integer")
    nc_vars <- c(nc_vars, list(var_crs))
    archivo_nc <- file.path(dir_salida, paste0("LGSI040_PURO_", anio, ".nc"))
    ncout <- ncdf4::nc_create(archivo_nc, vars = nc_vars, force_v4 = TRUE)
    tryCatch({
      for (vname in names(arrays_to_write)) {
        ncdf4::ncvar_put(ncout, vname, arrays_to_write[[vname]])
        ncdf4::ncatt_put(ncout, vname, "grid_mapping", "crs")
        ncdf4::ncatt_put(ncout, vname, "standard_name", "lwe_thickness_of_precipitation_amount")
        ncdf4::ncatt_put(ncout, vname, "cell_methods", "time: sum")
      }
      ncdf4::ncvar_put(ncout, "crs", 1L)
      ncdf4::ncatt_put(ncout, "crs", "grid_mapping_name", "transverse_mercator")
      ncdf4::ncatt_put(ncout, "crs", "epsg_code", paste0("EPSG:", EPSG_UTM))
      ncdf4::ncatt_put(ncout, "crs", "spatial_ref", terra::crs(grid_base_rast))
      ncdf4::ncatt_put(ncout, "x", "standard_name", "projection_x_coordinate")
      ncdf4::ncatt_put(ncout, "y", "standard_name", "projection_y_coordinate")
      ncdf4::ncatt_put(ncout, "time", "standard_name", "time")
      ncdf4::ncatt_put(ncout, 0, "title", paste0("Pure LGSI 0.4.0 daily precipitation for ", PAIS, " - ", anio))
      ncdf4::ncatt_put(ncout, 0, "institution", INSTITUCION)
      ncdf4::ncatt_put(ncout, 0, "source", "LGSI 0.4.0 with LightGBM; no CASgammaPC-R or other post-processing")
      ncdf4::ncatt_put(ncout, 0, "model", "LGSI 0.4.0")
      ncdf4::ncatt_put(ncout, 0, "Conventions", "CF-1.8")
      ncdf4::ncatt_put(ncout, 0, "postprocessing", "none; no clamp or truncation of negative predictions")
      if (!is.null(LGSI_QUANTILES)) {
        ncdf4::ncatt_put(ncout, 0, "quantile_note", "p10 and p90 are quantile model estimates and are not automatically calibrated prediction limits")
      }
    }, finally = {
      ncdf4::nc_close(ncout)
    })
    
    dur_anio <- round(as.numeric(difftime(Sys.time(), t_ini_anio, units = "secs")), 1)
    resumen_netcdf[[as.character(anio)]] <- data.frame(
      anio = anio,
      dias_exportados = length(fechas_anio),
      celdas_grilla = nrow(grid_cells),
      archivo_netcdf = archivo_nc,
      tiempo_segundos = dur_anio,
      stringsAsFactors = FALSE
    )
    cat(sprintf("  NetCDF anual guardado: %s | %d dias | %.1f s\n",
                archivo_nc, length(fechas_anio), dur_anio))
    
    rm(raster_anual, array_prcp, rasters_prcp, arrays_to_write, nc_vars)
    if (!is.null(LGSI_QUANTILES)) {
      rm(raster_p10, raster_p90, array_p10, array_p90, rasters_p10, rasters_p90)
    }
    invisible(gc())
  }
  
  resumen_netcdf <- dplyr::bind_rows(resumen_netcdf)
  utils::write.csv(
    resumen_netcdf,
    file.path(dir_salida, "resumen_exportacion_NetCDF_LGSI040.csv"),
    row.names = FALSE
  )
} else {
  cat("\n[5/5] Mapeo y NetCDF omitidos: GENERAR_NETCDF = FALSE.\n")
}

# ------------------------------------------------------------------------------
# 8. RESUMEN FINAL
# ------------------------------------------------------------------------------
cat("\n=== LGSI 0.4.0 PURO: PROCESO COMPLETADO ===\n")
cat("Modelo: ", archivo_modelo, "\n", sep = "")
cat("Configuracion: ", file.path(dir_salida, "configuracion_LGSI040_PURO.csv"), "\n", sep = "")
cat("Importancia: ", file.path(dir_salida, "importancia_variables_LGSI040_PURO.csv"), "\n", sep = "")
cat("Diagnostico de ajuste (NO validacion): ",
    file.path(dir_salida, "diagnostico_ajuste_estaciones_LGSI040_NO_VALIDACION.csv"), "\n", sep = "")
if (isTRUE(GENERAR_NETCDF)) {
  cat("NetCDF anuales: ", dir_salida, "LGSI040_PURO_YYYY.nc\n", sep = "")
  cat("Resumen NetCDF: ", file.path(dir_salida, "resumen_exportacion_NetCDF_LGSI040.csv"), "\n", sep = "")
  cat("No se crearon folds ni metricas de validacion.\n")
  cat("Las predicciones se exportaron sin CASgammaPC-R y sin truncamiento a cero.\n")
} else {
  cat("NetCDF omitido. El modelo final y sus diagnosticos de ajuste fueron guardados.\n")
}




