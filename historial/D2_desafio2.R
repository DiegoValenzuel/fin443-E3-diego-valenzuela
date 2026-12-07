# =============================================================================
# Programación en Finanzas (FIN443) - UAI 2026 - Desafío 2
# Nombre y apellido: Diego Valenzuela_____
# -----------------------------------------------------------------------------
# CÓMO SE USA
#   - Usted lo prueba en RStudio: abra este archivo y haga Source (botón arriba a la
#     derecha). Lee precios_desafio2.csv de esta misma carpeta y crea salida.csv.
#   - El profesor lo ejecutará automáticamente, sin abrirlo, con OTROS archivos:
#         Rscript desafio2.R datos.csv salida.csv [rf]
#     Por eso no cambie las líneas de "args", no pida nada por teclado y no use
#     rutas fijas de su computador (C:/Users/...).
#   - salida.csv debe tener las columnas activo,cagr,vol,sharpe (vea el enunciado).
# =============================================================================

# Si se ejecuta en RStudio, se ubica en la carpeta de este archivo
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  setwd(dirname(rstudioapi::getSourceEditorContext()$path))
}

args    <- commandArgs(trailingOnly = TRUE)
entrada <- if (length(args) >= 1) args[1] else "precios_desafio2.csv"   # para probar en RStudio
salida  <- if (length(args) >= 2) args[2] else "salida.csv"
rf      <- if (length(args) >= 3) as.numeric(args[3]) else 0.05

# rf robusto: acepta "0,05" o "5%" si alguien lo entrega así (no altera "0.05")
if (length(args) >= 3 && is.na(rf)) {
  rf_txt <- gsub(",", ".", trimws(args[3]), fixed = TRUE)
  rf <- suppressWarnings(as.numeric(sub("%", "", rf_txt, fixed = TRUE)))
  if (grepl("%", rf_txt, fixed = TRUE)) rf <- rf / 100
}
if (is.na(rf)) rf <- 0.05

DIAS_ANIO   <- 252      # días hábiles para anualizar retornos / volatilidad
DIAS_CALEND <- 365.25   # días calendario por año para el CAGR
K_SPLIT     <- 2:5      # factores de split admitidos
TOL_SPLIT   <- 0.05     # margen ±5 %

# ---- 1. Leer el archivo -----------------------------------------------------
# Se lee como texto para detectar el formato (internacional o chileno) sin
# suponer nada: separador, decimal, formato de fecha y codificación.
lineas <- readLines(entrada, warn = FALSE, encoding = "UTF-8")
lineas[1] <- sub("^\ufeff", "", lineas[1])                 # quita BOM de Excel
if (!all(validUTF8(lineas))) {                               # archivo en latin1
  lineas <- iconv(lineas, from = "latin1", to = "UTF-8")
}
lineas <- lineas[nzchar(trimws(lineas))]                    # sin líneas vacías

# Separador: ";" => formato chileno; si no, ","
sep <- if (grepl(";", lineas[1], fixed = TRUE)) ";" else ","

crudo <- read.table(text = lineas, sep = sep, header = TRUE,
                    colClasses = "character", check.names = FALSE,
                    quote = "\"", comment.char = "", strip.white = TRUE,
                    fill = TRUE, na.strings = c("", "NA", "NaN", "-", "null", "#N/A"),
                    encoding = "UTF-8")

nombres <- names(crudo)[-1]
Encoding(nombres) <- "UTF-8"
# Descarta columnas sin nombre y totalmente vacías (p. ej. separador final)
util    <- !(trimws(nombres) == "" & sapply(crudo[-1], function(x) all(is.na(x))))
nombres <- trimws(nombres[util])

# -- Fechas: aaaa-mm-dd o dd-mm-aaaa (también con "/" o "."), detectado fila a fila
f_txt <- gsub("[/.]", "-", sub("[ T].*$", "", trimws(crudo[[1]])))
fecha <- as.Date(rep(NA_character_, length(f_txt)))
es_iso <- grepl("^[0-9]{4}-[0-9]{1,2}-[0-9]{1,2}$", f_txt)
es_cl  <- grepl("^[0-9]{1,2}-[0-9]{1,2}-[0-9]{4}$", f_txt)
fecha[es_iso] <- as.Date(f_txt[es_iso], format = "%Y-%m-%d")
fecha[es_cl]  <- as.Date(f_txt[es_cl],  format = "%d-%m-%Y")

# -- Precios: matriz numérica (filas = fechas, columnas = activos)
txt <- as.matrix(crudo[-1])[, util, drop = FALSE]
txt <- gsub("[$\u00a0 ]", "", txt)
if (sep == ";" && any(grepl(",", txt, fixed = TRUE))) {
  # chileno: "." es separador de miles y "," es decimal
  txt <- gsub(".", "", txt, fixed = TRUE)
  txt <- gsub(",", ".", txt, fixed = TRUE)
} else if (sep == ",") {
  txt <- gsub(",", "", txt, fixed = TRUE)      # miles con coma dentro de comillas
}
P <- matrix(suppressWarnings(as.numeric(txt)), nrow = nrow(txt),
            dimnames = list(NULL, nombres))
P[!is.na(P) & P <= 0] <- NA                    # un precio <= 0 no es válido

ok_f  <- !is.na(fecha)                         # descarta filas sin fecha legible
fecha <- fecha[ok_f]
P     <- P[ok_f, , drop = FALSE]

# ---- 2. Limpiar: orden, duplicados, splits, precios faltantes ---------------
# 2a. Ordenar por fecha (ante fechas repetidas, primero la fila más completa)
o     <- order(fecha, -rowSums(!is.na(P)))
fecha <- fecha[o]
P     <- P[o, , drop = FALSE]

# 2b. Eliminar fechas repetidas (se conserva una)
dup   <- duplicated(fecha)
fecha <- fecha[!dup]
P     <- P[!dup, , drop = FALSE]

# 2c. Ajustar splits: si P_t / P_ant * k está a ±5 % de 1 (k en 2..5), es un
#     split k:1 y TODOS los precios anteriores se dividen por k.
#     El ratio se calcula contra el precio anterior DISPONIBLE (salta vacíos).
ajustar_splits <- function(p) {
  idx <- which(!is.na(p))
  if (length(idx) < 2) return(list(p = p, splits = character(0)))
  v     <- p[idx]
  ratio <- v[-1] / v[-length(v)]
  k_vec <- rep(1, length(ratio))
  for (k in K_SPLIT) k_vec[abs(ratio * k - 1) <= TOL_SPLIT + 1e-12] <- k
  # divisor de cada precio = producto de los k de todos los splits posteriores
  divisor <- c(rev(cumprod(rev(k_vec))), 1)
  p[idx]  <- v / divisor
  hay     <- which(k_vec > 1)
  list(p = p, splits = if (length(hay)) paste0(format(fecha[idx[hay + 1]]), " (", k_vec[hay], ":1)") else character(0))
}

splits_log <- list()
for (j in seq_along(nombres)) {
  aj <- ajustar_splits(P[, j])
  P[, j] <- aj$p
  if (length(aj$splits)) splits_log[[nombres[j]]] <- aj$splits
}

# 2d. Rellenar faltantes con el último precio disponible (LOCF);
#     los días antes del primer precio del activo quedan vacíos.
locf <- function(x) {
  ok <- !is.na(x)
  id <- cumsum(ok)
  id[id == 0] <- NA
  x[ok][id]
}
P <- apply(P, 2, locf)
if (!is.matrix(P)) P <- matrix(P, ncol = length(nombres), dimnames = list(NULL, nombres))
n <- nrow(P)

# ---- 3. Calcular métricas por activo y de la cartera equiponderada ---------
# Retorno simple diario r_t = P_t / P_{t-1} - 1 (NA antes de que el activo exista)
R <- P[-1, , drop = FALSE] / P[-n, , drop = FALSE] - 1

metricas <- function(r, p_ini, p_fin, f_ini, f_fin) {
  r <- r[!is.na(r)]
  if (length(r) < 2) return(c(cagr = NA, vol = NA, sharpe = NA))
  anios  <- as.numeric(f_fin - f_ini) / DIAS_CALEND
  cagr   <- as.numeric(p_fin / p_ini)^(1 / anios) - 1   # as.numeric: quita nombres heredados
  vol    <- sd(r) * sqrt(DIAS_ANIO)
  sharpe <- (mean(r) * DIAS_ANIO - rf) / vol
  c(cagr = unname(cagr), vol = unname(vol), sharpe = unname(sharpe))
}

res <- t(sapply(seq_along(nombres), function(j) {
  disp <- which(!is.na(P[, j]))
  if (length(disp) < 2) return(c(cagr = NA, vol = NA, sharpe = NA))
  i0 <- min(disp); iT <- max(disp)   # primer y último precio disponible
  metricas(R[, j], P[i0, j], P[iT, j], fecha[i0], fecha[iT])
}))

# CARTERA_EW: rebalanceo diario = promedio simple de los retornos con dato ese día
rp <- rowMeans(R, na.rm = TRUE)
rp <- rp[is.finite(rp)]
anios_p <- as.numeric(fecha[n] - fecha[1]) / DIAS_CALEND
cart <- c(cagr   = prod(1 + rp)^(1 / anios_p) - 1,
          vol    = sd(rp) * sqrt(DIAS_ANIO),
          sharpe = (mean(rp) * DIAS_ANIO - rf) / (sd(rp) * sqrt(DIAS_ANIO)))

# ---- 4. Escribir la salida (no cambie el formato) ---------------------------
resultado <- data.frame(activo = c(nombres, "CARTERA_EW"),
                        cagr   = c(res[, "cagr"],   cart["cagr"]),
                        vol    = c(res[, "vol"],    cart["vol"]),
                        sharpe = c(res[, "sharpe"], cart["sharpe"]),
                        stringsAsFactors = FALSE)
write.csv(resultado, salida, row.names = FALSE, fileEncoding = "UTF-8")

# Resumen en consola (no afecta la salida)
cat(sprintf("Archivo: %s | formato: %s | %d fechas únicas (%s a %s) | rf = %.4f\n",
            entrada, if (sep == ";") "chileno" else "internacional",
            n, format(fecha[1]), format(fecha[n]), rf))
if (sum(dup)) cat("Fechas repetidas eliminadas:", sum(dup), "\n")
for (a in names(splits_log)) cat("Split en", a, ":", paste(splits_log[[a]], collapse = ", "), "\n")
print(transform(resultado, cagr = round(cagr * 100, 2), vol = round(vol * 100, 2),
                sharpe = round(sharpe, 3)), row.names = FALSE)
