# =============================================================================
# Programación en Finanzas (FIN443) - UAI 2026 - Desafío 3: carteras y backtest
# Nombre y apellido: Diego Valenzuela
# -----------------------------------------------------------------------------
# CÓMO SE USA
#   - Usted lo prueba en RStudio con Source. Lee precios_desafio3.csv de esta misma
#     carpeta y crea la carpeta "salida" con dos archivos: pesos.csv y metricas.csv.
#   - El profesor lo ejecutará automáticamente, sin abrirlo, con OTROS archivos:
#         Rscript desafio3.R datos.csv carpeta_salida [rf]
#     Por eso no cambie las líneas de "args", no pida nada por teclado y no use
#     rutas fijas de su computador.
#   - Puede (y conviene) reutilizar su desafío 2 o la pauta del desafío 2.
# -----------------------------------------------------------------------------
# Solo R base (sin paquetes): corre en cualquier computador.
# =============================================================================

if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  setwd(dirname(rstudioapi::getSourceEditorContext()$path))
}

args    <- commandArgs(trailingOnly = TRUE)
entrada <- if (length(args) >= 1) args[1] else "precios_desafio3.csv"
carpeta <- if (length(args) >= 2) args[2] else "salida"
rf      <- if (length(args) >= 3) as.numeric(args[3]) else 0.05
dir.create(carpeta, showWarnings = FALSE, recursive = TRUE)

# rf robusto: si llega como "0,03" o "3%" (as.numeric da NA), se interpreta igual
if (length(args) >= 3 && is.na(rf)) {
  rf_txt <- gsub(",", ".", trimws(args[3]), fixed = TRUE)
  rf <- suppressWarnings(as.numeric(sub("%", "", rf_txt, fixed = TRUE)))
  if (grepl("%", rf_txt, fixed = TRUE)) rf <- rf / 100
}
if (is.na(rf)) rf <- 0.05

DIAS_ANIO   <- 252      # anualización de retornos y volatilidad
DIAS_CALEND <- 365.25   # años = días calendario / 365,25
VENTANA     <- 252      # filas de R usadas en cada rebalanceo del backtest
COSTO       <- 0.001    # 10 pb por unidad transada

# ---- 1. Leer y limpiar (pieza 1: su desafío 2) ------------------------------
# Pieza 1 del desafío 2, corregida con la pauta: el formato se detecta en el
# archivo (separador, decimal, fecha), nunca por el nombre.
leer_precios <- function(archivo) {
  lineas <- readLines(archivo, warn = FALSE, encoding = "UTF-8")
  lineas[1] <- sub("^﻿", "", lineas[1])                   # BOM de Excel
  if (!all(validUTF8(lineas))) lineas <- iconv(lineas, from = "latin1", to = "UTF-8")
  lineas <- lineas[nzchar(trimws(lineas))]                      # sin líneas vacías

  # Separador: el que más aparece en el encabezado (";" = chileno)
  n_pyc <- lengths(regmatches(lineas[1], gregexpr(";", lineas[1], fixed = TRUE)))
  n_com <- lengths(regmatches(lineas[1], gregexpr(",", lineas[1], fixed = TRUE)))
  sep <- if (n_pyc > n_com) ";" else ","

  crudo <- read.table(text = lineas, sep = sep, header = TRUE,
                      colClasses = "character", check.names = FALSE,   # "BANCO SUR" no pasa a "BANCO.SUR"
                      quote = "\"", comment.char = "", strip.white = TRUE, fill = TRUE,
                      na.strings = c("", "NA", "NaN", "-", "null", "#N/A"), encoding = "UTF-8")
  nombres <- names(crudo)[-1]
  Encoding(nombres) <- "UTF-8"
  util    <- !(trimws(nombres) == "" & sapply(crudo[-1], function(x) all(is.na(x))))  # columna vacía final
  nombres <- trimws(nombres[util])

  # Fechas aaaa-mm-dd o dd-mm-aaaa (también con "/" o "."), fila a fila
  f_txt <- gsub("[/.]", "-", sub("[ T].*$", "", trimws(crudo[[1]])))
  fecha <- as.Date(rep(NA_character_, length(f_txt)))
  es_iso <- grepl("^[0-9]{4}-[0-9]{1,2}-[0-9]{1,2}$", f_txt)
  es_cl  <- grepl("^[0-9]{1,2}-[0-9]{1,2}-[0-9]{4}$", f_txt)
  fecha[es_iso] <- as.Date(f_txt[es_iso], format = "%Y-%m-%d")
  fecha[es_cl]  <- as.Date(f_txt[es_cl],  format = "%d-%m-%Y")
  if (all(is.na(fecha))) stop("Formato de fecha no reconocido")

  # Precios: en formato chileno "." es miles y "," decimal
  txt <- as.matrix(crudo[-1])[, util, drop = FALSE]
  txt <- gsub("[$  ]", "", txt)
  if (sep == ";" && any(grepl(",", txt, fixed = TRUE))) {
    txt <- gsub(".", "", txt, fixed = TRUE)
    txt <- gsub(",", ".", txt, fixed = TRUE)
  } else if (sep == ",") {
    txt <- gsub(",", "", txt, fixed = TRUE)
  }
  P <- matrix(suppressWarnings(as.numeric(txt)), nrow = nrow(txt), dimnames = list(NULL, nombres))
  P[!is.na(P) & P <= 0] <- NA                                    # un precio <= 0 no es válido

  ok <- !is.na(fecha)
  fecha <- fecha[ok]; P <- P[ok, , drop = FALSE]

  # Orden estable por fecha y, ante fechas repetidas, se conserva la PRIMERA (como la pauta)
  o <- order(fecha); fecha <- fecha[o]; P <- P[o, , drop = FALSE]
  dup <- duplicated(fecha); fecha <- fecha[!dup]; P <- P[!dup, , drop = FALSE]
  list(fecha = fecha, P = P, sep = sep, n_dup = sum(dup))
}

# Splits: si P_t / P_anterior_disponible * k está a ±5 % de 1 (k = 2..5) es un split k:1
# y TODOS los precios anteriores se dividen por k. Soporta varios splits por activo.
# Se ajusta ANTES de rellenar faltantes.
ajustar_splits <- function(p, tol = 0.05, ks = 2:5) {
  idx <- which(!is.na(p))
  if (length(idx) < 2) return(p)
  v <- p[idx]
  ratio <- v[-1] / v[-length(v)]
  k_vec <- rep(1, length(ratio))
  for (k in ks) k_vec[abs(ratio * k - 1) <= tol + 1e-12] <- k
  p[idx] <- v / c(rev(cumprod(rev(k_vec))), 1)      # divisor = producto de los splits posteriores
  p
}

# Último precio disponible (LOCF); los NA iniciales quedan NA
locf <- function(x) { ok <- !is.na(x); id <- cumsum(ok); id[id == 0] <- NA; x[ok][id] }

datos <- leer_precios(entrada)
fecha <- datos$fecha
act   <- colnames(datos$P)                         # nunca se escriben los nombres a mano
N     <- length(act)
P     <- sapply(seq_len(N), function(j) locf(ajustar_splits(datos$P[, j])))
P     <- matrix(P, ncol = N, dimnames = list(NULL, act))

# ---- 2. Retornos diarios en los días en que TODOS los activos tienen dato ---
Rall <- P[-1, , drop = FALSE] / P[-nrow(P), , drop = FALSE] - 1   # retorno simple
completo <- apply(is.finite(Rall), 1, all)
R  <- Rall[completo, , drop = FALSE]
fR <- fecha[-1][completo]                           # fecha de cada fila de R
nR <- nrow(R)
if (nR < 3) stop("Muy pocos días con datos completos")

# ---- Funciones de cartera ----------------------------------------------------
w_minvar <- function(S) { x <- solve(S, rep(1, ncol(S))); x / sum(x) }
w_maxsharpe <- function(S, mu, rf) { x <- solve(S, mu - rf); x / sum(x) }
w_invvol <- function(Rv) { s <- apply(Rv, 2, sd); (1 / s) / sum(1 / s) }

# Paridad de riesgo: minimiza 1/2 y'Sy - (1/N) sum(ln y), y > 0, y w = y / sum(y).
# Descenso por coordenadas: cada y_i resuelve S_ii y_i^2 + b_i y_i - 1/N = 0 (raíz positiva).
# El problema es estrictamente convexo, así que converge a la solución única.
w_erc <- function(S, tol = 1e-14, maxit = 100000) {
  n <- ncol(S)
  y <- 1 / sqrt(diag(S)); y <- y / sqrt(sum(y * (S %*% y)))   # partida: inversa de la vol.
  for (it in seq_len(maxit)) {
    y_old <- y
    for (i in seq_len(n)) {
      b <- sum(S[i, -i] * y[-i])
      a <- S[i, i]
      y[i] <- (-b + sqrt(b^2 + 4 * a / n)) / (2 * a)
    }
    if (max(abs(y - y_old) / y) < tol) break
  }
  w <- y / sum(y)
  cr <- w * (S %*% w) / as.numeric(t(w) %*% S %*% w)
  if (max(abs(cr - 1 / n)) > 1e-8) warning("ERC: contribuciones al riesgo no convergieron")
  setNames(as.numeric(w), colnames(S))
}
contrib_riesgo <- function(w, S) as.numeric(w * (S %*% w) / as.numeric(t(w) %*% S %*% w))

# Métricas (como en el desafío 2) + caída máxima con W0 = 1
metricas <- function(rp, anios, rf) {
  vol <- sd(rp) * sqrt(DIAS_ANIO)
  W   <- c(1, cumprod(1 + rp))                       # riqueza, incluye W0 = 1
  c(cagr   = prod(1 + rp)^(1 / anios) - 1,
    vol    = vol,
    sharpe = (mean(rp) * DIAS_ANIO - rf) / vol,
    mdd    = max(1 - W / cummax(W)))
}

# ---- 3. Dentro de muestra: mínima varianza, máximo Sharpe, 1/N, inversa de la volatilidad
#         y paridad de riesgo (ERC). Métricas: cagr, vol, sharpe y caída máxima (mdd)
mu <- colMeans(R) * DIAS_ANIO
S  <- cov(R) * DIAS_ANIO
W_IS <- list(MINVAR    = w_minvar(S),
             MAXSHARPE = w_maxsharpe(S, mu, rf),
             EW        = setNames(rep(1 / N, N), act),
             INVVOL    = w_invvol(R),
             ERC       = w_erc(S))
anios_IS <- as.numeric(fR[nR] - fR[1]) / DIAS_CALEND
met_IS <- t(sapply(W_IS, function(w) metricas(as.numeric(R %*% w), anios_IS, rf)))

# ---- 4. Backtest fuera de muestra (mensual, ventana de 252 días): MINVAR, EW, INVVOL y ERC
#         Además: rotación promedio y Sharpe neto con costo de 0,1% por unidad transada
mes     <- format(fR, "%Y-%m")
fin_mes <- which(mes != c(mes[-1], ""))              # último día de R de cada mes
reb     <- fin_mes[fin_mes >= VENTANA & fin_mes < nR] # >= 252 filas y nunca el último día de R

estimar <- function(t) {                              # SOLO usa R[(t-251):t, ]
  Rv <- R[(t - VENTANA + 1):t, , drop = FALSE]
  Sv <- cov(Rv) * DIAS_ANIO
  list(MINVAR    = w_minvar(Sv),
       MAXSHARPE = w_maxsharpe(Sv, colMeans(Rv) * DIAS_ANIO, rf),
       EW        = setNames(rep(1 / N, N), act),
       INVVOL    = w_invvol(Rv),
       ERC       = w_erc(Sv))
}

bt_nombres <- c("MINVAR", "EW", "INVVOL", "ERC")
if (length(reb) >= 1) {
  pesos_reb <- lapply(reb, estimar)                   # una lista de pesos por rebalanceo
  ini <- reb + 1                                      # primer día de cada período
  fin <- c(reb[-1], nR)                               # hasta el próximo rebalanceo, incluido
  anios_BT <- as.numeric(fR[nR] - fR[reb[1]]) / DIAS_CALEND

  backtest <- function(k) {
    rp <- numeric(0); T_j <- numeric(length(reb)); w_prev <- rep(0, N)   # primer rebalanceo: desde caja
    for (j in seq_along(reb)) {
      w <- pesos_reb[[j]][[k]]
      T_j[j] <- sum(abs(w - w_prev)); w_prev <- w
      rp <- c(rp, as.numeric(R[ini[j]:fin[j], , drop = FALSE] %*% w))
    }
    neto <- rp
    pos  <- cumsum(c(1, fin - ini + 1))[seq_along(reb)]   # posición del primer día de cada período
    neto[pos] <- neto[pos] - COSTO * T_j
    m <- metricas(rp, anios_BT, rf)
    c(m, rotacion = if (length(T_j) > 1) mean(T_j[-1]) else 0,
      sharpe_neto = metricas(neto, anios_BT, rf)[["sharpe"]])
  }
  met_BT <- t(sapply(bt_nombres, backtest))
  W_BT1  <- pesos_reb[[1]]
} else {                                              # menos de 252 filas: no hay backtest
  warning("No hay ningún cierre de mes con 252 filas: el backtest queda en NA")
  met_BT <- matrix(NA_real_, 4, 6, dimnames = list(bt_nombres,
                   c("cagr", "vol", "sharpe", "mdd", "rotacion", "sharpe_neto")))
  W_BT1  <- lapply(W_IS, function(w) w * NA)
}

# ---- 5. Escribir la salida (no cambie el formato) ---------------------------
# pesos.csv    : columnas cartera, activo, peso
#                carteras IS_MINVAR, IS_MAXSHARPE, IS_INVVOL, IS_ERC,
#                BT1_MINVAR, BT1_MAXSHARPE, BT1_INVVOL, BT1_ERC
# metricas.csv : columnas cartera, cagr, vol, sharpe, mdd, rotacion, sharpe_neto
#                carteras IS_MINVAR, IS_MAXSHARPE, IS_EW, IS_INVVOL, IS_ERC,
#                         BT_MINVAR, BT_EW, BT_INVVOL, BT_ERC
#                (en las IS_ deje rotacion y sharpe_neto vacías: NA)
cp <- c("MINVAR", "MAXSHARPE", "INVVOL", "ERC")
pesos <- rbind(
  do.call(rbind, lapply(cp, function(k) data.frame(cartera = paste0("IS_", k),  activo = act, peso = as.numeric(W_IS[[k]])))),
  do.call(rbind, lapply(cp, function(k) data.frame(cartera = paste0("BT1_", k), activo = act, peso = as.numeric(W_BT1[[k]])))))

ci <- c("MINVAR", "MAXSHARPE", "EW", "INVVOL", "ERC")
metricas_df <- rbind(
  data.frame(cartera = paste0("IS_", ci), met_IS[ci, , drop = FALSE], rotacion = NA, sharpe_neto = NA),
  data.frame(cartera = paste0("BT_", bt_nombres), met_BT[bt_nombres, , drop = FALSE]))
rownames(metricas_df) <- NULL
metricas_df <- metricas_df[c("cartera", "cagr", "vol", "sharpe", "mdd", "rotacion", "sharpe_neto")]

write.csv(pesos,       file.path(carpeta, "pesos.csv"),    row.names = FALSE, fileEncoding = "UTF-8")
write.csv(metricas_df, file.path(carpeta, "metricas.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---- Resumen en consola (no afecta la salida) --------------------------------
cat(sprintf("Archivo: %s | %s | %d activos | rf = %.4f\n", entrada,
            if (datos$sep == ";") "chileno" else "internacional", N, rf))
cat(sprintf("R: %d filas completas (%s a %s) | fechas repetidas eliminadas: %d\n",
            nR, format(fR[1]), format(fR[nR]), datos$n_dup))
if (length(reb)) cat(sprintf("Backtest: %d rebalanceos, el primero el %s (fila %d de R)\n",
                             length(reb), format(fR[reb[1]]), reb[1]))
cat(sprintf("Máx. |CR_i - 1/N| de IS_ERC: %.2e\n", max(abs(contrib_riesgo(W_IS$ERC, S) - 1 / N))))
print(transform(metricas_df, cagr = round(100 * cagr, 2), vol = round(100 * vol, 2),
                sharpe = round(sharpe, 3), mdd = round(100 * mdd, 2),
                rotacion = round(100 * rotacion, 2), sharpe_neto = round(sharpe_neto, 3)),
      row.names = FALSE)
