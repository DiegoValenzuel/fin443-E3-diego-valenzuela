# =============================================================================
# Cartera de mínima varianza para el Comité de Inversiones — VERSIÓN AUDITADA (E1, variante 23)
# Original: analista junior (código generado con ayuda de IA). Corregido en la auditoría E1.
# Lee de esta carpeta: panel_E1.csv, salidas_de_bolsa.csv, ficha_universo.csv y parametros.csv.
# Escribe: resultados.csv (CAGR, VOL, SHARPE, BETA, PESO_SOBRE_LIMITE, DIAS_LIQUIDAR_MAX)
#          y pesos.csv (id, peso de la cartera del último rebalanceo).
# Correcciones (detalle en hallazgos_E1.txt):
#   [C1] El panel se pasa una sola vez a matrices fecha x emisor (el original no terminaba).
#   [C2] Retornos con precio x acciones (capitalización), no con la regla "k:1 con margen de 5 %".
#   [C3] Universo completo de la ficha, incluidos los que dejaron de transar (sin sesgo de supervivencia).
#   [C4] Elegibles: volumen > 0 en al menos min_dias_transados de los días de la ventana.
#   [C5] Salidas de bolsa: retorno final el día hábil siguiente al último día; después, caja.
#   [C6] Sharpe con la tasa libre de riesgo anual (el original restaba la tasa diaria).
#   [C7] Liquidez de la cartera final: días para liquidar y peso sobre el límite del mandato.
# =============================================================================
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable())
  try(setwd(dirname(rstudioapi::getSourceEditorContext()$path)), silent = TRUE)
t0 <- Sys.time()

# ---- Parámetros (todo sale del archivo) --------------------------------------
p <- read.csv("parametros.csv")
rf_anual  <- p$rf_anual            # [C6] se usa la tasa anual en el Sharpe
n_cartera <- p$n_cartera
ventana   <- p$ventana
min_tr    <- p$min_dias_transados  # [C4] fracción mínima de días con volumen > 0
lim_dias  <- p$limite_dias         # [C7]
part      <- p$participacion       # [C7]
monto     <- p$monto_usd           # [C7]
DIAS_ADV  <- 63                    # [C7] ADV de los últimos 63 días hábiles (fijado por el mandato)

# ---- Lectura del panel -------------------------------------------------------
# data.table::fread si está instalado (mucho más rápido); si no, read.table de R base.
if (requireNamespace("data.table", quietly = TRUE)) {
  d <- data.table::fread("panel_E1.csv", sep = ";", dec = ",", header = TRUE,
                         colClasses = list(character = c("fecha", "id"),
                                           numeric = c("precio", "acciones", "volumen")),
                         integer64 = "double", data.table = FALSE, showProgress = FALSE)
} else {
  d <- read.table("panel_E1.csv", sep = ";", dec = ",", header = TRUE,
                  colClasses = c("character", "character", "numeric", "numeric", "numeric"))
}
d <- d[order(d$id, d$fecha, method = "radix"), c("fecha", "id", "precio", "acciones", "volumen")]
rownames(d) <- NULL
universo <- as.character(read.csv("ficha_universo.csv", colClasses = "character")$id)

fechas <- sort(unique(d$fecha), method = "radix")     # fechas ISO aaaa-mm-dd: orden de texto = orden temporal
nT <- length(fechas)
tt <- match(d$fecha, fechas)                          # índice de fecha de cada fila
n  <- nrow(d)
mismo <- c(FALSE, d$id[-1] == d$id[-n])               # la fila anterior es del mismo emisor

# ---- [C2] Retornos con capitalización (precio x acciones) --------------------
# En un split el precio cae a 1/k y las acciones suben k veces: la capitalización no salta.
cap <- d$precio * d$acciones
caplag <- c(NA_real_, cap[-n])
ret <- cap / caplag - 1
ret[!mismo] <- NA_real_

# ---- Índice de mercado ponderado por capitalización, con todo el panel -------
# Misma definición del script original (cap de ayer x retorno de hoy), ahora vectorizada.
ok <- mismo & c(FALSE, tt[-1] == tt[-n] + 1L) & !is.na(ret)
num <- rowsum(caplag[ok] * ret[ok], tt[ok])
den <- rowsum(caplag[ok], tt[ok])
indice <- rep(NA_real_, nT)
indice[as.integer(rownames(num))] <- num[, 1] / den[, 1]
indice[1] <- NA_real_

# ---- [C1] Matrices fecha x emisor del universo (una sola vez) ----------------
# [C3] Se usa la ficha completa: no se filtra por "precio vigente" en la última fecha.
U  <- length(universo)
iu <- match(d$id, universo)
k  <- which(!is.na(iu))
R <- matrix(NA_real_, nT, U); R[cbind(tt[k], iu[k])] <- ret[k]          # retornos
V <- matrix(0,        nT, U); V[cbind(tt[k], iu[k])] <- d$volumen[k]    # volumen (0 si no hay fila)
P <- matrix(NA_real_, nT, U); P[cbind(tt[k], iu[k])] <- d$precio[k]     # precio
V[is.na(V)] <- 0
rm(d, cap, caplag, ret, ok, iu, k, mismo); invisible(gc())

# ---- [C5] Salidas de bolsa: retorno final el día hábil siguiente al último día
s <- read.table("salidas_de_bolsa.csv", sep = ";", dec = ",", header = TRUE,
                colClasses = c("character", "character", "character", "numeric"))
EX <- matrix(0, nT, U)
js <- match(s$id, universo)
ts <- match(s$ultimo_dia, fechas) + 1L
okx <- !is.na(js) & !is.na(ts) & ts <= nT
EX[cbind(ts[okx], js[okx])] <- s$retorno_final[okx]
# Después de ese día el emisor no tiene filas: su retorno queda en 0 (el peso queda en caja).

# ---- Backtest: rebalanceo al cierre de cada mes ------------------------------
mes <- substr(fechas, 1, 7)
fin_mes <- which(c(mes[-1] != mes[-nT], FALSE))
reb <- fin_mes[fin_mes > ventana]
rp <- vector("list", length(reb)); fp <- vector("list", length(reb))
for (j in seq_along(reb)) {
  t <- reb[j]; hasta <- if (j < length(reb)) reb[j + 1] else nT
  win <- (t - ventana + 1):t
  X <- R[win, , drop = FALSE]
  # Elegibles: historia completa en la ventana y [C4] volumen > 0 en >= min_tr de los días
  eleg <- which(colSums(is.na(X)) == 0 & colMeans(V[win, , drop = FALSE] > 0) >= min_tr)
  vols <- apply(X[, eleg, drop = FALSE], 2, sd)
  sel <- eleg[order(vols)[seq_len(min(n_cartera, length(eleg)))]]    # los de menor volatilidad
  S <- cov(X[, sel, drop = FALSE])
  w <- solve(S, rep(1, length(sel))); w[w < 0] <- 0; w <- w / sum(w)   # sin ventas cortas
  hold <- (t + 1):hasta
  Rh <- R[hold, sel, drop = FALSE]; Rh[is.na(Rh)] <- 0                 # sin fila: caja
  Rh <- Rh + EX[hold, sel, drop = FALSE]                               # [C5] retorno final
  rp[[j]] <- as.vector(Rh %*% w); fp[[j]] <- hold
}
rp <- unlist(rp); fp <- unlist(fp)

# ---- Métricas (definiciones del script; [C6] Sharpe con rf anual) ------------
ix   <- indice[fp]
anos <- as.numeric(as.Date(fechas[max(fp)]) - as.Date(fechas[reb[1]])) / 365.25
vol  <- sd(rp) * sqrt(252)

# ---- [C7] Liquidez de la cartera final ---------------------------------------
# días = peso x monto / (participación x ADV); ADV = promedio de precio x volumen de los
# últimos 63 días hábiles del panel (días sin transacciones o sin fila cuentan como cero).
ult <- (nT - DIAS_ADV + 1):nT
PV  <- P[ult, sel, drop = FALSE] * V[ult, sel, drop = FALSE]; PV[is.na(PV)] <- 0
adv <- colSums(PV) / DIAS_ADV
dias <- w * monto / (part * adv)
dias[w == 0] <- 0                                   # posición sin peso: nada que liquidar

resultado <- data.frame(
  metrica = c("CAGR", "VOL", "SHARPE", "BETA", "PESO_SOBRE_LIMITE", "DIAS_LIQUIDAR_MAX"),
  valor   = c(prod(1 + rp)^(1 / anos) - 1, vol, (mean(rp) * 252 - rf_anual) / vol,
              cov(rp, ix) / var(ix), sum(w[dias > lim_dias]), max(dias)))
write.csv(resultado, "resultados.csv", row.names = FALSE)
write.csv(data.frame(id = universo[sel], peso = w), "pesos.csv", row.names = FALSE)
print(resultado, digits = 6)
cat("Rebalanceos:", length(reb), "| tiempo:", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 2), "min\n")
