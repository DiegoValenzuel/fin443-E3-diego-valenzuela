# =============================================================================
# Desafío 4 - Pieza 3 de la maqueta: riesgo de una cartera regional con datos crudos
# Nombre: Diego Valenzuela   RUT: 21332577-9
# Uso: Rscript desafio4.R   (en la carpeta con los 7 archivos de datos y SU cartera.csv)
# Salidas: riesgo.csv (31 filas), calidad_datos.csv (9 filas) y backtest.csv
# No use setwd() ni rutas de su computador: lea y escriba en la carpeta actual.
# R base, sin paquetes. Sin bucles sobre las filas de precios (todo vectorizado).
# =============================================================================
options(stringsAsFactors = FALSE, warn = 1)
t_inicio <- Sys.time()
msg <- function(...) cat(sprintf("[%5.0f s] ", as.numeric(difftime(Sys.time(), t_inicio, units = "secs"))), ..., "\n", sep = "")

prm  <- read.csv("parametros_riesgo.csv", colClasses = c(inicio = "character"))   # 'par' tapaba graphics::par
cart <- read.csv("cartera.csv", colClasses = c("character", "numeric"))           # sus 20 filas de carteras_D4.csv
names(cart) <- c("id", "peso")
cart$id <- trimws(cart$id)
alfa    <- as.numeric(prm$alfa)
v       <- as.integer(prm$ventana)
inicio  <- as.Date(prm$inicio)
lambda  <- as.numeric(prm$lambda)
g_a     <- as.numeric(prm$garch_alfa)
g_b     <- as.numeric(prm$garch_beta)

# -----------------------------------------------------------------------------
# Utilidades de lectura (formato detectado en cada archivo, no supuesto)
# -----------------------------------------------------------------------------
# Separador = el más frecuente en el encabezado; ';' implica formato chileno (coma decimal, punto de miles).
sep_de <- function(archivo) {
  h <- readLines(archivo, n = 1, warn = FALSE)
  h <- sub("^﻿", "", h)                       # BOM de Excel, si lo hay
  if (lengths(regmatches(h, gregexpr(";", h))) >= lengths(regmatches(h, gregexpr(",", h)))) ";" else ","
}
encabezado <- function(archivo, sep) {
  h <- sub("^﻿", "", readLines(archivo, n = 1, warn = FALSE))
  tolower(trimws(gsub('"', "", strsplit(h, sep, fixed = TRUE)[[1]])))
}
# Número desde texto: con formato chileno se quitan los puntos de miles y la coma pasa a punto.
a_num <- function(x, chileno) {
  x <- trimws(x)
  if (chileno) { x <- gsub(".", "", x, fixed = TRUE); x <- sub(",", ".", x, fixed = TRUE) }
  as.numeric(x)
}
# Fecha desde texto: se detecta el formato en los valores únicos (aaaa-mm-dd, dd-mm-aaaa o dd/mm/aaaa).
a_fecha <- function(x) {
  u <- unique(x)
  fmt <- if (all(grepl("^\\d{4}-\\d{1,2}-\\d{1,2}$", u))) "%Y-%m-%d" else
         if (all(grepl("^\\d{1,2}/\\d{1,2}/\\d{4}$", u))) "%d/%m/%Y" else
         if (all(grepl("^\\d{1,2}-\\d{1,2}-\\d{4}$", u))) "%d-%m-%Y" else
         if (all(grepl("^\\d{4}/\\d{1,2}/\\d{1,2}$", u))) "%Y/%m/%d" else NA
  if (is.na(fmt)) stop("Formato de fecha no reconocido, ej.: ", u[1])
  du <- as.Date(u, fmt)
  if (anyNA(du)) stop("Fechas inválidas, ej.: ", u[is.na(du)][1])
  du[match(x, u)]
}
# Tabla chica: todo como texto y después se convierte.
leer_chico <- function(archivo) {
  s <- sep_de(archivo)
  d <- read.table(archivo, sep = s, header = TRUE, colClasses = "character", quote = "\"", na.strings = character(0),
                  comment.char = "", strip.white = TRUE, check.names = FALSE, encoding = "UTF-8")
  names(d) <- tolower(trimws(sub("^﻿", "", names(d))))
  attr(d, "chileno") <- (s == ";")
  d
}
# Precios (millones de filas): scan() solo con las columnas necesarias. El precio se lee
# como número directamente (rápido y sin llenar la memoria de textos); si trae puntos de miles,
# se relee como texto y se limpia.
leer_precios <- function(archivo, bolsa) {
  s <- sep_de(archivo); h <- encabezado(archivo, s); chileno <- (s == ";")
  col <- function(cands) { i <- match(cands, h); i <- i[!is.na(i)][1]
                           if (is.na(i)) stop(archivo, ": falta una de las columnas ", paste(cands, collapse = "/")); i }
  i_f <- col(c("fecha", "date")); i_t <- col(c("ticker")); i_p <- col(c("cierre", "close", "precio", "price"))
  i_v <- col(c("version", "versión"))
  what <- rep(list(NULL), length(h))
  what[[i_f]] <- ""; what[[i_t]] <- ""; what[[i_p]] <- 0; what[[i_v]] <- 0
  x <- tryCatch(scan(archivo, what = what, sep = s, dec = if (chileno) "," else ".", skip = 1,
                     quiet = TRUE, na.strings = character(0), strip.white = TRUE, quote = "\""),
                error = function(e) NULL)
  if (is.null(x)) {                                    # p. ej. "1.234,56": se relee como texto
    what[[i_p]] <- ""
    x <- scan(archivo, what = what, sep = s, skip = 1, quiet = TRUE, na.strings = character(0),
              strip.white = TRUE, quote = "\"")
    x[[i_p]] <- a_num(x[[i_p]], chileno)
  }
  list(fecha = a_fecha(x[[i_f]]), ticker = x[[i_t]], precio = x[[i_p]],          # strip.white ya quitó espacios
       version = x[[i_v]], bolsa = bolsa)
}

# -----------------------------------------------------------------------------
# 1. LEER
# -----------------------------------------------------------------------------
maestro <- leer_chico("maestro_emisores.csv")
maestro$ticker <- trimws(maestro$ticker); maestro$bolsa <- toupper(trimws(maestro$bolsa))
maestro$desde  <- a_fecha(maestro$desde)
maestro$hasta  <- a_fecha(maestro$hasta)               # 9999-12-31 = vigente
msg("maestro: ", nrow(maestro), " filas, ", length(unique(maestro$id)), " emisores")

scl <- leer_precios("precios_SCL.csv", "SCL"); msg("precios_SCL: ", length(scl$fecha), " filas")
nyc <- leer_precios("precios_NYC.csv", "NYC"); msg("precios_NYC: ", length(nyc$fecha), " filas")
FILAS_SCL <- length(scl$fecha); FILAS_NYC <- length(nyc$fecha)

tcd <- leer_chico("tipo_cambio.csv")
tc  <- data.frame(fecha = a_fecha(tcd[[1]]), x = a_num(tcd[[2]], attr(tcd, "chileno")))
tc  <- tc[!is.na(tc$x) & tc$x > 0, ]
tc  <- tc[order(tc$fecha), ]

evd <- leer_chico("eventos_corporativos.csv")
ev  <- data.frame(ticker = trimws(evd$ticker), fecha = a_fecha(evd$fecha),
                  tipo = toupper(trimws(evd$tipo)), valor = a_num(evd$valor, attr(evd, "chileno")))

sal <- leer_chico("salidas_de_bolsa.csv")
sal <- data.frame(id = trimws(sal$id), ultimo = a_fecha(sal$ultimo_dia),
                  rfinal = a_num(sal$retorno_final, attr(sal, "chileno")))

# -----------------------------------------------------------------------------
# 2. LIMPIAR
# -----------------------------------------------------------------------------
# Días hábiles del fondo: TODAS las fechas que aparecen en cualquiera de los dos archivos de precios
# (antes de cualquier filtro). Cada fecha se reemplaza por su posición en U (entero).
U <- sort(unique(c(unique(scl$fecha), unique(nyc$fecha))))
nU <- length(U); DIAS_FONDO <- nU

ids <- sort(unique(maestro$id))                         # cada emisor -> código entero
id_cod <- function(x) match(x, ids)

# Ticker -> id según vigencia (desde <= fecha <= hasta). Vectorizado: para cada fila se prueban
# las k filas del maestro que comparten ticker (k casi siempre 1; > 1 si el ticker se reutilizó).
asignar_id <- function(ticker, fecha, mae) {
  mae <- mae[order(mae$ticker, mae$desde), ]
  pos1 <- match(ticker, mae$ticker)                     # primera fila del maestro con ese ticker
  nk   <- tabulate(match(mae$ticker, unique(mae$ticker)))[match(mae$ticker, unique(mae$ticker))]
  out  <- rep(NA_integer_, length(ticker))
  maxk <- if (nrow(mae)) max(nk) else 0
  for (j in seq_len(maxk) - 1L) {                       # bucle sobre k (1 o 2 vueltas), no sobre filas
    cand <- pos1 + j
    ok <- !is.na(pos1) & is.na(out) & j < nk[pos1]
    ok[ok] <- fecha[ok] >= mae$desde[cand[ok]] & fecha[ok] <= mae$hasta[cand[ok]]
    out[ok] <- id_cod(mae$id[cand[ok]])
  }
  out
}

limpiar <- function(p) {
  n0  <- length(p$fecha)
  d   <- match(p$fecha, U)                              # día del fondo (entero)
  tk  <- match(p$ticker, unique(p$ticker))
  # Filas corregidas: por par fecha-ticker manda la versión más alta (el orden del archivo no importa).
  key <- tk * (nU + 1) + d
  o   <- order(key, -p$version)
  dup <- c(FALSE, diff(key[o]) == 0)
  keep <- o[!dup]
  ndup <- sum(dup)
  # Ticker -> id (se usa el maestro de la misma bolsa).
  mae <- maestro[maestro$bolsa == p$bolsa, ]
  id  <- asignar_id(p$ticker[keep], p$fecha[keep], mae)
  sin_id <- sum(is.na(id))
  list(id = id, d = d[keep], precio = p$precio[keep], bolsa = p$bolsa, ndup = ndup, sin_id = sin_id)
}
a <- limpiar(scl); rm(scl)
b <- limpiar(nyc); rm(nyc); invisible(gc())
PARES_DUPLICADOS <- a$ndup + b$ndup
msg("duplicados: ", PARES_DUPLICADOS, " | filas sin emisor vigente: ", a$sin_id + b$sin_id)

# -----------------------------------------------------------------------------
# 3. CRUZAR
# -----------------------------------------------------------------------------
# Tipo de cambio: para cada día del fondo, el último valor disponible en esa fecha o antes (LOCF).
DIAS_FONDO_SIN_TC <- sum(!(U %in% tc$fecha))
i_tc <- findInterval(as.numeric(U), as.numeric(tc$fecha))
fxU  <- ifelse(i_tc > 0, tc$x[pmax(i_tc, 1)], NA_real_)
if (anyNA(fxU)) {                                       # días antes del primer dato: no hay "anterior"
  warning(sum(is.na(fxU)), " días del fondo antes del primer tipo de cambio: se usa el primer valor disponible")
  fxU[is.na(fxU)] <- tc$x[1]
}

# Panel largo de ambas bolsas (solo filas con emisor vigente)
pan <- data.frame(id = c(a$id, b$id), d = c(a$d, b$d), p = c(a$precio, b$precio),
                  scl = c(rep(TRUE, length(a$id)), rep(FALSE, length(b$id))))
rm(a, b); pan <- pan[!is.na(pan$id) & !is.na(pan$p), ]

# Salidas de bolsa: las filas posteriores a ultimo_dia no cuentan.
sal <- sal[!is.na(id_cod(sal$id)), ]
ult <- rep(NA_real_, length(ids)); ult[id_cod(sal$id)] <- as.numeric(sal$ultimo)
post <- !is.na(ult[pan$id]) & as.numeric(U[pan$d]) > ult[pan$id]
FILAS_POST_SALIDA <- sum(post)
pan <- pan[!post, ]
msg("filas posteriores a la salida: ", FILAS_POST_SALIDA)

# Tipo de cambio de la fecha de cada fila (1 en Nueva York)
pan$x <- ifelse(pan$scl, fxU[pan$d], 1)

# Eventos: ticker vigente en la fecha -> id; se agregan por (id, día): k = producto de splits,
# D = suma de dividendos (en la moneda de su bolsa).
ev$idc <- asignar_id(ev$ticker, ev$fecha, maestro)
ev$d   <- match(ev$fecha, U)
idc_cart <- id_cod(cart$id)
if (anyNA(idc_cart)) warning("cartera.csv tiene ids que no están en el maestro: ", paste(cart$id[is.na(idc_cart)], collapse = ", "))
es_split <- ev$tipo == "SPLIT"; es_div <- ev$tipo %in% c("DIVIDENDO", "DIVIDEND")
SPLITS_CARTERA     <- sum(es_split & ev$idc %in% idc_cart)
DIVIDENDOS_CARTERA <- sum(es_div & ev$idc %in% idc_cart)
evu <- ev[!is.na(ev$idc) & !is.na(ev$d) & !is.na(ev$valor), ]
kE  <- evu[evu$tipo == "SPLIT", ];                  kE <- kE[kE$valor > 0, ]
dE  <- evu[evu$tipo %in% c("DIVIDENDO", "DIVIDEND"), ]
clave <- function(id, d) as.numeric(id) * (nU + 1) + as.numeric(d)   # clave numérica única (emisor, día)
suma_por_clave <- function(k, x) { uk <- unique(k); list(k = uk, s = vapply(split(x, factor(match(k, uk), levels = seq_along(uk))), sum, 0)) }
cl_pan <- clave(pan$id, pan$d)
pan$k <- 1; pan$D <- 0
if (nrow(kE)) { a_k <- suma_por_clave(clave(kE$idc, kE$d), log(kE$valor))     # varios splits el mismo día: producto
                m <- match(cl_pan, a_k$k); pan$k[!is.na(m)] <- exp(a_k$s[m[!is.na(m)]]) }
if (nrow(dE)) { a_d <- suma_por_clave(clave(dE$idc, dE$d), dE$valor)
                m <- match(cl_pan, a_d$k); pan$D[!is.na(m)] <- a_d$s[m[!is.na(m)]] }
rm(cl_pan)

# Retorno total en USD entre filas consecutivas del mismo emisor:
#   r_t = ((P_t k_t + D_t) / X_t) / (P_t' / X_t') - 1, asignado al día t.
pan <- pan[order(pan$id, pan$d), ]
n_p  <- nrow(pan)
base <- pan$p / pan$x
pan$r <- ((pan$p * pan$k + pan$D) / pan$x) / c(NA, base[-n_p]) - 1
pan$r[c(TRUE, pan$id[-1] != pan$id[-n_p])] <- NA    # primera fila de cada emisor: sin retorno
ret <- pan[!is.na(pan$r), c("id", "d", "r")]
msg("retornos de emisores: ", nrow(ret))

# Salidas: retorno_final el primer día hábil del fondo posterior a ultimo_dia (después, caja = 0).
d_sal <- findInterval(as.numeric(sal$ultimo), as.numeric(U)) + 1L
okS   <- d_sal <= nU & !is.na(sal$rfinal)
ret <- rbind(ret, data.frame(id = id_cod(sal$id[okS]), d = d_sal[okS], r = sal$rfinal[okS]))

# Índice de mercado equiponderado: promedio de TODOS los emisores con retorno ese día (0 si ninguno).
suma_dia <- function(d, x) { s <- numeric(nU); g <- rowsum(x, as.integer(d)); s[as.integer(rownames(g))] <- g[, 1]; s }
cnt  <- tabulate(ret$d, nbins = nU)
suma <- suma_dia(ret$d, ret$r)
rmU <- ifelse(cnt > 0, suma / cnt, 0)

# Cartera: pesos fijos (rebalanceo diario); días sin fila del emisor -> retorno 0.
rc  <- ret[ret$id %in% idc_cart, ]
rc$w <- cart$peso[match(rc$id, idc_cart)]
rpU <- numeric(nU)
if (nrow(rc)) rpU <- suma_dia(rc$d, rc$w * rc$r)

sel   <- U >= inicio
fecha <- U[sel]; r <- rpU[sel]; rm_t <- rmU[sel]; L <- -r
n <- length(L)
msg("días de la muestra (>= inicio): ", n)
if (n <= v) stop("La muestra (", n, " días) no alcanza para una ventana de ", v)

# -----------------------------------------------------------------------------
# 4. RIESGO
# -----------------------------------------------------------------------------
z  <- qnorm(alfa)
qa <- function(x) quantile(x, alfa, names = FALSE, type = 7)   # interpolación lineal

# Toda la muestra
VAR_HIST   <- qa(L)
ES_HIST    <- mean(L[L >= VAR_HIST])
VAR_NORMAL <- -mean(r) + sd(r) * z
ES_NORMAL  <- -mean(r) + sd(r) * dnorm(z) / (1 - alfa)

# Backtest: t = v+1..n, siempre con las v pérdidas ANTERIORES (sin look-ahead)
tt <- (v + 1):n; Tn <- length(tt)
var_h <- es_h <- var_n <- numeric(Tn)
for (i in seq_len(Tn)) {
  W <- L[(tt[i] - v):(tt[i] - 1)]
  var_h[i] <- qa(W)
  es_h[i]  <- mean(W[W >= var_h[i]])
  var_n[i] <- mean(W) + sd(W) * z                     # = -mean(r) + s z
}
# RiskMetrics: sigma2_{v+1} = varianza muestral de r_1..r_v; luego EWMA
s2 <- rep(NA_real_, n); s2[v + 1] <- var(r[1:v])
# GARCH(1,1) con parámetros dados: omega = (1-a-b) sigma2_{v+1}
g2 <- rep(NA_real_, n); g2[v + 1] <- s2[v + 1]; omega <- (1 - g_a - g_b) * s2[v + 1]
if (v + 2 <= n) for (t in (v + 2):n) {
  s2[t] <- lambda * s2[t - 1] + (1 - lambda) * r[t - 1]^2
  g2[t] <- omega + g_a * r[t - 1]^2 + g_b * g2[t - 1]
}
var_rm <- z * sqrt(s2[tt]); var_g <- z * sqrt(g2[tt])
# FHS: e_s = L_s / sigma_s (RiskMetrics), s >= v+1; VaR_t = sigma_t * cuantil de e_{t-v..t-1}, t >= 2v+1
e <- rep(NA_real_, n); e[tt] <- L[tt] / sqrt(s2[tt])
var_f <- rep(NA_real_, Tn)
if (2 * v + 1 <= n) for (t in (2 * v + 1):n) var_f[t - v] <- sqrt(s2[t]) * qa(e[(t - v):(t - 1)])

Lb  <- L[tt]
I_h <- as.integer(Lb > var_h); I_n <- as.integer(Lb > var_n)
I_r <- as.integer(Lb > var_rm); I_g <- as.integer(Lb > var_g)
I_f <- ifelse(is.na(var_f), NA_integer_, as.integer(Lb > var_f))

# Kupiec y Christoffersen (clase 4), con 0*ln(0) = 0
xlog <- function(a, b) ifelse(a == 0, 0, a * log(b))
kupiec <- function(I) {
  Tt <- length(I); N <- sum(I); p <- 1 - alfa; ph <- N / Tt
  -2 * (xlog(Tt - N, 1 - p) + xlog(N, p) - xlog(Tt - N, 1 - ph) - xlog(N, ph))
}
christ_ind <- function(I) {
  a0 <- I[-length(I)]; a1 <- I[-1]
  n00 <- sum(a0 == 0 & a1 == 0); n01 <- sum(a0 == 0 & a1 == 1)
  n10 <- sum(a0 == 1 & a1 == 0); n11 <- sum(a0 == 1 & a1 == 1)
  p01 <- if (n00 + n01 > 0) n01 / (n00 + n01) else 0
  p11 <- if (n10 + n11 > 0) n11 / (n10 + n11) else 0
  pp  <- (n01 + n11) / (n00 + n01 + n10 + n11)
  l0 <- xlog(n00 + n10, 1 - pp) + xlog(n01 + n11, pp)
  l1 <- xlog(n00, 1 - p01) + xlog(n01, p01) + xlog(n10, 1 - p11) + xlog(n11, p11)
  -2 * (l0 - l1)
}
pruebas <- function(I) {
  I <- I[!is.na(I)]
  if (length(I) < 2) return(c(lr_uc = NA, p_uc = NA, lr_ind = NA, p_ind = NA, lr_cc = NA, p_cc = NA))
  uc <- kupiec(I); ind <- christ_ind(I); cc <- uc + ind
  c(lr_uc = uc, p_uc = pchisq(uc, 1, lower.tail = FALSE), lr_ind = ind,
    p_ind = pchisq(ind, 1, lower.tail = FALSE), lr_cc = cc, p_cc = pchisq(cc, 2, lower.tail = FALSE))
}
P_h <- pruebas(I_h); P_r <- pruebas(I_r); P_g <- pruebas(I_g); P_f <- pruebas(I_f)

# Backtest del ES (Acerbi y Székely, 2014): Z2 sobre el backtest histórico
ES_BT_Z2 <- sum(Lb * I_h / es_h) / (Tn * (1 - alfa)) - 1

# VaR del día siguiente (n+1)
s2_sig <- lambda * s2[n] + (1 - lambda) * r[n]^2
VAR_RM_SIGUIENTE    <- z * sqrt(s2_sig)
VAR_GARCH_SIGUIENTE <- z * sqrt(omega + g_a * r[n]^2 + g_b * g2[n])
VAR_FHS_SIGUIENTE   <- sqrt(s2_sig) * qa(e[(n - v + 1):n])

# Contra el mercado
RET_ACUM         <- prod(1 + r) - 1
RET_ACUM_MERCADO <- prod(1 + rm_t) - 1
BETA_MERCADO     <- cov(r, rm_t) / var(rm_t)
VAR_HIST_ACTIVO  <- qa(rm_t - r)

# -----------------------------------------------------------------------------
# 5. ESCRIBIR (punto decimal, coma como separador)
# -----------------------------------------------------------------------------
riesgo <- data.frame(
  metrica = c("VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL", "VAR_RM_SIGUIENTE", "VAR_GARCH_SIGUIENTE",
              "VAR_FHS_SIGUIENTE", "N_DIAS", "RET_ACUM", "BT_N_OBS", "BT_INCUMPL_HIST", "BT_INCUMPL_NORMAL",
              "BT_INCUMPL_RM", "BT_INCUMPL_GARCH", "KUPIEC_LR", "KUPIEC_PVALOR", "CHRIST_LR_IND",
              "CHRIST_PVALOR_IND", "CHRIST_LR_CC", "CHRIST_PVALOR_CC", "KUPIEC_PVALOR_RM", "CHRIST_PVALOR_CC_RM",
              "KUPIEC_PVALOR_GARCH", "CHRIST_PVALOR_CC_GARCH", "BT_N_OBS_FHS", "BT_INCUMPL_FHS",
              "KUPIEC_PVALOR_FHS", "ES_BT_Z2", "RET_ACUM_MERCADO", "BETA_MERCADO", "VAR_HIST_ACTIVO"),
  valor = unname(c(VAR_HIST, ES_HIST, VAR_NORMAL, ES_NORMAL, VAR_RM_SIGUIENTE, VAR_GARCH_SIGUIENTE,
              VAR_FHS_SIGUIENTE, n, RET_ACUM, Tn, sum(I_h), sum(I_n), sum(I_r), sum(I_g),
              P_h["lr_uc"], P_h["p_uc"], P_h["lr_ind"], P_h["p_ind"], P_h["lr_cc"], P_h["p_cc"],
              P_r["p_uc"], P_r["p_cc"], P_g["p_uc"], P_g["p_cc"],
              sum(!is.na(I_f)), sum(I_f, na.rm = TRUE), P_f["p_uc"], ES_BT_Z2,
              RET_ACUM_MERCADO, BETA_MERCADO, VAR_HIST_ACTIVO)))
write.csv(riesgo, "riesgo.csv", row.names = FALSE)

calidad <- data.frame(
  indicador = c("FILAS_SCL", "FILAS_NYC", "DIAS_FONDO", "PARES_DUPLICADOS", "EMISORES_CON_CAMBIO_TICKER",
                "DIAS_FONDO_SIN_TC", "FILAS_POST_SALIDA", "SPLITS_CARTERA", "DIVIDENDOS_CARTERA"),
  valor = c(FILAS_SCL, FILAS_NYC, DIAS_FONDO, PARES_DUPLICADOS,
            sum(tapply(maestro$ticker, maestro$id, function(x) length(unique(x))) > 1),
            DIAS_FONDO_SIN_TC, FILAS_POST_SALIDA, SPLITS_CARTERA, DIVIDENDOS_CARTERA))
write.csv(calidad, "calidad_datos.csv", row.names = FALSE)

backtest <- data.frame(fecha = format(fecha[tt], "%Y-%m-%d"), perdida = Lb, var_hist = var_h, es_hist = es_h,
                       var_normal = var_n, var_rm = var_rm, var_garch = var_g, var_fhs = var_f,
                       incumpl_hist = I_h, incumpl_normal = I_n, incumpl_rm = I_r, incumpl_garch = I_g,
                       incumpl_fhs = I_f)
write.csv(backtest, "backtest.csv", row.names = FALSE, na = "")

msg("listo: riesgo.csv, calidad_datos.csv y backtest.csv")
print(riesgo, digits = 8, row.names = FALSE)
