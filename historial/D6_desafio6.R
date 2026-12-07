# =============================================================================
# Desafío 6 - Pieza 5 de la maqueta: ¿habilidad o suerte? ¿Qué modelo de volatilidad pronostica mejor?
# Nombre: Diego Valenzuela   RUT: 21332577-9
# Uso: Rscript desafio6.R   (en la carpeta con las 6 bases del D4, SU cartera.csv, tbill_3m.csv y parametros_D6.csv)
# Salidas: resultados_D6.csv (25 filas) y calidad_D6.csv (4 filas)
# No use setwd() ni rutas de su computador: lea y escriba en la carpeta actual.
# R base, sin paquetes. El lector de precios es el del D4/D5 (vectorizado, sin bucles sobre filas).
# =============================================================================
options(stringsAsFactors = FALSE, warn = 1)
t_inicio <- Sys.time()
msg <- function(...) cat(sprintf("[%5.0f s] ", as.numeric(difftime(Sys.time(), t_inicio, units = "secs"))), ..., "\n", sep = "")

# -----------------------------------------------------------------------------
# 0. PARÁMETROS ('prm' y no 'par': 'par' tapa graphics::par, como en la plantilla)
# -----------------------------------------------------------------------------
prm <- read.csv("parametros_D6.csv", colClasses = "character", strip.white = TRUE, check.names = FALSE)
names(prm) <- tolower(trimws(sub("^﻿", "", names(prm))))
num_prm <- function(x) as.numeric(sub(",", ".", prm[[x]][1], fixed = TRUE))
inicio  <- as.Date(trimws(prm$inicio[1]))
fin_est <- as.Date(trimws(prm$fin_estimacion[1]))
alfa    <- num_prm("alfa")
v       <- as.integer(round(num_prm("ventana")))
lambda  <- num_prm("lambda")
a_d4    <- num_prm("garch_alfa_d4"); b_d4 <- num_prm("garch_beta_d4")
A       <- 252                                    # días hábiles por año
# Fechas y números se validan por separado (c(fecha, número) falla en R < 4.3).
if (length(inicio) != 1 || length(fin_est) != 1 || is.na(inicio) || is.na(fin_est))
  stop("parametros_D6.csv: inicio o fin_estimacion no es una fecha AAAA-MM-DD")
if (anyNA(c(alfa, v, lambda, a_d4, b_d4))) stop("parametros_D6.csv: falta un parámetro o no es numérico")
if (alfa > 1) alfa <- alfa / 100                  # por si viniera como 99 en vez de 0,99

cart <- read.csv("cartera.csv", colClasses = c("character", "numeric"))
names(cart) <- c("id", "peso"); cart$id <- trimws(cart$id)

# -----------------------------------------------------------------------------
# Utilidades de lectura (las del D4/D5: el formato se detecta, no se supone)
# -----------------------------------------------------------------------------
sin_tilde <- function(x) chartr("áéíóúñÁÉÍÓÚÑ", "aeiounAEIOUN", x)
sep_de <- function(archivo) {                     # separador = el más frecuente en el encabezado
  h <- readLines(archivo, n = 50, warn = FALSE, encoding = "UTF-8")
  h <- sub("^﻿", "", h); h <- h[nzchar(trimws(h)) & !grepl("^\\s*#", h)][1]
  if (lengths(regmatches(h, gregexpr(";", h))) >= lengths(regmatches(h, gregexpr(",", h)))) ";" else ","
}
encabezado <- function(archivo, sep) {
  h <- sub("^﻿", "", readLines(archivo, n = 1, warn = FALSE))
  tolower(trimws(gsub('"', "", strsplit(h, sep, fixed = TRUE)[[1]])))
}
a_num <- function(x, chileno) {                   # formato chileno: sin puntos de miles, coma decimal
  x <- trimws(x)
  if (chileno) { x <- gsub(".", "", x, fixed = TRUE); x <- sub(",", ".", x, fixed = TRUE) }
  as.numeric(x)
}
a_fecha <- function(x) {                          # formato detectado en los valores únicos
  x <- trimws(x); u <- unique(x)
  fmt <- if (all(grepl("^\\d{4}-\\d{1,2}-\\d{1,2}$", u))) "%Y-%m-%d" else
         if (all(grepl("^\\d{1,2}/\\d{1,2}/\\d{4}$", u))) "%d/%m/%Y" else
         if (all(grepl("^\\d{1,2}-\\d{1,2}-\\d{4}$", u))) "%d-%m-%Y" else
         if (all(grepl("^\\d{4}/\\d{1,2}/\\d{1,2}$", u))) "%Y/%m/%d" else NA
  if (is.na(fmt)) stop("Formato de fecha no reconocido, ej.: ", u[1])
  du <- as.Date(u, fmt)
  if (anyNA(du)) stop("Fechas inválidas, ej.: ", u[is.na(du)][1])
  du[match(x, u)]
}
leer_chico <- function(archivo) {                 # tabla chica como texto; sin comentarios '#' ni líneas vacías
  s <- sep_de(archivo)
  lin <- sub("^﻿", "", readLines(archivo, warn = FALSE, encoding = "UTF-8"))
  lin <- lin[nzchar(trimws(lin)) & !grepl("^\\s*#", lin)]
  d <- read.table(text = lin, sep = s, header = TRUE, colClasses = "character", quote = "\"",
                  na.strings = character(0), comment.char = "", strip.white = TRUE, check.names = FALSE)
  names(d) <- tolower(sin_tilde(trimws(names(d))))
  attr(d, "chileno") <- (s == ";")
  d
}
leer_precios <- function(archivo, bolsa) {        # scan() solo con las columnas necesarias (millones de filas)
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
  if (is.null(x)) {                               # p. ej. "1.234,56": se relee como texto
    what[[i_p]] <- ""
    x <- scan(archivo, what = what, sep = s, skip = 1, quiet = TRUE, na.strings = character(0),
              strip.white = TRUE, quote = "\"")
    x[[i_p]] <- a_num(x[[i_p]], chileno)
  }
  list(fecha = a_fecha(x[[i_f]]), ticker = trimws(x[[i_t]]), precio = x[[i_p]], version = x[[i_v]], bolsa = bolsa)
}

# =============================================================================
# 1. RETORNOS (regla A): lector del D4, reglas 1 a 8. Sin corte: hasta el último día del panel.
# =============================================================================
maestro <- leer_chico("maestro_emisores.csv")
maestro$id <- trimws(maestro$id)
maestro$ticker <- trimws(maestro$ticker); maestro$bolsa <- toupper(trimws(maestro$bolsa))
maestro$desde  <- a_fecha(maestro$desde)
maestro$hasta  <- a_fecha(maestro$hasta)          # 9999-12-31 = vigente

scl <- leer_precios("precios_SCL.csv", "SCL"); msg("precios_SCL: ", length(scl$fecha), " filas")
nyc <- leer_precios("precios_NYC.csv", "NYC"); msg("precios_NYC: ", length(nyc$fecha), " filas")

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

# Regla 1: días del fondo = unión de las fechas de ambos archivos de precios.
U  <- sort(unique(c(unique(scl$fecha), unique(nyc$fecha))))
nU <- length(U)
ids <- sort(unique(maestro$id)); id_cod <- function(x) match(x, ids)

# Regla 3: ticker -> id por vigencia (desde <= fecha <= hasta), dentro de la misma bolsa.
asignar_id <- function(ticker, fecha, mae) {
  mae <- mae[order(mae$ticker, mae$desde), ]
  pos1 <- match(ticker, mae$ticker)
  nk   <- tabulate(match(mae$ticker, unique(mae$ticker)))[match(mae$ticker, unique(mae$ticker))]
  out  <- rep(NA_integer_, length(ticker))
  maxk <- if (nrow(mae)) max(nk) else 0
  for (j in seq_len(maxk) - 1L) {                 # bucle sobre k (tickers reutilizados), no sobre filas
    cand <- pos1 + j
    ok <- !is.na(pos1) & is.na(out) & j < nk[pos1]
    ok[ok] <- fecha[ok] >= mae$desde[cand[ok]] & fecha[ok] <= mae$hasta[cand[ok]]
    out[ok] <- id_cod(mae$id[cand[ok]])
  }
  out
}

# Regla 2: par fecha-ticker repetido -> manda la versión más alta (no el orden del archivo).
limpiar <- function(p) {
  d   <- match(p$fecha, U)
  tk  <- match(p$ticker, unique(p$ticker))
  key <- tk * (nU + 1) + d
  o   <- order(key, -p$version)
  dup <- c(FALSE, diff(key[o]) == 0)
  keep <- o[!dup]
  mae <- maestro[maestro$bolsa == p$bolsa, ]
  id  <- asignar_id(p$ticker[keep], p$fecha[keep], mae)
  list(id = id, d = d[keep], precio = p$precio[keep])
}
a <- limpiar(scl); rm(scl)
b <- limpiar(nyc); rm(nyc); invisible(gc())

# Regla 5: tipo de cambio LOCF sobre U (findInterval).
i_tc <- findInterval(as.numeric(U), as.numeric(tc$fecha))
fxU  <- ifelse(i_tc > 0, tc$x[pmax(i_tc, 1)], NA_real_)
if (anyNA(fxU)) { warning(sum(is.na(fxU)), " días antes del primer tipo de cambio: se usa el primero"); fxU[is.na(fxU)] <- tc$x[1] }

pan <- data.frame(id = c(a$id, b$id), d = c(a$d, b$d), p = c(a$precio, b$precio),
                  scl = c(rep(TRUE, length(a$id)), rep(FALSE, length(b$id))))
rm(a, b); pan <- pan[!is.na(pan$id) & !is.na(pan$p), ]

# Regla 4: las filas posteriores a ultimo_dia no cuentan.
sal <- sal[!is.na(id_cod(sal$id)), ]
ult <- rep(NA_real_, length(ids)); ult[id_cod(sal$id)] <- as.numeric(sal$ultimo)
pan <- pan[!(!is.na(ult[pan$id]) & as.numeric(U[pan$d]) > ult[pan$id]), ]
pan$x <- ifelse(pan$scl, fxU[pan$d], 1)

# Regla 6: eventos por vigencia (TODOS los emisores: el índice los necesita).
ev$idc <- asignar_id(ev$ticker, ev$fecha, maestro)
ev$d   <- match(ev$fecha, U)
evu <- ev[!is.na(ev$idc) & !is.na(ev$d) & !is.na(ev$valor), ]
kE  <- evu[evu$tipo == "SPLIT" & evu$valor > 0, ]
dE  <- evu[evu$tipo %in% c("DIVIDENDO", "DIVIDEND"), ]
clave <- function(id, d) as.numeric(id) * (nU + 1) + as.numeric(d)
suma_por_clave <- function(k, x) { g <- rowsum(x, k); list(k = as.numeric(rownames(g)), s = g[, 1]) }
cl_pan <- clave(pan$id, pan$d)
pan$k <- 1; pan$D <- 0
if (nrow(kE)) { a_k <- suma_por_clave(clave(kE$idc, kE$d), log(kE$valor))     # producto de splits del día
                m <- match(cl_pan, a_k$k); pan$k[!is.na(m)] <- exp(a_k$s[m[!is.na(m)]]) }
if (nrow(dE)) { a_d <- suma_por_clave(clave(dE$idc, dE$d), dE$valor)
                m <- match(cl_pan, a_d$k); pan$D[!is.na(m)] <- a_d$s[m[!is.na(m)]] }
rm(cl_pan)

# Retorno total en USD: r_t = ((P_t k_t + D_t)/X_t) / (P_t'/X_t') - 1 entre filas consecutivas del mismo id.
pan  <- pan[order(pan$id, pan$d), ]
n_p  <- nrow(pan)
base <- pan$p / pan$x
pan$r <- ((pan$p * pan$k + pan$D) / pan$x) / c(NA, base[-n_p]) - 1
pan$r[c(TRUE, pan$id[-1] != pan$id[-n_p])] <- NA
ret <- pan[!is.na(pan$r), c("id", "d", "r")]
rm(pan, base); invisible(gc())

# Salidas: retorno_final el primer día de U posterior a ultimo_dia (después, caja = 0).
d_sal <- findInterval(as.numeric(sal$ultimo), as.numeric(U)) + 1L
okS   <- d_sal <= nU & !is.na(sal$rfinal)
if (any(okS)) ret <- rbind(ret, data.frame(id = id_cod(sal$id[okS]), d = d_sal[okS], r = sal$rfinal[okS]))

# Regla 8 del D4 (índice): promedio simple de TODOS los emisores con retorno ese día; 0 si ninguno.
suma_dia <- function(d, x) { s <- numeric(nU); g <- rowsum(x, as.integer(d)); s[as.integer(rownames(g))] <- g[, 1]; s }
cnt <- tabulate(ret$d, nbins = nU)
rmU <- ifelse(cnt > 0, suma_dia(ret$d, ret$r) / pmax(cnt, 1), 0)

# Regla 7: cartera con pesos fijos; día sin fila del emisor = 0.
idc_cart <- id_cod(cart$id)
if (anyNA(idc_cart)) warning("cartera.csv tiene ids que no están en el maestro: ", paste(cart$id[is.na(idc_cart)], collapse = ", "))
rc <- ret[ret$id %in% idc_cart, ]
rc$w <- cart$peso[match(rc$id, idc_cart)]
rpU <- numeric(nU); if (nrow(rc)) rpU <- suma_dia(rc$d, rc$w * rc$r)

# Muestra: desde 'inicio' hasta el último día del panel. DM: <= fin_estimacion. FM: el resto.
sel    <- U >= inicio
fechas <- U[sel]; r <- rpU[sel]; rm_t <- rmU[sel]
N      <- length(r)
IS     <- fechas <= fin_est
n      <- sum(IS)
if (n < 30) stop("La muestra dentro de muestra tiene solo ", n, " días")
msg("muestra: ", format(fechas[1]), " a ", format(fechas[N]), " | N = ", N, " | dentro de muestra n = ", n,
    " | fuera de muestra = ", N - n)

# =============================================================================
# 2. TASA LIBRE DE RIESGO (regla B): tbill_3m.csv tal como lo publica el proveedor
#    Problemas del archivo público: fechas mm/dd/aaaa (as.Date por defecto falla), "." = día sin dato,
#    días que no están en el archivo (feriados de EE.UU.) y tasa en % anual.
# =============================================================================
lin_tb <- readLines("tbill_3m.csv", warn = FALSE, encoding = "UTF-8")
lin_tb[1] <- sub("^﻿", "", lin_tb[1])
FILAS_TBILL <- length(lin_tb) - 1                 # filas de datos (sin el encabezado), tal como vienen
s_tb <- if (lengths(regmatches(lin_tb[1], gregexpr(";", lin_tb[1]))) > lengths(regmatches(lin_tb[1], gregexpr(",", lin_tb[1])))) ";" else ","
tbd  <- read.table(text = lin_tb, sep = s_tb, header = TRUE, colClasses = "character", quote = "\"",
                   na.strings = character(0), comment.char = "", strip.white = TRUE, fill = TRUE,
                   check.names = FALSE)
nm   <- tolower(trimws(names(tbd)))
j_v  <- if ("dtb3" %in% nm) match("dtb3", nm) else 2                      # columna de la tasa
j_f  <- c(grep("date|fecha", nm), 1)[1]                                   # columna de la fecha
f_tx <- trimws(gsub('"', "", tbd[[j_f]]))
v_tx <- gsub("[[:space:]%]", "", tbd[[j_v]])
tasa <- suppressWarnings(as.numeric(sub(",", ".", v_tx, fixed = TRUE)))  # "." , "", "ND" -> NA
tasa[!is.finite(tasa)] <- NA
# Fecha fila por fila: ISO, aaaa/mm/dd, aaaammdd o barra/guion con día y mes. Entre estas últimas,
# si algún primer campo pasa de 12 el formato es dd/mm; si no, mm/dd (convención del proveedor de EE.UU.).
fe_tb <- rep(as.Date(NA), length(f_tx))
k_iso <- grepl("^\\d{4}-\\d{1,2}-\\d{1,2}$", f_tx); fe_tb[k_iso] <- as.Date(f_tx[k_iso], "%Y-%m-%d")
k_ymd <- grepl("^\\d{4}/\\d{1,2}/\\d{1,2}$", f_tx); fe_tb[k_ymd] <- as.Date(f_tx[k_ymd], "%Y/%m/%d")
k_8   <- grepl("^\\d{8}$", f_tx);                    fe_tb[k_8]   <- as.Date(f_tx[k_8], "%Y%m%d")
k_bar <- grepl("^\\d{1,2}[/-]\\d{1,2}[/-]\\d{4}$", f_tx)
if (any(k_bar)) {
  pz <- do.call(rbind, strsplit(f_tx[k_bar], "[/-]"))
  c1 <- as.integer(pz[, 1]); c2 <- as.integer(pz[, 2]); yy <- as.integer(pz[, 3])
  dia_primero <- any(c1 > 12)
  dd <- if (dia_primero) c1 else c2; mm <- if (dia_primero) c2 else c1
  fe_tb[k_bar] <- as.Date(sprintf("%04d-%02d-%02d", yy, mm, dd), "%Y-%m-%d")
  msg("tbill: fechas con barra leídas como ", if (dia_primero) "dd/mm/aaaa" else "mm/dd/aaaa")
}
if (any(is.na(fe_tb))) warning(sum(is.na(fe_tb)), " filas de tbill_3m.csv con fecha ilegible: se descartan")
tasa <- ifelse(!is.na(tasa) & tasa > 25, tasa / 100, tasa)               # > 25 no es % anual: puntos base
valida <- !is.na(fe_tb) & !is.na(tasa)
TBILL_FALTANTES <- FILAS_TBILL - sum(valida)                              # filas sin dato utilizable
tb <- data.frame(f = fe_tb[valida], y = tasa[valida], o = which(valida))
tb <- tb[order(tb$f, tb$o), ]
tb <- tb[!duplicated(tb$f, fromLast = TRUE), ]                            # fecha repetida: la última fila válida
if (nrow(tb) == 0) stop("tbill_3m.csv no tiene ninguna cotización válida")

# Última cotización válida en o antes de cada día del fondo (LOCF con findInterval).
i_rf <- findInterval(as.numeric(fechas), as.numeric(tb$f))
if (any(i_rf == 0)) warning(sum(i_rf == 0), " días del fondo antes de la primera cotización: se usa la primera")
rf_pct <- tb$y[pmax(i_rf, 1)]                     # % anual
rf     <- rf_pct / 100 / A                        # fracción diaria
DIAS_FONDO_SIN_TBILL <- sum(!(fechas %in% tb$f))
RF_PROMEDIO_PCT      <- mean(rf_pct[IS])
msg(sprintf("tbill: %d filas, %d sin dato, %d días del fondo sin cotización ese día, rf promedio DM = %.4f %%",
            FILAS_TBILL, TBILL_FALTANTES, DIAS_FONDO_SIN_TBILL, RF_PROMEDIO_PCT))

e  <- r - rf                                      # exceso de la cartera
em <- rm_t - rf                                   # exceso del mercado

# =============================================================================
# 3. ¿HABILIDAD O SUERTE? (regla C, dentro de muestra)
# =============================================================================
eI <- e[IS]; emI <- em[IS]
NW_LAGS <- floor(4 * (n / 100)^(2 / 9))
w_bart  <- function(j, L) 1 - j / (L + 1)         # pesos de Bartlett

# Varianza de largo plazo de Newey-West de una serie (gamma_j con 1/n)
nw_var <- function(x, L) {
  m <- length(x); d <- x - mean(x)
  V <- sum(d * d) / m
  for (j in seq_len(L)) V <- V + 2 * w_bart(j, L) * sum(d[(j + 1):m] * d[1:(m - j)]) / m
  V
}
# Autoprueba con el ejemplo de la clase (6 días, L = 1): error estándar 0,782 y t = 2,56
x6 <- c(2, 3, 4, 3, 1, -1)
stopifnot(abs(sqrt(nw_var(x6, 1) / 6) - 0.7817) < 1e-4, abs(mean(x6) / sqrt(nw_var(x6, 1) / 6) - 2.558) < 1e-3)

MEDIA_EXCESO <- mean(eI)
T_CLASICO    <- MEDIA_EXCESO / (sd(eI) / sqrt(n))
T_NW         <- MEDIA_EXCESO / sqrt(nw_var(eI, NW_LAGS) / n)
# Control: con L = 0 Newey-West es el clásico salvo n-1 por n (con los datos: aviso, no detiene el programa)
if (abs(MEDIA_EXCESO / sqrt(nw_var(eI, 0) / n) / (T_CLASICO * sqrt(n / (n - 1))) - 1) > 1e-8)
  warning("Control Newey-West con L = 0 no cuadra con el t clásico")

# Regresión e_t = a + b em_t + u_t por MCO
X    <- cbind(1, emI)
XtXi <- solve(crossprod(X))
bet  <- as.vector(XtXi %*% crossprod(X, eI))
u    <- as.vector(eI - X %*% bet)
se_cl <- sqrt(diag(XtXi) * sum(u^2) / (n - 2))
Xu <- X * u                                       # filas u_t x_t'
S  <- crossprod(Xu)                               # sum u_t^2 x_t x_t'
for (j in seq_len(NW_LAGS)) {
  G <- crossprod(Xu[(j + 1):n, , drop = FALSE], Xu[1:(n - j), , drop = FALSE])   # sum u_t u_{t-j} x_t x_{t-j}'
  S <- S + w_bart(j, NW_LAGS) * (G + t(G))
}
se_nw <- sqrt(diag(XtXi %*% S %*% XtXi))          # sin corrección por grados de libertad
# Control contra lm(): mismos coeficientes y error estándar clásico
fit <- lm(eI ~ emI)
if (max(abs(coef(fit) / bet - 1)) > 1e-7 || max(abs(summary(fit)$coefficients[, 2] / se_cl - 1)) > 1e-7)
  warning("Control contra lm(): los coeficientes o el error estándar clásico no cuadran")

ALFA_ANUAL     <- A * bet[1]
BETA           <- bet[2]
T_ALFA_CLASICO <- bet[1] / se_cl[1]
T_ALFA_NW      <- bet[1] / se_nw[1]
T_BETA_NW      <- bet[2] / se_nw[2]
msg(sprintf("media exceso = %.6f (t cl %.3f | t NW %.3f, L = %d) | alfa anual = %.4f (t cl %.3f | t NW %.3f) | beta = %.4f (t NW %.2f)",
            MEDIA_EXCESO, T_CLASICO, T_NW, NW_LAGS, ALFA_ANUAL, T_ALFA_CLASICO, T_ALFA_NW, BETA, T_BETA_NW))

# =============================================================================
# 4. GARCH(1,1) ESTIMADO (regla D): sobre r (no el exceso), media cero, varianza objetivo
# =============================================================================
rI <- r[IS]
s0 <- var(rI)                                     # varianza muestral dentro de muestra
# Recursión: sigma2_1 = s0; sigma2_t = omega + a r_{t-1}^2 + b sigma2_{t-1}. Devuelve m+1 valores:
# el último es el pronóstico del día siguiente al último retorno usado.
garch_s2 <- function(x, a, b, s_obj = s0) {    # s_obj = varianza objetivo (y arranque)
  m <- length(x); h <- numeric(m + 1); h[1] <- s_obj; om <- (1 - a - b) * s_obj
  for (t in 2:(m + 1)) h[t] <- om + a * x[t - 1]^2 + b * h[t - 1]
  h
}
ewma_s2 <- function(x, lam) {                     # RiskMetrics con el mismo arranque
  m <- length(x); h <- numeric(m + 1); h[1] <- s0
  for (t in 2:(m + 1)) h[t] <- lam * h[t - 1] + (1 - lam) * x[t - 1]^2
  h
}
logver <- function(h, x) -0.5 * sum(log(2 * pi) + log(h) + x^2 / h)
# Autoprueba con el ejemplo de la clase: a = 0,10, b = 0,85, varianza objetivo 1, retornos 2 y -1 -> 1,30 y 1,255
h_ej <- garch_s2(c(2, -1), 0.10, 0.85, s_obj = 1)
stopifnot(abs(h_ej[2] - 1.30) < 1e-12, abs(h_ej[3] - 1.255) < 1e-12)

# Grilla: a = 0,01..0,30 y b = 0,50..0,98 (enteros/100 para evitar errores de redondeo), sin a + b >= 0,995.
# Recorrido en orden a y luego b crecientes; solo se reemplaza con una log-verosimilitud ESTRICTAMENTE mayor,
# así ante un empate queda el primero.
mejor <- -Inf; GARCH_ALFA <- NA; GARCH_BETA <- NA
for (ka in 1:30) for (kb in 50:98) {
  if (ka + kb >= 99.5) next
  l <- logver(garch_s2(rI, ka / 100, kb / 100)[1:n], rI)
  if (l > mejor) { mejor <- l; GARCH_ALFA <- ka / 100; GARCH_BETA <- kb / 100 }
}
GARCH_LOGVER       <- mejor
GARCH_PERSISTENCIA <- GARCH_ALFA + GARCH_BETA
GARCH_VIDA_MEDIA   <- log(0.5) / log(GARCH_PERSISTENCIA)
LOGVER_D4 <- logver(garch_s2(rI, a_d4, b_d4)[1:n], rI)
LOGVER_RM <- logver(ewma_s2(rI, lambda)[1:n], rI)
borde <- GARCH_ALFA %in% c(0.01, 0.30) || GARCH_BETA %in% c(0.50, 0.98) || GARCH_ALFA + GARCH_BETA > 0.985
msg(sprintf("GARCH: a = %.2f, b = %.2f, persistencia = %.2f, vida media = %.2f días, logL = %.3f | D4 %.3f | RM %.3f%s",
            GARCH_ALFA, GARCH_BETA, GARCH_PERSISTENCIA, GARCH_VIDA_MEDIA, GARCH_LOGVER, LOGVER_D4, LOGVER_RM,
            if (borde) " | OJO: óptimo en un borde de la grilla" else ""))

# =============================================================================
# 5. VALIDACIÓN FUERA DE MUESTRA (regla E): pronóstico de t con información hasta t-1
# =============================================================================
h_g <- garch_s2(r, GARCH_ALFA, GARCH_BETA)        # h_g[t] usa r_1..r_{t-1}; h_g[N+1] = día siguiente
h_e <- ewma_s2(r, lambda)
oos <- which(!IS)
N_OOS <- length(oos)
if (N_OOS == 0) stop("No hay días fuera de muestra (fin_estimacion >= último día del panel)")
h_h <- vapply(oos, function(t) var(r[max(1, t - v):(t - 1)]), 0)   # últimos 'ventana' retornos ANTERIORES a t
ro  <- r[oos]
qlike <- function(h) mean(log(h) + ro^2 / h)
QLIKE_HIST  <- qlike(h_h)
QLIKE_EWMA  <- qlike(h_e[oos])
QLIKE_GARCH <- qlike(h_g[oos])
MEJOR_MODELO <- which.min(c(QLIKE_HIST, QLIKE_EWMA, QLIKE_GARCH))

# VaR GARCH al nivel alfa: incumplimiento si la pérdida supera z * sigma
I_g <- as.integer(-ro > qnorm(alfa) * sqrt(h_g[oos]))
INCUMPL_GARCH_OOS <- sum(I_g)
xlog <- function(a, b) ifelse(a == 0, 0, a * log(b))   # 0 * ln 0 = 0 (Kupiec del D4)
kupiec <- function(I) {
  Tt <- length(I); Nn <- sum(I); p <- 1 - alfa; ph <- Nn / Tt
  -2 * (xlog(Tt - Nn, 1 - p) + xlog(Nn, p) - xlog(Tt - Nn, 1 - ph) - xlog(Nn, ph))
}
KUPIEC_PVALOR_GARCH_OOS <- pchisq(kupiec(I_g), df = 1, lower.tail = FALSE)
VOL_GARCH_SIGUIENTE <- sqrt(A * h_g[N + 1])
msg(sprintf("FM: %d días | QLIKE hist %.5f | EWMA %.5f | GARCH %.5f -> mejor %d | incumpl. %d (esperados %.1f), Kupiec p = %.4f | vol siguiente %.4f",
            N_OOS, QLIKE_HIST, QLIKE_EWMA, QLIKE_GARCH, MEJOR_MODELO, INCUMPL_GARCH_OOS, N_OOS * (1 - alfa),
            KUPIEC_PVALOR_GARCH_OOS, VOL_GARCH_SIGUIENTE))

# =============================================================================
# 6. SALIDAS (punto decimal; retornos, tasas y volatilidades en fracción)
# =============================================================================
res <- data.frame(
  metrica = c("N_IS", "MEDIA_EXCESO", "T_CLASICO", "NW_LAGS", "T_NW", "ALFA_ANUAL", "BETA", "T_ALFA_CLASICO",
              "T_ALFA_NW", "T_BETA_NW", "GARCH_ALFA", "GARCH_BETA", "GARCH_PERSISTENCIA", "GARCH_VIDA_MEDIA",
              "GARCH_LOGVER", "LOGVER_D4", "LOGVER_RM", "N_OOS", "QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH",
              "MEJOR_MODELO", "INCUMPL_GARCH_OOS", "KUPIEC_PVALOR_GARCH_OOS", "VOL_GARCH_SIGUIENTE"),
  valor = c(n, MEDIA_EXCESO, T_CLASICO, NW_LAGS, T_NW, ALFA_ANUAL, BETA, T_ALFA_CLASICO,
            T_ALFA_NW, T_BETA_NW, GARCH_ALFA, GARCH_BETA, GARCH_PERSISTENCIA, GARCH_VIDA_MEDIA,
            GARCH_LOGVER, LOGVER_D4, LOGVER_RM, N_OOS, QLIKE_HIST, QLIKE_EWMA, QLIKE_GARCH,
            MEJOR_MODELO, INCUMPL_GARCH_OOS, KUPIEC_PVALOR_GARCH_OOS, VOL_GARCH_SIGUIENTE))
cal <- data.frame(indicador = c("FILAS_TBILL", "TBILL_FALTANTES", "DIAS_FONDO_SIN_TBILL", "RF_PROMEDIO_PCT"),
                  valor = c(FILAS_TBILL, TBILL_FALTANTES, DIAS_FONDO_SIN_TBILL, RF_PROMEDIO_PCT))
a_txt <- function(x) vapply(x, function(z) format(z, digits = 15, scientific = FALSE, trim = TRUE), "")  # sin notación científica
res$valor <- a_txt(res$valor); cal$valor <- a_txt(cal$valor)
write.csv(res, "resultados_D6.csv", row.names = FALSE, quote = FALSE)
write.csv(cal, "calidad_D6.csv", row.names = FALSE, quote = FALSE)
print(res, row.names = FALSE); print(cal, row.names = FALSE)
msg("listo: resultados_D6.csv y calidad_D6.csv")
