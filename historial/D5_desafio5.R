# =============================================================================
# Desafío 5 - Pieza 4 de la maqueta: ¿cubrimos el fondo? Opciones, curva y riesgo de tasas
# Nombre: Diego Valenzuela   RUT: 21332577-9
# Uso: Rscript desafio5.R   (en la carpeta con las 6 bases del D4, SU cartera.csv y los 3 archivos nuevos)
# Salidas: resultados_D5.csv (35 filas) y calidad_tasas.csv (11 filas)
# No use setwd() ni rutas de su computador: lea y escriba en la carpeta actual.
# R base, sin paquetes. El lector de precios es el del D4 (vectorizado, sin bucles sobre filas).
# =============================================================================
options(stringsAsFactors = FALSE, warn = 1)
t_inicio <- Sys.time()
msg <- function(...) cat(sprintf("[%5.0f s] ", as.numeric(difftime(Sys.time(), t_inicio, units = "secs"))), ..., "\n", sep = "")

# -----------------------------------------------------------------------------
# 0. PARÁMETROS ('prm' y no 'par': 'par' tapa graphics::par, igual que en el D4)
# -----------------------------------------------------------------------------
prm <- read.csv("parametros_D5.csv", colClasses = "character", strip.white = TRUE, check.names = FALSE)
names(prm) <- tolower(trimws(sub("^\ufeff", "", names(prm))))
num_prm   <- function(x) as.numeric(sub(",", ".", prm[[x]][1], fixed = TRUE))
fecha_val <- as.Date(trimws(prm$fecha_valoracion[1]))
inicio    <- as.Date(trimws(prm$inicio[1]))
v         <- as.integer(num_prm("ventana"))
lambda    <- num_prm("lambda")
g_a       <- num_prm("garch_alfa"); g_b <- num_prm("garch_beta")
S0        <- num_prm("s0")
k_put     <- num_prm("k_put")
T_op      <- num_prm("t")                         # plazo de la opción (años)
H         <- as.integer(num_prm("horizonte_dias"))
N_bin     <- as.integer(num_prm("n_binomial"))
n_mc      <- as.integer(num_prm("n_mc"))
semilla   <- as.integer(num_prm("semilla_mc"))
shock     <- num_prm("shock_pb") / 1e4            # puntos base -> fracción
A         <- 252                                  # días hábiles por año
# Fechas y números se validan por separado: c(fecha, número) intenta convertir el número a fecha
# y en R < 4.3 falla con "'origin' must be supplied".
if (length(fecha_val) != 1 || length(inicio) != 1 || is.na(fecha_val) || is.na(inicio))
  stop("parametros_D5.csv: fecha_valoracion o inicio no es una fecha AAAA-MM-DD")
if (anyNA(c(v, lambda, g_a, g_b, S0, k_put, T_op, H, N_bin, n_mc, semilla, shock)))
  stop("parametros_D5.csv: falta un parámetro o no es numérico")

cart <- read.csv("cartera.csv", colClasses = c("character", "numeric"))
names(cart) <- c("id", "peso"); cart$id <- trimws(cart$id)

# -----------------------------------------------------------------------------
# Utilidades de lectura (las del D4: el formato se detecta, no se supone)
# -----------------------------------------------------------------------------
sin_tilde <- function(x) chartr("\u00e1\u00e9\u00ed\u00f3\u00fa\u00f1\u00c1\u00c9\u00cd\u00d3\u00da\u00d1", "aeiounAEIOUN", x)
sep_de <- function(archivo) {                     # separador = el más frecuente en el encabezado
  h <- readLines(archivo, n = 50, warn = FALSE, encoding = "UTF-8")   # solo el comienzo (los precios pesan cientos de MB)
  h <- sub("^\ufeff", "", h); h <- h[nzchar(trimws(h)) & !grepl("^\\s*#", h)][1]
  if (lengths(regmatches(h, gregexpr(";", h))) >= lengths(regmatches(h, gregexpr(",", h)))) ";" else ","
}
encabezado <- function(archivo, sep) {
  h <- sub("^\ufeff", "", readLines(archivo, n = 1, warn = FALSE))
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
# Tabla chica: todo como texto; se descartan comentarios del proveedor ('# ...') y líneas vacías.
leer_chico <- function(archivo) {
  s <- sep_de(archivo)
  lin <- sub("^\ufeff", "", readLines(archivo, warn = FALSE, encoding = "UTF-8"))
  lin <- lin[nzchar(trimws(lin)) & !grepl("^\\s*#", lin)]
  d <- read.table(text = lin, sep = s, header = TRUE, colClasses = "character", quote = "\"",
                  na.strings = character(0), comment.char = "", strip.white = TRUE, check.names = FALSE)
  names(d) <- tolower(sin_tilde(trimws(names(d))))
  attr(d, "chileno") <- (s == ";")
  d
}
# Precios (millones de filas): scan() solo con las columnas necesarias (como en el D4).
leer_precios <- function(archivo, bolsa) {
  s <- sep_de(archivo); h <- encabezado(archivo, s); chileno <- (s == ";")
  col <- function(cands) { i <- match(cands, h); i <- i[!is.na(i)][1]
                           if (is.na(i)) stop(archivo, ": falta una de las columnas ", paste(cands, collapse = "/")); i }
  i_f <- col(c("fecha", "date")); i_t <- col(c("ticker")); i_p <- col(c("cierre", "close", "precio", "price"))
  i_v <- col(c("version", "versi\u00f3n"))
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
  list(fecha = a_fecha(x[[i_f]]), ticker = x[[i_t]], precio = x[[i_p]], version = x[[i_v]], bolsa = bolsa)
}

# =============================================================================
# 1. CURVA: tasas_mercado.csv -> cotizaciones válidas -> tasa cero continua -> NSS
# =============================================================================
tm <- leer_chico("tasas_mercado.csv")             # la línea '# Nota del proveedor' se descarta
for (cc in c("instrumento", "plazo", "unidad", "tasa", "convencion", "estado", "version"))
  if (!cc %in% names(tm)) stop("tasas_mercado.csv: falta la columna ", cc)
FILAS_TASAS <- nrow(tm)

# (a) Si un instrumento aparece más de una vez manda la versión más alta (no el orden del archivo).
tm$inst <- toupper(trimws(tm$instrumento))
tm$ver  <- suppressWarnings(as.numeric(sub(",", ".", tm$version, fixed = TRUE)))
tm$ver[is.na(tm$ver)] <- 0
tm <- tm[order(tm$inst, -tm$ver), ]
viejas <- duplicated(tm$inst)
FILAS_VERSION_ANTIGUA <- sum(viejas)
tm <- tm[!viejas, ]
# (b) Solo cotizaciones en estado 'ok' (las 'stale' y cualquier otro estado no se usan).
ok_est <- tolower(trimws(tm$estado)) == "ok"
FILAS_STALE <- sum(!ok_est)
tm <- tm[ok_est, ]
TASAS_USADAS <- nrow(tm)
if (TASAS_USADAS < 4) stop("Quedan menos de 4 tasas válidas: no se puede ajustar NSS")

# (c) Escala: el proveedor mezcla 4,5 (%) y 0,045 (fracción). Una tasa del Tesoro sobre 25 % no
#     existe, así que todo valor >= 0,25 (o con '%') viene en porcentaje y se divide por 100.
tx  <- gsub("\\s", "", tm$tasa)
con_signo <- grepl("%", tx, fixed = TRUE)
y   <- as.numeric(sub(",", ".", gsub("%", "", tx, fixed = TRUE), fixed = TRUE))
if (anyNA(y)) stop("tasas_mercado.csv: tasa no numérica en ", paste(tm$instrumento[is.na(y)], collapse = ", "))
en_pct <- con_signo | y >= 0.25
y[en_pct] <- y[en_pct] / 100
TASAS_EN_PORCENTAJE <- sum(en_pct)

# (d) Plazo en años: días/365, meses/12 (la unidad viene en una columna: no se adivina).
un  <- tolower(sin_tilde(trimws(tm$unidad)))
pz  <- as.numeric(sub(",", ".", trimws(tm$plazo), fixed = TRUE))
es_dia <- grepl("^d", un); es_mes <- grepl("^m", un); es_sem <- grepl("^(sem|w)", un)
m_anos <- ifelse(es_dia, pz / 365, ifelse(es_mes, pz / 12, ifelse(es_sem, pz * 7 / 365, pz)))
PLAZOS_EN_DIAS <- sum(es_dia); PLAZOS_EN_MESES <- sum(es_mes)

# (e) Convención -> tasa cero continua. La nota del proveedor dice "todas continuas": es falso,
#     manda la columna 'convencion' de cada fila.
cv <- tolower(sin_tilde(trimws(tm$convencion)))
es_cont <- grepl("cont", cv)
es_efec <- !es_cont & grepl("efec|compuesta|anual_?compuesta", cv)
es_nsem <- !es_cont & !es_efec & grepl("semestral|semi", cv)
frec_nom <- ifelse(es_nsem, 2, ifelse(grepl("trimestral", cv), 4, ifelse(grepl("mensual", cv), 12,
                   ifelse(grepl("nominal", cv), 1, NA))))
desconocida <- !es_cont & !es_efec & is.na(frec_nom)
if (any(desconocida)) warning("Convención no reconocida (se trata como continua): ", paste(unique(cv[desconocida]), collapse = ", "))
z_obs <- ifelse(es_efec, log1p(y), ifelse(!es_cont & !is.na(frec_nom), frec_nom * log1p(y / frec_nom), y))
TASAS_CONTINUAS <- sum(es_cont); TASAS_EFECTIVAS <- sum(es_efec); TASAS_NOMINAL_SEMESTRAL <- sum(es_nsem)
if (any(!is.finite(m_anos) | m_anos <= 0)) stop("tasas_mercado.csv: hay plazos no positivos")

curva <- data.frame(instrumento = tm$instrumento, plazo = pz, unidad = tm$unidad, m = m_anos,
                    tasa = tm$tasa, convencion = tm$convencion, z = z_obs)
curva <- curva[order(curva$m), ]
cat("\nCotizaciones usadas (plazo en años y tasa cero continua):\n"); print(curva, row.names = FALSE)

# (f) Nelson-Siegel-Svensson: grilla de (tau1, tau2) y MCO para los beta. Gana la menor SSE;
#     ante empate, la primera en el orden tau1 y luego tau2 crecientes (which.min toma la primera).
f1 <- function(x) { out <- rep(1, length(x)); k <- x != 0; out[k] <- (1 - exp(-x[k])) / x[k]; out }  # límite 1 en x = 0
X_nss <- function(m, t1, t2) {
  a <- f1(m / t1); b <- f1(m / t2)
  cbind(1, a, a - exp(-m / t1), b - exp(-m / t2))
}
g_t1 <- seq(0.25, 5, by = 0.25); g_t2 <- seq(5.5, 20, by = 0.5)
grilla <- expand.grid(t2 = g_t2, t1 = g_t1)[, c("t1", "t2")]   # t1 externo, t2 interno: orden pedido
sse <- numeric(nrow(grilla)); betas <- matrix(NA_real_, nrow(grilla), 4)
for (i in seq_len(nrow(grilla))) {
  Xm <- X_nss(curva$m, grilla$t1[i], grilla$t2[i])
  qx <- qr(Xm)
  b  <- qr.coef(qx, curva$z)
  if (anyNA(b)) { sse[i] <- Inf; next }           # par de tau que deja la matriz singular
  betas[i, ] <- b
  sse[i] <- sum((curva$z - Xm %*% b)^2)
}
i_b  <- which.min(sse)
beta <- betas[i_b, ]; tau1 <- grilla$t1[i_b]; tau2 <- grilla$t2[i_b]
z_curva <- function(m) as.vector(X_nss(m, tau1, tau2) %*% beta)
RMSE_PB <- sqrt(sse[i_b] / nrow(curva)) * 1e4
r_T     <- z_curva(T_op)
msg(sprintf("NSS: b = (%.6f, %.6f, %.6f, %.6f), tau1 = %.2f, tau2 = %.1f, RMSE = %.3f pb, r = z(T) = %.6f",
            beta[1], beta[2], beta[3], beta[4], tau1, tau2, RMSE_PB, r_T))
# Validación de límites: z(0) = b0 + b1 y z(m grande) -> b0
stopifnot(abs(z_curva(0) - (beta[1] + beta[2])) < 1e-12, abs(z_curva(1e6) - beta[1]) < 1e-4)

# =============================================================================
# 2. SUBYACENTE: lector del D4 (reglas 1 a 7), solo con información hasta fecha_val
# =============================================================================
maestro <- leer_chico("maestro_emisores.csv")
maestro$id <- trimws(maestro$id)
maestro$ticker <- trimws(maestro$ticker); maestro$bolsa <- toupper(trimws(maestro$bolsa))
maestro$desde  <- a_fecha(maestro$desde)
maestro$hasta  <- a_fecha(maestro$hasta)          # 9999-12-31 = vigente

scl <- leer_precios("precios_SCL.csv", "SCL"); msg("precios_SCL: ", length(scl$fecha), " filas")
nyc <- leer_precios("precios_NYC.csv", "NYC"); msg("precios_NYC: ", length(nyc$fecha), " filas")
# Sin look-ahead: las filas posteriores a la fecha de valoración no existen para el modelo.
recortar <- function(p) { k <- p$fecha <= fecha_val
  p$fecha <- p$fecha[k]; p$ticker <- p$ticker[k]; p$precio <- p$precio[k]; p$version <- p$version[k]; p }
scl <- recortar(scl); nyc <- recortar(nyc)
msg("filas hasta ", format(fecha_val), ": SCL ", length(scl$fecha), " | NYC ", length(nyc$fecha))

tcd <- leer_chico("tipo_cambio.csv")
tc  <- data.frame(fecha = a_fecha(tcd[[1]]), x = a_num(tcd[[2]], attr(tcd, "chileno")))
tc  <- tc[!is.na(tc$x) & tc$x > 0 & tc$fecha <= fecha_val, ]
tc  <- tc[order(tc$fecha), ]

evd <- leer_chico("eventos_corporativos.csv")
ev  <- data.frame(ticker = trimws(evd$ticker), fecha = a_fecha(evd$fecha),
                  tipo = toupper(trimws(evd$tipo)), valor = a_num(evd$valor, attr(evd, "chileno")))

sal <- leer_chico("salidas_de_bolsa.csv")
sal <- data.frame(id = trimws(sal$id), ultimo = a_fecha(sal$ultimo_dia),
                  rfinal = a_num(sal$retorno_final, attr(sal, "chileno")))

# Regla 1: días del fondo = unión de las fechas de ambos archivos de precios (hasta fecha_val).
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

# Regla 2: par fecha-ticker repetido -> manda la versión más alta.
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
post <- !is.na(ult[pan$id]) & as.numeric(U[pan$d]) > ult[pan$id]
pan <- pan[!post, ]

# Solo hacen falta los emisores de la cartera (el índice del D4 no se usa en el D5).
idc_cart <- id_cod(cart$id)
if (anyNA(idc_cart)) warning("cartera.csv tiene ids que no están en el maestro: ", paste(cart$id[is.na(idc_cart)], collapse = ", "))
pan <- pan[pan$id %in% idc_cart, ]
pan$x <- ifelse(pan$scl, fxU[pan$d], 1)

# Regla 6: eventos por vigencia; k = producto de splits, D = suma de dividendos del día.
ev$idc <- asignar_id(ev$ticker, ev$fecha, maestro)
ev$d   <- match(ev$fecha, U)
evu <- ev[!is.na(ev$idc) & !is.na(ev$d) & !is.na(ev$valor) & ev$idc %in% idc_cart, ]
kE  <- evu[evu$tipo == "SPLIT" & evu$valor > 0, ]
dE  <- evu[evu$tipo %in% c("DIVIDENDO", "DIVIDEND"), ]
clave <- function(id, d) as.numeric(id) * (nU + 1) + as.numeric(d)
suma_por_clave <- function(k, x) { g <- rowsum(x, k); list(k = as.numeric(rownames(g)), s = g[, 1]) }
cl_pan <- clave(pan$id, pan$d)
pan$k <- 1; pan$D <- 0
if (nrow(kE)) { a_k <- suma_por_clave(clave(kE$idc, kE$d), log(kE$valor))
                m <- match(cl_pan, a_k$k); pan$k[!is.na(m)] <- exp(a_k$s[m[!is.na(m)]]) }
if (nrow(dE)) { a_d <- suma_por_clave(clave(dE$idc, dE$d), dE$valor)
                m <- match(cl_pan, a_d$k); pan$D[!is.na(m)] <- a_d$s[m[!is.na(m)]] }

# Retorno total y retorno de precio (cuota SIN dividendos), en USD:
#   total:  r_t  = ((P_t k_t + D_t)/X_t) / (P_t'/X_t') - 1
#   precio: rP_t = ((P_t k_t)/X_t)       / (P_t'/X_t') - 1      => r_t - rP_t = parte del dividendo
pan  <- pan[order(pan$id, pan$d), ]
n_p  <- nrow(pan)
base <- c(NA, (pan$p / pan$x)[-n_p])
pan$r  <- ((pan$p * pan$k + pan$D) / pan$x) / base - 1
pan$rp <- ((pan$p * pan$k) / pan$x) / base - 1
primera <- c(TRUE, pan$id[-1] != pan$id[-n_p])
pan$r[primera] <- NA; pan$rp[primera] <- NA
ret <- pan[!is.na(pan$r), c("id", "d", "r", "rp")]

# Salidas: retorno_final el primer día de U posterior a ultimo_dia (es precio, no dividendo).
# Si ese día cae después de fecha_val, todavía no se conoce y no entra.
d_sal <- findInterval(as.numeric(sal$ultimo), as.numeric(U)) + 1L
okS   <- d_sal <= nU & !is.na(sal$rfinal) & id_cod(sal$id) %in% idc_cart
if (any(okS)) ret <- rbind(ret, data.frame(id = id_cod(sal$id[okS]), d = d_sal[okS], r = sal$rfinal[okS], rp = sal$rfinal[okS]))

# Regla 7: cartera con pesos fijos; día sin fila del emisor = 0; solo fechas >= inicio.
suma_dia <- function(d, x) { s <- numeric(nU); g <- rowsum(x, as.integer(d)); s[as.integer(rownames(g))] <- g[, 1]; s }
ret$w <- cart$peso[match(ret$id, idc_cart)]
rtU <- suma_dia(ret$d, ret$w * ret$r)
rpU <- suma_dia(ret$d, ret$w * ret$rp)
sel <- U >= inicio & U <= fecha_val
fechas <- U[sel]; rt <- rtU[sel]; rp <- rpU[sel]; rd <- rt - rp
n <- length(rp)
if (n <= v + 1) stop("La muestra (", n, " días) no alcanza para la ventana de ", v)
if (max(fechas) != fecha_val) warning("La fecha de valoración no es día del fondo: el último dato es ", format(max(fechas)))
msg("muestra: ", format(min(fechas)), " a ", format(max(fechas)), " | n = ", n)

# q: rendimiento por dividendo continuo = ln(1 + suma de d_t en los últimos 252 días)
W_q <- max(1, n - 251):n
q   <- log(1 + sum(rd[W_q]))
# sigma histórica: sd muestral de los últimos 'ventana' retornos de precio x raíz(252)
sig_hist <- sd(rp[(n - v + 1):n]) * sqrt(A)
# sigma EWMA (RiskMetrics del D4): s2_{v+1} = var(r_1..r_v), recursión y pronóstico del día siguiente
s2 <- rep(NA_real_, n); s2[v + 1] <- var(rp[1:v])
for (t in (v + 2):n) s2[t] <- lambda * s2[t - 1] + (1 - lambda) * rp[t - 1]^2
sig_ewma <- sqrt(A * (lambda * s2[n] + (1 - lambda) * rp[n]^2))
# sigma GARCH del horizonte (GARCH del D4): omega = (1-a-b) var(r_1..r_v), arranque g2_{v+1} = var(r_1..r_v)
s2_lp <- var(rp[1:v]); omega <- (1 - g_a - g_b) * s2_lp
g2 <- rep(NA_real_, n); g2[v + 1] <- s2_lp
for (t in (v + 2):n) g2[t] <- omega + g_a * rp[t - 1]^2 + g_b * g2[t - 1]
g2_sig <- omega + g_a * rp[n]^2 + g_b * g2[n]     # varianza del día siguiente (k = 1)
# E[s2_{n+k}] = s2_LP + (a+b)^(k-1) (s2_{n+1} - s2_LP), promedio en k = 1..H, anualizado
s2_h <- s2_lp + (g_a + g_b)^(0:(H - 1)) * (g2_sig - s2_lp)
sig_garch <- sqrt(A * mean(s2_h))
if (any(rd < -1e-12)) warning("Hay días con parte de dividendo negativa: revise eventos_corporativos.csv")
msg(sprintf("q = %.6f | sigma hist = %.6f | EWMA = %.6f | GARCH horizonte = %.6f", q, sig_hist, sig_ewma, sig_garch))

# =============================================================================
# 3. OPCIONES europeas sobre la cuota (S0, K = k_put S0, plazo T, r = z(T), q)
# =============================================================================
K <- k_put * S0
bs <- function(S, K, r, q, s, T) {                # Black-Scholes-Merton con dividendo continuo
  d1 <- (log(S / K) + (r - q + s^2 / 2) * T) / (s * sqrt(T)); d2 <- d1 - s * sqrt(T)
  list(call = S * exp(-q * T) * pnorm(d1) - K * exp(-r * T) * pnorm(d2),
       put  = K * exp(-r * T) * pnorm(-d2) - S * exp(-q * T) * pnorm(-d1), d1 = d1, d2 = d2)
}
o <- bs(S0, K, r_T, q, sig_garch, T_op)
BS_PUT <- o$put; BS_CALL <- o$call
PARIDAD <- BS_CALL - BS_PUT - (S0 * exp(-q * T_op) - K * exp(-r_T * T_op))

# Binomial CRR (europea), N pasos
dt <- T_op / N_bin; u <- exp(sig_garch * sqrt(dt)); dd <- 1 / u
p_rn <- (exp((r_T - q) * dt) - dd) / (u - dd)
if (p_rn <= 0 || p_rn >= 1) warning("Probabilidad neutral al riesgo fuera de (0,1) en el árbol")
j <- 0:N_bin
Vb <- pmax(K - S0 * u^j * dd^(N_bin - j), 0)
for (i in seq_len(N_bin)) Vb <- exp(-r_T * dt) * (p_rn * Vb[-1] + (1 - p_rn) * Vb[-length(Vb)])
BIN_PUT <- Vb[1]

# Monte Carlo con variables antitéticas: n_mc/2 normales con la semilla; cada par promedia +Z y -Z
set.seed(semilla)
n_par <- n_mc %/% 2
Z <- rnorm(n_par)
deriva <- (r_T - q - sig_garch^2 / 2) * T_op; vol <- sig_garch * sqrt(T_op)
pago <- (pmax(K - S0 * exp(deriva + vol * Z), 0) + pmax(K - S0 * exp(deriva - vol * Z), 0)) / 2
MC_PUT <- exp(-r_T * T_op) * mean(pago)
MC_SE  <- exp(-r_T * T_op) * sd(pago) / sqrt(n_par)

# Griegas de la put y probabilidad neutral al riesgo de ejercicio
PUT_DELTA <- -exp(-q * T_op) * pnorm(-o$d1)
PUT_GAMMA <- exp(-q * T_op) * dnorm(o$d1) / (S0 * sig_garch * sqrt(T_op))
PUT_VEGA  <- S0 * exp(-q * T_op) * dnorm(o$d1) * sqrt(T_op) / 100   # por 1 punto porcentual de sigma
PROB_EJ   <- pnorm(-o$d2)

# Sensibilidad a sigma, pérdida máxima cubierta (prima financiada al plazo) y collar de costo cero
PUT_HIST <- bs(S0, K, r_T, q, sig_hist, T_op)$put
PUT_EWMA <- bs(S0, K, r_T, q, sig_ewma, T_op)$put
PERD_MAX <- (S0 - K + BS_PUT * exp(r_T * T_op)) / S0
f_collar <- function(kc) bs(S0, kc, r_T, q, sig_garch, T_op)$call - BS_PUT   # decrece en kc
if (f_collar(S0) <= 0) {
  warning("La call en S0 ya vale menos que la put: no hay collar de costo cero con Kc > S0"); K_COLLAR <- NA_real_
} else {
  hi <- 2 * S0; while (f_collar(hi) > 0) hi <- 2 * hi
  K_COLLAR <- uniroot(f_collar, c(S0, hi), tol = 1e-12, maxiter = 1000)$root
}
msg(sprintf("put BS = %.6f | binomial = %.6f | MC = %.6f (EE %.6f) | collar Kc = %.4f", BS_PUT, BIN_PUT, MC_PUT, MC_SE, K_COLLAR))

# =============================================================================
# 4. BONOS: flujos de los vigentes, valor con la curva NSS, duración, convexidad, DV01, shock
# =============================================================================
bo <- leer_chico("bonos_fondo.csv")
chb <- attr(bo, "chileno")
bo$nom  <- a_num(bo$nominal_usd_mm, chb)
bo$cup  <- a_num(bo$cupon_anual_pct, chb)
bo$frec <- a_num(bo$frecuencia, chb)
bo$venc <- a_fecha(bo$vencimiento)
vig <- bo$venc > fecha_val                         # vigente: vence DESPUÉS de la fecha de valoración
N_BONOS_VIG <- sum(vig); BONOS_VENCIDOS <- sum(!vig)
# Restar n meses a una fecha; si el día no existe en el mes de llegada, se usa el último día del mes.
restar_meses <- function(f, n) {
  lt <- as.POSIXlt(f); tot <- (lt$year + 1900) * 12 + lt$mon - n
  yy <- tot %/% 12; mm <- tot %% 12 + 1
  fin_mes <- as.POSIXlt(as.Date(sprintf("%04d-%02d-01", yy + (mm == 12), mm %% 12 + 1)) - 1)$mday
  as.Date(sprintf("%04d-%02d-%02d", yy, mm, pmin(lt$mday, fin_mes)))
}
flujos <- NULL
for (i in which(vig)) {                           # bucle sobre bonos (pocos), no sobre filas de datos
  fr <- bo$frec[i]
  if (is.na(fr) || fr <= 0 || is.na(bo$cup[i]) || bo$cup[i] == 0) {   # cero cupón: solo el nominal
    fch <- bo$venc[i]; cf <- bo$nom[i]
  } else {
    paso <- 12 / fr
    kmax <- ceiling(as.numeric(bo$venc[i] - fecha_val) / 365 * fr) + 2
    fch  <- restar_meses(bo$venc[i], (0:kmax) * paso)
    fch  <- fch[fch > fecha_val]                   # solo los cupones posteriores a la valoración
    cf   <- rep(bo$nom[i] * bo$cup[i] / 100 / fr, length(fch))
    cf[fch == bo$venc[i]] <- cf[fch == bo$venc[i]] + bo$nom[i]       # al vencimiento, además, el nominal
  }
  flujos <- rbind(flujos, data.frame(bono = bo$bono[i], fecha = fch, cf = cf))
}
flujos$t <- as.numeric(flujos$fecha - fecha_val) / 365
z_flujo  <- z_curva(flujos$t)
valor <- function(h) sum(flujos$cf * exp(-(z_flujo + h) * flujos$t))   # desplazamiento paralelo h
h  <- 1e-4
V0 <- valor(0); Vm <- valor(-h); Vp <- valor(h)
DUR  <- (Vm - Vp) / (2 * V0 * h)
CONV <- (Vp + Vm - 2 * V0) / (V0 * h^2)
DV01 <- (Vm - Vp) / 2
CAMBIO_REAL <- valor(shock) / V0 - 1
CAMBIO_DUR  <- -DUR * shock
CAMBIO_DC   <- -DUR * shock + 0.5 * CONV * shock^2
msg(sprintf("bonos vigentes = %d | V = %.6f MM | D = %.4f | C = %.4f | DV01 = %.6f MM", N_BONOS_VIG, V0, DUR, CONV, DV01))
cat("\nValor por bono (MM USD):\n")
print(data.frame(valor = tapply(flujos$cf * exp(-z_flujo * flujos$t), flujos$bono, sum)))

# =============================================================================
# 5. ESCRIBIR (punto decimal; tasas, q, sigma y cambios en fracción)
# =============================================================================
res <- data.frame(
  metrica = c("NSS_B0", "NSS_B1", "NSS_B2", "NSS_B3", "NSS_TAU1", "NSS_TAU2", "NSS_RMSE_PB", "R_T",
              "N_DIAS_HIST", "Q_DIVIDENDOS", "SIGMA_HIST", "SIGMA_EWMA", "SIGMA_GARCH_T",
              "BS_PUT", "BS_CALL", "PARIDAD", "BIN_PUT", "MC_PUT", "MC_SE", "PUT_DELTA", "PUT_GAMMA", "PUT_VEGA", "PROB_EJERCICIO",
              "BS_PUT_SIGMA_HIST", "BS_PUT_SIGMA_EWMA", "PERDIDA_MAX_CUBIERTA", "COLLAR_K_CALL",
              "N_BONOS_VIGENTES", "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "DV01",
              "CAMBIO_SHOCK_REAL", "CAMBIO_SHOCK_DURACION", "CAMBIO_SHOCK_DUR_CONV"),
  valor = c(beta, tau1, tau2, RMSE_PB, r_T,
            n, q, sig_hist, sig_ewma, sig_garch,
            BS_PUT, BS_CALL, PARIDAD, BIN_PUT, MC_PUT, MC_SE, PUT_DELTA, PUT_GAMMA, PUT_VEGA, PROB_EJ,
            PUT_HIST, PUT_EWMA, PERD_MAX, K_COLLAR,
            N_BONOS_VIG, V0, DUR, CONV, DV01,
            CAMBIO_REAL, CAMBIO_DUR, CAMBIO_DC))
cal <- data.frame(
  indicador = c("FILAS_TASAS", "FILAS_VERSION_ANTIGUA", "FILAS_STALE", "TASAS_USADAS", "TASAS_EN_PORCENTAJE",
                "PLAZOS_EN_DIAS", "PLAZOS_EN_MESES", "TASAS_CONTINUAS", "TASAS_EFECTIVAS", "TASAS_NOMINAL_SEMESTRAL", "BONOS_VENCIDOS"),
  valor = c(FILAS_TASAS, FILAS_VERSION_ANTIGUA, FILAS_STALE, TASAS_USADAS, TASAS_EN_PORCENTAJE,
            PLAZOS_EN_DIAS, PLAZOS_EN_MESES, TASAS_CONTINUAS, TASAS_EFECTIVAS, TASAS_NOMINAL_SEMESTRAL, BONOS_VENCIDOS))
stopifnot(nrow(res) == 35, nrow(cal) == 11)
write.csv(res, "resultados_D5.csv", row.names = FALSE)
write.csv(cal, "calidad_tasas.csv", row.names = FALSE)
print(res, digits = 10, row.names = FALSE); print(cal, row.names = FALSE)
msg("listo: resultados_D5.csv y calidad_tasas.csv")
