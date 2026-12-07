# =============================================================================
# Clase 5 - Entrega en sala, Bloque 2: insumos de la put sobre SU cartera del D4
# Nombre: Diego Valenzuela   RUT: 21332577-9
# Uso: Rscript clase5_bloque2.R  (en la carpeta "Desafio 4", con las 7 bases y cartera.csv)
# Reutiliza el lector del D4 (secciones 1 a 3 de desafio4.R) y agrega:
#   - cuota SIN dividendos (retorno de precio en USD) y cuota CON dividendos (retorno total)
#   - q: tasa de dividendos continua y anual de la cartera
#   - sigma histórica, EWMA y GARCH del horizonte (anuales, en fracción)
# R base, sin paquetes.
# =============================================================================
options(stringsAsFactors = FALSE, warn = 1)
t_inicio <- Sys.time()
msg <- function(...) cat(sprintf("[%5.0f s] ", as.numeric(difftime(Sys.time(), t_inicio, units = "secs"))), ..., "\n", sep = "")

# Parámetros del Bloque 2 (lámina 29 de la Clase 5)
fecha_val <- as.Date("2022-06-30")   # fecha de valoración: solo datos hasta este día
inicio    <- as.Date("2014-01-02")
v         <- 250L                    # ventana (sigma histórica y q)
lambda    <- 0.94                    # EWMA
g_a       <- 0.08; g_b <- 0.90       # GARCH(1,1)
H         <- 126L                    # horizonte de la put (~6 meses hábiles)
A         <- 252                     # días hábiles por año

cart <- read.csv("cartera.csv", colClasses = c("character", "numeric"))
names(cart) <- c("id", "peso"); cart$id <- trimws(cart$id)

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
# Solo información disponible a la fecha de valoración: se descartan las filas posteriores.
# (U, el tipo de cambio LOCF y las salidas quedan acotados a fecha_val; un retorno_final que
#  caería después de fecha_val no entra.)
recortar <- function(p) { k <- p$fecha <= fecha_val; p$fecha <- p$fecha[k]; p$ticker <- p$ticker[k]
                          p$precio <- p$precio[k]; p$version <- p$version[k]; p }
scl <- recortar(scl); nyc <- recortar(nyc)
msg("filas hasta ", format(fecha_val), ": SCL ", length(scl$fecha), " | NYC ", length(nyc$fecha))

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


# -----------------------------------------------------------------------------
# 3b. CUOTA SIN DIVIDENDOS Y CON DIVIDENDOS (misma regla del D4, separando el dividendo)
#   total:  r_t   = ((P_t k_t + D_t) / X_t) / (P_t' / X_t') - 1
#   precio: r^P_t = ((P_t k_t)       / X_t) / (P_t' / X_t') - 1      (cuota sin dividendos)
#   => r_t - r^P_t = (D_t / X_t) / (P_t' / X_t') = rendimiento por dividendo del día
# -----------------------------------------------------------------------------
pan  <- pan[order(pan$id, pan$d), ]
n_p  <- nrow(pan)
base <- c(NA, (pan$p / pan$x)[-n_p])
pan$r  <- ((pan$p * pan$k + pan$D) / pan$x) / base - 1
pan$rp <- ((pan$p * pan$k) / pan$x) / base - 1
primera <- c(TRUE, pan$id[-1] != pan$id[-n_p])          # primera fila de cada emisor: sin retorno
pan$r[primera] <- NA; pan$rp[primera] <- NA
ret <- pan[!is.na(pan$r), c("id", "d", "r", "rp")]

# Salidas: retorno_final el primer día de U posterior a ultimo_dia (es precio, no dividendo).
d_sal <- findInterval(as.numeric(sal$ultimo), as.numeric(U)) + 1L
okS   <- d_sal <= nU & !is.na(sal$rfinal)                # si cae después de fecha_val, no entra
ret <- rbind(ret, data.frame(id = id_cod(sal$id[okS]), d = d_sal[okS], r = sal$rfinal[okS], rp = sal$rfinal[okS]))

# Cartera: pesos fijos, días sin fila = 0 (regla del D4)
suma_dia <- function(d, x) { s <- numeric(nU); g <- rowsum(x, as.integer(d)); s[as.integer(rownames(g))] <- g[, 1]; s }
rc <- ret[ret$id %in% idc_cart, ]
rc$w <- cart$peso[match(rc$id, idc_cart)]
rtU <- suma_dia(rc$d, rc$w * rc$r)                       # retorno total
rpU <- suma_dia(rc$d, rc$w * rc$rp)                      # retorno de la cuota sin dividendos

sel <- U >= inicio & U <= fecha_val
fecha <- U[sel]; rt <- rtU[sel]; rp <- rpU[sel]; rd <- rt - rp
n <- length(rp)
stopifnot(max(fecha) == fecha_val)                       # el último dato usado ES la fecha de valoración
if (n <= v) stop("La muestra no alcanza para la ventana")
msg("días ", format(min(fecha)), " a ", format(max(fecha)), ": n = ", n)

# -----------------------------------------------------------------------------
# 4. INSUMOS DE LA OPCIÓN (todo en fracción, anual)
# -----------------------------------------------------------------------------
W <- (n - v + 1):n                                       # últimos v días, hasta fecha_val inclusive

# q: rendimiento por dividendos de la cuota en la ventana, anualizado (tasa continua ~ flujo diario)
q <- sum(rd[W]) * A / v

# Sigma histórica: desviación estándar muestral de los v retornos diarios de la cuota sin dividendos
sig_hist <- sd(rp[W]) * sqrt(A)

# EWMA (igual que D4): sigma2_{v+1} = var(r_1..r_v); luego recursión; pronóstico para fecha_val + 1
s2 <- rep(NA_real_, n); s2[v + 1] <- var(rp[1:v])
for (t in (v + 2):n) s2[t] <- lambda * s2[t - 1] + (1 - lambda) * rp[t - 1]^2
s2_sig  <- lambda * s2[n] + (1 - lambda) * rp[n]^2
sig_ewma <- sqrt(A * s2_sig)

# GARCH(1,1) con a, b dados y omega = (1-a-b) sigma2_LP, sigma2_LP = var(r_1..r_v) (regla del D4)
s2_lp <- var(rp[1:v]); omega <- (1 - g_a - g_b) * s2_lp
g2 <- rep(NA_real_, n); g2[v + 1] <- s2_lp
for (t in (v + 2):n) g2[t] <- omega + g_a * rp[t - 1]^2 + g_b * g2[t - 1]
g2_sig <- omega + g_a * rp[n]^2 + g_b * g2[n]            # varianza del día fecha_val + 1
# Pronóstico a k días: E[s2_{n+k}] = s2_LP + (a+b)^(k-1) (s2_{n+1} - s2_LP); se promedia en k = 1..H
phi <- g_a + g_b
s2_h <- s2_lp + phi^(0:(H - 1)) * (g2_sig - s2_lp)
sig_garch_h <- sqrt(A * mean(s2_h))

# -----------------------------------------------------------------------------
# 5. VERIFICACIONES RÁPIDAS
# -----------------------------------------------------------------------------
stopifnot(all(rd >= -1e-12))                             # el dividendo nunca resta
stopifnot(abs(sum(rt - rp - rd)) < 1e-12)
# La cuota total y la sin dividendos difieren SOLO en días con dividendo
msg("días con dividendo en la ventana: ", sum(rd[W] > 1e-12))
# Con sigma -> 0 la recursión GARCH converge a s2_LP: el horizonte largo debe acercarse a sigma LP
sig_lp <- sqrt(A * s2_lp)
s2_inf <- s2_lp + phi^(0:99999) * (g2_sig - s2_lp)
stopifnot(abs(sqrt(A * mean(s2_inf)) - sig_lp) < 0.01 * sig_lp)
cat("\nÚltimos 3 días (fecha, r_total, r_precio):\n")
print(data.frame(fecha = tail(fecha, 3), r_total = round(tail(rt, 3), 6), r_precio = round(tail(rp, 3), 6)))

res <- data.frame(
  metrica = c("Q", "SIGMA_HIST", "SIGMA_GARCH_H", "SIGMA_EWMA", "SIGMA_GARCH_DIA_SIG", "SIGMA_LP", "N_DIAS"),
  valor   = c(q, sig_hist, sig_garch_h, sig_ewma, sqrt(A * g2_sig), sig_lp, n))
write.csv(res, "bloque2_clase5.csv", row.names = FALSE)
cat("\n--- Respuesta Bloque 2 (fracción, 4 decimales) ---\n")
cat(sprintf("1. q                       = %.4f\n", q))
cat(sprintf("2. sigma histórica         = %.4f\n", sig_hist))
cat(sprintf("3. sigma GARCH horizonte   = %.4f\n", sig_garch_h))
cat(sprintf("   (EWMA %.4f | GARCH día siguiente %.4f | largo plazo %.4f)\n", sig_ewma, sqrt(A * g2_sig), sig_lp))
msg("listo")
