# =============================================================================
# utilidades.R - Lectura robusta de archivos crudos y pruebas estadísticas comunes
# Origen: lector de los desafíos 2 y 4 (el formato se DETECTA, no se supone) y pruebas
# de Kupiec y Christoffersen de la Clase 4. R base, sin paquetes.
# =============================================================================

# Mensaje con el tiempo transcurrido desde el inicio de la herramienta
msg <- function(...) cat(sprintf("[%5.0f s] ", as.numeric(difftime(Sys.time(), T_INICIO, units = "secs"))),
                         ..., "\n", sep = "")

BOM <- "﻿"                                  # marca de orden de bytes que deja Excel al inicio
sin_tilde <- function(x) chartr("áéíóúñÁÉÍÓÚÑ",
                                "aeiounAEIOUN", x)

# Separador = el más frecuente en la primera línea útil (sin comentarios '#' ni líneas vacías)
sep_de <- function(archivo) {
  h <- readLines(archivo, n = 50, warn = FALSE, encoding = "UTF-8")   # solo el comienzo (precios pesados)
  h <- sub(paste0("^", BOM), "", h)
  h <- h[nzchar(trimws(h)) & !grepl("^\\s*#", h)][1]
  if (lengths(regmatches(h, gregexpr(";", h))) >= lengths(regmatches(h, gregexpr(",", h)))) ";" else ","
}

encabezado <- function(archivo, sep) {
  h <- readLines(archivo, n = 50, warn = FALSE, encoding = "UTF-8")
  h <- sub(paste0("^", BOM), "", h)
  h <- h[nzchar(trimws(h)) & !grepl("^\\s*#", h)][1]
  tolower(trimws(gsub('"', "", strsplit(h, sep, fixed = TRUE)[[1]])))
}

# Número con formato chileno (puntos de miles, coma decimal) o internacional
a_num <- function(x, chileno) {
  x <- trimws(x)
  if (chileno) { x <- gsub(".", "", x, fixed = TRUE); x <- sub(",", ".", x, fixed = TRUE) }
  suppressWarnings(as.numeric(x))
}

# Fecha: el formato se detecta en los valores únicos (rápido con millones de filas)
a_fecha <- function(x) {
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

# Tabla chica: todo como texto; se descartan comentarios del proveedor ('# ...') y líneas vacías
leer_chico <- function(archivo) {
  if (!file.exists(archivo)) stop("No existe el archivo ", archivo)
  s <- sep_de(archivo)
  lin <- sub(paste0("^", BOM), "", readLines(archivo, warn = FALSE, encoding = "UTF-8"))
  lin <- lin[nzchar(trimws(lin)) & !grepl("^\\s*#", lin)]
  d <- read.table(text = lin, sep = s, header = TRUE, colClasses = "character", quote = "\"",
                  na.strings = character(0), comment.char = "", strip.white = TRUE, check.names = FALSE)
  names(d) <- tolower(sin_tilde(trimws(names(d))))
  attr(d, "chileno") <- (s == ";")
  d
}

# Parámetros (una fila): lista con texto; num_de() convierte a número aceptando coma decimal
leer_parametros <- function(archivo) {
  p <- leer_chico(archivo)
  if (nrow(p) < 1) stop(archivo, " no tiene filas")
  as.list(p[1, , drop = FALSE])
}
num_de <- function(p, nombre) {
  if (is.null(p[[nombre]])) stop("Falta el parámetro '", nombre, "'")
  as.numeric(sub(",", ".", trimws(p[[nombre]]), fixed = TRUE))
}
fecha_de <- function(p, nombre) {
  if (is.null(p[[nombre]])) stop("Falta el parámetro '", nombre, "'")
  f <- as.Date(trimws(p[[nombre]]), tryFormats = c("%Y-%m-%d", "%Y/%m/%d", "%d-%m-%Y", "%d/%m/%Y"), optional = TRUE)
  if (is.na(f)) stop("El parámetro '", nombre, "' no es una fecha: ", p[[nombre]])
  f
}
nivel_de <- function(a) if (a > 1) a / 100 else a   # por si el nivel viniera como 99 en vez de 0,99

# Precios (millones de filas): scan() solo con las columnas necesarias, buscadas por nombre
leer_precios <- function(archivo, bolsa) {
  if (!file.exists(archivo)) stop("No existe el archivo ", archivo)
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
  if (is.null(x)) {                               # p. ej. "1.234,56" (puntos de miles): se relee como texto
    what[[i_p]] <- ""
    x <- scan(archivo, what = what, sep = s, skip = 1, quiet = TRUE, na.strings = character(0),
              strip.white = TRUE, quote = "\"")
    x[[i_p]] <- a_num(x[[i_p]], chileno)
  }
  list(fecha = a_fecha(x[[i_f]]), ticker = trimws(x[[i_t]]), precio = x[[i_p]], version = x[[i_v]],
       bolsa = bolsa, filas = length(x[[i_f]]))
}

# ----------------------------------------------------------------------------
# Pruebas de backtest (Clase 4): Kupiec y Christoffersen, con 0 * ln(0) = 0
# ----------------------------------------------------------------------------
xlog <- function(a, b) ifelse(a == 0, 0, a * log(b))
kupiec <- function(I, alfa) {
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
pruebas_bt <- function(I, alfa) {
  I <- I[!is.na(I)]
  if (length(I) < 2) return(c(lr_uc = NA, p_uc = NA, lr_ind = NA, p_ind = NA, lr_cc = NA, p_cc = NA))
  uc <- kupiec(I, alfa); ind <- christ_ind(I); cc <- uc + ind
  c(lr_uc = uc, p_uc = pchisq(uc, 1, lower.tail = FALSE), lr_ind = ind,
    p_ind = pchisq(ind, 1, lower.tail = FALSE), lr_cc = cc, p_cc = pchisq(cc, 2, lower.tail = FALSE))
}

# ----------------------------------------------------------------------------
# Escritura: punto decimal, sin notación científica, 15 dígitos significativos
# ----------------------------------------------------------------------------
a_txt <- function(x) vapply(x, function(z) if (is.na(z)) "NA" else
                              format(z, digits = 15, scientific = FALSE, trim = TRUE), "")
escribir_tabla <- function(nombres, valores, archivo, col1 = "metrica") {
  d <- data.frame(a = nombres, valor = a_txt(as.numeric(valores)), stringsAsFactors = FALSE)
  names(d)[1] <- col1
  write.csv(d, archivo, row.names = FALSE, quote = FALSE)
  invisible(d)
}
