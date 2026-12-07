# =============================================================================
# lector.R - Datos crudos -> retornos diarios en USD (reglas 1 a 8 del enunciado del D4)
# Origen: lector del D4, reutilizado sin cambios de lógica en el D5 y el D6.
# Devuelve, para cada día del fondo (U):
#   rtU = retorno TOTAL de la cartera (con dividendos)        -> D4 y D6
#   rpU = retorno de PRECIO de la cartera (cuota sin dividendo) -> D5 (sigma) ; rtU - rpU = dividendos (q)
#   rmU = índice de mercado equiponderado de TODOS los emisores -> D4 (beta) y D6 (alfa)
# Todo vectorizado: no hay bucles sobre filas (solo sobre tickers reutilizados).
# =============================================================================

# Cartera del RUT pedido, tomada de carteras_E3.csv (rut,id,peso)
norm_rut <- function(x) toupper(gsub("[. ]", "", trimws(x)))
leer_cartera <- function(archivo, rut) {
  ca <- leer_chico(archivo)
  for (cc in c("rut", "id", "peso")) if (!cc %in% names(ca)) stop(archivo, ": falta la columna ", cc)
  mia <- ca[norm_rut(ca$rut) == norm_rut(rut), ]
  if (nrow(mia) == 0) stop("El RUT ", rut, " no está en ", basename(archivo))
  cart <- data.frame(id = trimws(mia$id), peso = a_num(mia$peso, attr(ca, "chileno")), stringsAsFactors = FALSE)
  if (anyNA(cart$peso)) stop("Hay pesos no numéricos en la cartera del RUT ", rut)
  if (anyDuplicated(cart$id)) {                    # mismo emisor dos veces: se suman sus pesos
    warning("La cartera repite emisores: se suman sus pesos")
    cart <- aggregate(peso ~ id, data = cart, FUN = sum)
  }
  if (abs(sum(cart$peso) - 1) > 1e-6) warning(sprintf("Los pesos suman %.6f (no 1): se usan tal cual", sum(cart$peso)))
  cart
}

construir_retornos <- function(dir, cart) {
  f <- function(x) file.path(dir, x)
  # ---- maestro: ticker -> id por vigencia ----
  maestro <- leer_chico(f("maestro_emisores.csv"))
  maestro$id <- trimws(maestro$id); maestro$ticker <- trimws(maestro$ticker)
  maestro$bolsa <- toupper(trimws(maestro$bolsa))
  maestro$desde <- a_fecha(maestro$desde)
  maestro$hasta <- a_fecha(maestro$hasta)          # 9999-12-31 = vigente

  scl <- leer_precios(f("precios_SCL.csv"), "SCL"); msg("precios_SCL: ", scl$filas, " filas")
  nyc <- leer_precios(f("precios_NYC.csv"), "NYC"); msg("precios_NYC: ", nyc$filas, " filas")

  tcd <- leer_chico(f("tipo_cambio.csv"))
  tc  <- data.frame(fecha = a_fecha(tcd[[1]]), x = a_num(tcd[[2]], attr(tcd, "chileno")))
  tc  <- tc[!is.na(tc$x) & tc$x > 0, ]
  tc  <- tc[order(tc$fecha), ]

  evd <- leer_chico(f("eventos_corporativos.csv"))
  ev  <- data.frame(ticker = trimws(evd$ticker), fecha = a_fecha(evd$fecha),
                    tipo = toupper(trimws(evd$tipo)), valor = a_num(evd$valor, attr(evd, "chileno")))

  sal <- leer_chico(f("salidas_de_bolsa.csv"))
  sal <- data.frame(id = trimws(sal$id), ultimo = a_fecha(sal$ultimo_dia),
                    rfinal = a_num(sal$retorno_final, attr(sal, "chileno")))

  # Regla 1: días del fondo = unión de las fechas de ambos archivos de precios
  U  <- sort(unique(c(unique(scl$fecha), unique(nyc$fecha))))
  nU <- length(U)
  ids <- sort(unique(maestro$id)); id_cod <- function(x) match(x, ids)

  # Regla 3: ticker -> id por vigencia (desde <= fecha <= hasta); tickers reutilizados posibles
  asignar_id <- function(ticker, fecha, mae) {
    mae  <- mae[order(mae$ticker, mae$desde), ]
    pos1 <- match(ticker, mae$ticker)
    nk   <- tabulate(match(mae$ticker, unique(mae$ticker)))[match(mae$ticker, unique(mae$ticker))]
    out  <- rep(NA_integer_, length(ticker))
    maxk <- if (nrow(mae)) max(nk) else 0
    for (j in seq_len(maxk) - 1L) {               # bucle sobre k (tickers reutilizados), no sobre filas
      cand <- pos1 + j
      ok <- !is.na(pos1) & is.na(out) & j < nk[pos1]
      ok[ok] <- fecha[ok] >= mae$desde[cand[ok]] & fecha[ok] <= mae$hasta[cand[ok]]
      out[ok] <- id_cod(mae$id[cand[ok]])
    }
    out
  }

  # Regla 2: par fecha-ticker repetido -> manda la versión MÁS ALTA (no el orden del archivo)
  limpiar <- function(p) {
    d   <- match(p$fecha, U)
    tk  <- match(p$ticker, unique(p$ticker))
    key <- tk * (nU + 1) + d
    o   <- order(key, -p$version)
    dup <- c(FALSE, diff(key[o]) == 0)
    keep <- o[!dup]
    mae <- maestro[maestro$bolsa == p$bolsa, ]
    id  <- asignar_id(p$ticker[keep], p$fecha[keep], mae)
    list(id = id, d = d[keep], precio = p$precio[keep], ndup = sum(dup))
  }
  a <- limpiar(scl); b <- limpiar(nyc)
  cal <- list(FILAS_SCL = scl$filas, FILAS_NYC = nyc$filas, DIAS_FONDO = nU, PARES_DUPLICADOS = a$ndup + b$ndup)
  rm(scl, nyc); invisible(gc())

  # Regla 5: tipo de cambio LOCF sobre U (último valor disponible en o antes de la fecha)
  cal$DIAS_FONDO_SIN_TC <- sum(!(U %in% tc$fecha))
  i_tc <- findInterval(as.numeric(U), as.numeric(tc$fecha))
  fxU  <- ifelse(i_tc > 0, tc$x[pmax(i_tc, 1)], NA_real_)
  if (anyNA(fxU)) { warning(sum(is.na(fxU)), " días antes del primer tipo de cambio: se usa el primero")
                    fxU[is.na(fxU)] <- tc$x[1] }

  pan <- data.frame(id = c(a$id, b$id), d = c(a$d, b$d), p = c(a$precio, b$precio),
                    scl = c(rep(TRUE, length(a$id)), rep(FALSE, length(b$id))))
  rm(a, b); pan <- pan[!is.na(pan$id) & !is.na(pan$p), ]

  # Regla 4: las filas posteriores a ultimo_dia no cuentan
  sal <- sal[!is.na(id_cod(sal$id)), ]
  ult <- rep(NA_real_, length(ids)); ult[id_cod(sal$id)] <- as.numeric(sal$ultimo)
  post <- !is.na(ult[pan$id]) & as.numeric(U[pan$d]) > ult[pan$id]
  cal$FILAS_POST_SALIDA <- sum(post)
  pan <- pan[!post, ]
  pan$x <- ifelse(pan$scl, fxU[pan$d], 1)          # precio de Santiago / TC de su fecha

  # Regla 6: eventos por vigencia (TODOS los emisores: el índice los necesita)
  idc_cart <- id_cod(cart$id)
  if (anyNA(idc_cart)) warning("La cartera tiene ids que no están en el maestro: ",
                               paste(cart$id[is.na(idc_cart)], collapse = ", "))
  ev$idc <- asignar_id(ev$ticker, ev$fecha, maestro)
  ev$d   <- match(ev$fecha, U)
  cal$SPLITS_CARTERA     <- sum(ev$tipo == "SPLIT" & ev$idc %in% idc_cart)
  cal$DIVIDENDOS_CARTERA <- sum(ev$tipo %in% c("DIVIDENDO", "DIVIDEND") & ev$idc %in% idc_cart)
  cal$EMISORES_CON_CAMBIO_TICKER <- sum(tapply(maestro$ticker, maestro$id, function(x) length(unique(x))) > 1)
  evu <- ev[!is.na(ev$idc) & !is.na(ev$d) & !is.na(ev$valor), ]
  kE  <- evu[evu$tipo == "SPLIT" & evu$valor > 0, ]
  dE  <- evu[evu$tipo %in% c("DIVIDENDO", "DIVIDEND"), ]
  clave <- function(id, d) as.numeric(id) * (nU + 1) + as.numeric(d)
  suma_por_clave <- function(k, x) { g <- rowsum(x, k); list(k = as.numeric(rownames(g)), s = g[, 1]) }
  cl_pan <- clave(pan$id, pan$d)
  pan$k <- 1; pan$D <- 0
  if (nrow(kE)) { a_k <- suma_por_clave(clave(kE$idc, kE$d), log(kE$valor))     # producto de splits del día
                  m <- match(cl_pan, a_k$k); pan$k[!is.na(m)] <- exp(a_k$s[m[!is.na(m)]]) }
  if (nrow(dE)) { a_d <- suma_por_clave(clave(dE$idc, dE$d), dE$valor)          # suma de dividendos del día
                  m <- match(cl_pan, a_d$k); pan$D[!is.na(m)] <- a_d$s[m[!is.na(m)]] }
  rm(cl_pan)

  # Retorno total y de precio en USD entre filas consecutivas del mismo emisor:
  #   total:  r_t  = ((P_t k_t + D_t)/X_t) / (P_t'/X_t') - 1
  #   precio: rP_t = ((P_t k_t)/X_t)       / (P_t'/X_t') - 1
  pan  <- pan[order(pan$id, pan$d), ]
  n_p  <- nrow(pan)
  base <- c(NA, (pan$p / pan$x)[-n_p])
  pan$r  <- ((pan$p * pan$k + pan$D) / pan$x) / base - 1
  pan$rp <- ((pan$p * pan$k) / pan$x) / base - 1
  primera <- c(TRUE, pan$id[-1] != pan$id[-n_p])   # primera fila de cada emisor: sin retorno
  pan$r[primera] <- NA; pan$rp[primera] <- NA
  ret <- pan[!is.na(pan$r), c("id", "d", "r", "rp")]
  rm(pan, base); invisible(gc())

  # Salidas: retorno_final el primer día del fondo POSTERIOR a ultimo_dia; después, caja (retorno 0)
  d_sal <- findInterval(as.numeric(sal$ultimo), as.numeric(U)) + 1L
  okS   <- d_sal <= nU & !is.na(sal$rfinal)
  if (any(okS)) ret <- rbind(ret, data.frame(id = id_cod(sal$id[okS]), d = d_sal[okS],
                                             r = sal$rfinal[okS], rp = sal$rfinal[okS]))

  # Regla 8: índice = promedio simple de TODOS los emisores con retorno ese día; 0 si ninguno
  suma_dia <- function(d, x) { s <- numeric(nU); g <- rowsum(x, as.integer(d)); s[as.integer(rownames(g))] <- g[, 1]; s }
  cnt <- tabulate(ret$d, nbins = nU)
  rmU <- ifelse(cnt > 0, suma_dia(ret$d, ret$r) / pmax(cnt, 1), 0)

  # Regla 7: cartera con pesos fijos (rebalanceo diario); día sin fila del emisor = 0
  rc <- ret[ret$id %in% idc_cart, ]
  rc$w <- cart$peso[match(rc$id, idc_cart)]
  rtU <- numeric(nU); rpU <- numeric(nU)
  if (nrow(rc)) { rtU <- suma_dia(rc$d, rc$w * rc$r); rpU <- suma_dia(rc$d, rc$w * rc$rp) }
  msg("retornos listos: ", nU, " días del fondo, ", nrow(ret), " retornos de emisores")
  list(U = U, rt = rtU, rp = rpU, rm = rmU, calidad = cal)
}
