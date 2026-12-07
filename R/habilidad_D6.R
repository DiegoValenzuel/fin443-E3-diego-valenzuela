# =============================================================================
# habilidad_D6.R - ¿Habilidad o suerte? ¿Qué modelo de volatilidad pronostica mejor?
# (reglas del enunciado del D6): tasa libre de riesgo del T-bill, t clásico y de Newey-West,
# alfa y beta con errores HAC, GARCH(1,1) estimado en grilla y validación fuera de muestra (QLIKE).
# =============================================================================

# ---- B. tbill_3m.csv tal como lo publica el proveedor (fechas mm/dd/aaaa, "." = sin dato, % anual)
leer_tbill <- function(archivo) {
  lin <- readLines(archivo, warn = FALSE, encoding = "UTF-8")
  lin[1] <- sub(paste0("^", BOM), "", lin[1])
  filas <- length(lin) - 1                         # filas de datos tal como vienen (sin el encabezado)
  s <- if (lengths(regmatches(lin[1], gregexpr(";", lin[1]))) > lengths(regmatches(lin[1], gregexpr(",", lin[1])))) ";" else ","
  tbd <- read.table(text = lin, sep = s, header = TRUE, colClasses = "character", quote = "\"",
                    na.strings = character(0), comment.char = "", strip.white = TRUE, fill = TRUE, check.names = FALSE)
  nm  <- tolower(trimws(names(tbd)))
  j_v <- if ("dtb3" %in% nm) match("dtb3", nm) else 2
  j_f <- c(grep("date|fecha", nm), 1)[1]
  f_tx <- trimws(gsub('"', "", tbd[[j_f]]))
  v_tx <- gsub("[[:space:]%]", "", tbd[[j_v]])
  tasa <- suppressWarnings(as.numeric(sub(",", ".", v_tx, fixed = TRUE)))   # "." , "", "ND" -> NA
  tasa[!is.finite(tasa)] <- NA
  # Fecha fila por fila; con barra: si algún primer campo pasa de 12 es dd/mm, si no mm/dd (EE.UU.)
  fe <- rep(as.Date(NA), length(f_tx))
  k_iso <- grepl("^\\d{4}-\\d{1,2}-\\d{1,2}$", f_tx); fe[k_iso] <- as.Date(f_tx[k_iso], "%Y-%m-%d")
  k_ymd <- grepl("^\\d{4}/\\d{1,2}/\\d{1,2}$", f_tx); fe[k_ymd] <- as.Date(f_tx[k_ymd], "%Y/%m/%d")
  k_8   <- grepl("^\\d{8}$", f_tx);                    fe[k_8]   <- as.Date(f_tx[k_8], "%Y%m%d")
  k_bar <- grepl("^\\d{1,2}[/-]\\d{1,2}[/-]\\d{4}$", f_tx)
  if (any(k_bar)) {
    pz <- do.call(rbind, strsplit(f_tx[k_bar], "[/-]"))
    c1 <- as.integer(pz[, 1]); c2 <- as.integer(pz[, 2]); yy <- as.integer(pz[, 3])
    dia_primero <- any(c1 > 12)
    ddd <- if (dia_primero) c1 else c2; mmm <- if (dia_primero) c2 else c1
    fe[k_bar] <- as.Date(sprintf("%04d-%02d-%02d", yy, mmm, ddd), "%Y-%m-%d")
    msg("tbill: fechas con barra leídas como ", if (dia_primero) "dd/mm/aaaa" else "mm/dd/aaaa")
  }
  if (any(is.na(fe))) warning(sum(is.na(fe)), " filas de tbill_3m.csv con fecha ilegible: se descartan")
  tasa <- ifelse(!is.na(tasa) & tasa > 25, tasa / 100, tasa)               # > 25: puntos base
  valida <- !is.na(fe) & !is.na(tasa)
  tb <- data.frame(f = fe[valida], y = tasa[valida], o = which(valida))
  tb <- tb[order(tb$f, tb$o), ]
  tb <- tb[!duplicated(tb$f, fromLast = TRUE), ]                            # fecha repetida: la última
  if (nrow(tb) == 0) stop("tbill_3m.csv no tiene ninguna cotización válida")
  list(tb = tb, filas = filas, faltantes = filas - sum(valida))
}

w_bart <- function(j, L) 1 - j / (L + 1)            # pesos de Bartlett
nw_var <- function(x, L) {                          # varianza de largo plazo de Newey-West (gamma_j con 1/n)
  m <- length(x); d <- x - mean(x)
  V <- sum(d * d) / m
  for (j in seq_len(L)) V <- V + 2 * w_bart(j, L) * sum(d[(j + 1):m] * d[1:(m - j)]) / m
  V
}
# Recursión GARCH con varianza objetivo: h[1] = s_obj; devuelve m+1 valores (el último = día siguiente)
garch_s2 <- function(x, a, b, s_obj) {
  m <- length(x); h <- numeric(m + 1); h[1] <- s_obj; om <- (1 - a - b) * s_obj
  for (t in 2:(m + 1)) h[t] <- om + a * x[t - 1]^2 + b * h[t - 1]
  h
}
ewma_s2 <- function(x, lam, s_obj) {
  m <- length(x); h <- numeric(m + 1); h[1] <- s_obj
  for (t in 2:(m + 1)) h[t] <- lam * h[t - 1] + (1 - lam) * x[t - 1]^2
  h
}
logver <- function(h, x) -0.5 * sum(log(2 * pi) + log(h) + x^2 / h)

# Autopruebas con los ejemplos de la clase (se detienen si alguien rompe una función)
x6 <- c(2, 3, 4, 3, 1, -1)
stopifnot(abs(sqrt(nw_var(x6, 1) / 6) - 0.7817) < 1e-4)
h_ej <- garch_s2(c(2, -1), 0.10, 0.85, s_obj = 1)
stopifnot(abs(h_ej[2] - 1.30) < 1e-12, abs(h_ej[3] - 1.255) < 1e-12)

habilidad_D6 <- function(serie, prm, dir) {
  inicio <- fecha_de(prm, "inicio"); fin_est <- fecha_de(prm, "fin_estimacion")
  alfa <- nivel_de(num_de(prm, "alfa")); v <- as.integer(round(num_de(prm, "ventana")))
  lambda <- num_de(prm, "lambda"); a_d4 <- num_de(prm, "garch_alfa_d4"); b_d4 <- num_de(prm, "garch_beta_d4")
  if (anyNA(c(alfa, v, lambda, a_d4, b_d4))) stop("parametros_D6.csv: falta un parámetro o no es numérico")
  A <- 252

  # ---- A. muestras: DM = inicio..fin_estimacion ; FM = el resto hasta el último día del panel
  sel <- serie$U >= inicio
  fechas <- serie$U[sel]; r <- serie$rt[sel]; rm_t <- serie$rm[sel]
  N <- length(r); IS <- fechas <= fin_est; n <- sum(IS)
  if (n < 30) stop("D6: la muestra dentro de muestra tiene solo ", n, " días")

  # ---- B. tasa libre de riesgo: última cotización válida en o antes de cada día (LOCF)
  tbl <- leer_tbill(file.path(dir, "tbill_3m.csv")); tb <- tbl$tb
  i_rf <- findInterval(as.numeric(fechas), as.numeric(tb$f))
  if (any(i_rf == 0)) warning(sum(i_rf == 0), " días del fondo antes de la primera cotización: se usa la primera")
  rf_pct <- tb$y[pmax(i_rf, 1)]; rf <- rf_pct / 100 / A
  cal <- list(FILAS_TBILL = tbl$filas, TBILL_FALTANTES = tbl$faltantes,
              DIAS_FONDO_SIN_TBILL = sum(!(fechas %in% tb$f)), RF_PROMEDIO_PCT = mean(rf_pct[IS]))
  e <- r - rf; em <- rm_t - rf

  # ---- C. ¿habilidad o suerte? (dentro de muestra)
  eI <- e[IS]; emI <- em[IS]
  L <- floor(4 * (n / 100)^(2 / 9))
  MEDIA <- mean(eI)
  T_CL  <- MEDIA / (sd(eI) / sqrt(n))
  T_NW  <- MEDIA / sqrt(nw_var(eI, L) / n)
  X <- cbind(1, emI); XtXi <- solve(crossprod(X))
  bet <- as.vector(XtXi %*% crossprod(X, eI)); u <- as.vector(eI - X %*% bet)
  se_cl <- sqrt(diag(XtXi) * sum(u^2) / (n - 2))
  Xu <- X * u; S <- crossprod(Xu)
  for (j in seq_len(L)) { G <- crossprod(Xu[(j + 1):n, , drop = FALSE], Xu[1:(n - j), , drop = FALSE])
                          S <- S + w_bart(j, L) * (G + t(G)) }
  se_nw <- sqrt(diag(XtXi %*% S %*% XtXi))          # sin corrección por grados de libertad
  fit <- lm(eI ~ emI)                               # control: mismos coeficientes que lm()
  if (max(abs(coef(fit) / bet - 1)) > 1e-7) warning("Control contra lm(): los coeficientes no cuadran")

  # ---- D. GARCH(1,1) estimado en grilla, sobre r con media cero
  rI <- r[IS]; s0 <- var(rI)
  mejor <- -Inf; GA <- NA; GB <- NA
  for (ka in 1:30) for (kb in 50:98) {              # enteros/100: sin errores de redondeo en la grilla
    if (ka + kb >= 99.5) next
    l <- logver(garch_s2(rI, ka / 100, kb / 100, s0)[1:n], rI)
    if (l > mejor) { mejor <- l; GA <- ka / 100; GB <- kb / 100 }   # empate: queda el primero
  }
  LOGVER_D4 <- logver(garch_s2(rI, a_d4, b_d4, s0)[1:n], rI)
  LOGVER_RM <- logver(ewma_s2(rI, lambda, s0)[1:n], rI)

  # ---- E. fuera de muestra: pronóstico de t con información hasta t-1
  h_g <- garch_s2(r, GA, GB, s0); h_e <- ewma_s2(r, lambda, s0)
  oos <- which(!IS); N_OOS <- length(oos)
  if (N_OOS == 0) stop("D6: no hay días fuera de muestra")
  h_h <- vapply(oos, function(t) var(r[max(1, t - v):(t - 1)]), 0)  # últimos 'ventana' retornos ANTERIORES
  ro <- r[oos]
  qlike <- function(h) mean(log(h) + ro^2 / h)
  Q <- c(qlike(h_h), qlike(h_e[oos]), qlike(h_g[oos]))
  z <- qnorm(alfa)
  I_g <- as.integer(-ro > z * sqrt(h_g[oos])); I_h <- as.integer(-ro > z * sqrt(h_h)); I_e <- as.integer(-ro > z * sqrt(h_e[oos]))
  pk <- function(I) pchisq(kupiec(I, alfa), df = 1, lower.tail = FALSE)

  nombres <- c("N_IS", "MEDIA_EXCESO", "T_CLASICO", "NW_LAGS", "T_NW", "ALFA_ANUAL", "BETA", "T_ALFA_CLASICO",
               "T_ALFA_NW", "T_BETA_NW", "GARCH_ALFA", "GARCH_BETA", "GARCH_PERSISTENCIA", "GARCH_VIDA_MEDIA",
               "GARCH_LOGVER", "LOGVER_D4", "LOGVER_RM", "N_OOS", "QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH",
               "MEJOR_MODELO", "INCUMPL_GARCH_OOS", "KUPIEC_PVALOR_GARCH_OOS", "VOL_GARCH_SIGUIENTE",
               # extras para el memo
               "INCUMPL_HIST_OOS", "KUPIEC_PVALOR_HIST_OOS", "INCUMPL_EWMA_OOS", "KUPIEC_PVALOR_EWMA_OOS")
  valores <- c(n, MEDIA, T_CL, L, T_NW, A * bet[1], bet[2], bet[1] / se_cl[1], bet[1] / se_nw[1], bet[2] / se_nw[2],
               GA, GB, GA + GB, log(0.5) / log(GA + GB), mejor, LOGVER_D4, LOGVER_RM, N_OOS, Q, which.min(Q),
               sum(I_g), pk(I_g), sqrt(A * h_g[N + 1]), sum(I_h), pk(I_h), sum(I_e), pk(I_e))
  met <- setNames(valores, nombres)
  msg(sprintf("D6: DM n = %d, FM = %d | t NW media %.2f | alfa anual %.4f (t NW %.2f) | GARCH %.2f/%.2f | QLIKE %.4f %.4f %.4f -> mejor %d",
              n, N_OOS, T_NW, A * bet[1], bet[1] / se_nw[1], GA, GB, Q[1], Q[2], Q[3], which.min(Q)))
  oos_df <- data.frame(fecha = format(fechas[oos], "%Y-%m-%d"), r = ro, h_hist = h_h, h_ewma = h_e[oos], h_garch = h_g[oos])
  list(met = met, cal = cal, oos = oos_df)
}
