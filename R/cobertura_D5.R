# =============================================================================
# cobertura_D5.R - ¿Cubrimos el fondo? Curva NSS, opciones (BS, binomial, Monte Carlo) y bonos
# (reglas del enunciado del D5). Solo información disponible a la fecha de valoración.
# =============================================================================

# ---- A. Curva: cotizaciones válidas -> tasa cero continua -> Nelson-Siegel-Svensson
curva_nss <- function(archivo) {
  tm <- leer_chico(archivo)                        # la '# Nota del proveedor' (que miente) se descarta
  for (cc in c("instrumento", "plazo", "unidad", "tasa", "convencion", "estado", "version"))
    if (!cc %in% names(tm)) stop(basename(archivo), ": falta la columna ", cc)
  cal <- list(FILAS_TASAS = nrow(tm))
  # (a) instrumento repetido -> manda la versión más alta
  tm$inst <- toupper(trimws(tm$instrumento))
  tm$ver  <- suppressWarnings(as.numeric(sub(",", ".", tm$version, fixed = TRUE)))
  tm$ver[is.na(tm$ver)] <- 0
  tm <- tm[order(tm$inst, -tm$ver), ]
  viejas <- duplicated(tm$inst)
  cal$FILAS_VERSION_ANTIGUA <- sum(viejas); tm <- tm[!viejas, ]
  # (b) solo estado 'ok'
  ok_est <- tolower(trimws(tm$estado)) == "ok"
  cal$FILAS_STALE <- sum(!ok_est); tm <- tm[ok_est, ]
  cal$TASAS_USADAS <- nrow(tm)
  if (nrow(tm) < 4) stop("Quedan menos de 4 tasas válidas: no se puede ajustar NSS")
  # (c) escala: una tasa del Tesoro >= 25 % no existe -> valor >= 0,25 (o con '%') viene en porcentaje
  tx <- gsub("\\s", "", tm$tasa); con_signo <- grepl("%", tx, fixed = TRUE)
  y  <- as.numeric(sub(",", ".", gsub("%", "", tx, fixed = TRUE), fixed = TRUE))
  if (anyNA(y)) stop("tasas_mercado.csv: tasa no numérica en ", paste(tm$instrumento[is.na(y)], collapse = ", "))
  en_pct <- con_signo | y >= 0.25; y[en_pct] <- y[en_pct] / 100
  cal$TASAS_EN_PORCENTAJE <- sum(en_pct)
  # (d) plazo en años: días/365, meses/12
  un <- tolower(sin_tilde(trimws(tm$unidad)))
  pz <- as.numeric(sub(",", ".", trimws(tm$plazo), fixed = TRUE))
  es_dia <- grepl("^d", un); es_mes <- grepl("^m", un); es_sem <- grepl("^(sem|w)", un)
  m_anos <- ifelse(es_dia, pz / 365, ifelse(es_mes, pz / 12, ifelse(es_sem, pz * 7 / 365, pz)))
  cal$PLAZOS_EN_DIAS <- sum(es_dia); cal$PLAZOS_EN_MESES <- sum(es_mes)
  if (any(!is.finite(m_anos) | m_anos <= 0)) stop("tasas_mercado.csv: hay plazos no positivos")
  # (e) convención de CADA fila -> tasa cero continua (la nota dice "todas continuas": es falso)
  cv <- tolower(sin_tilde(trimws(tm$convencion)))
  es_cont <- grepl("cont", cv)
  es_efec <- !es_cont & grepl("efec|compuesta", cv)
  es_nsem <- !es_cont & !es_efec & grepl("semestral|semi", cv)
  frec_nom <- ifelse(es_nsem, 2, ifelse(grepl("trimestral", cv), 4, ifelse(grepl("mensual", cv), 12,
                     ifelse(grepl("nominal", cv), 1, NA))))
  desconocida <- !es_cont & !es_efec & is.na(frec_nom)
  if (any(desconocida)) warning("Convención no reconocida (se trata como continua): ", paste(unique(cv[desconocida]), collapse = ", "))
  z_obs <- ifelse(es_efec, log1p(y), ifelse(!es_cont & !is.na(frec_nom), frec_nom * log1p(y / frec_nom), y))
  cal$TASAS_CONTINUAS <- sum(es_cont); cal$TASAS_EFECTIVAS <- sum(es_efec); cal$TASAS_NOMINAL_SEMESTRAL <- sum(es_nsem)
  curva <- data.frame(instrumento = tm$instrumento, m = m_anos, z = z_obs)
  curva <- curva[order(curva$m), ]
  # (f) NSS: grilla tau1 = 0,25..5 (externa) x tau2 = 5,5..20 (interna), betas por MCO; gana la menor SSE
  #     (ante empate, la primera: which.min toma la primera)
  f1 <- function(x) { out <- rep(1, length(x)); k <- x != 0; out[k] <- (1 - exp(-x[k])) / x[k]; out }
  X_nss <- function(m, t1, t2) { a <- f1(m / t1); b <- f1(m / t2); cbind(1, a, a - exp(-m / t1), b - exp(-m / t2)) }
  grilla <- expand.grid(t2 = seq(5.5, 20, by = 0.5), t1 = seq(0.25, 5, by = 0.25))[, c("t1", "t2")]
  sse <- numeric(nrow(grilla)); betas <- matrix(NA_real_, nrow(grilla), 4)
  for (i in seq_len(nrow(grilla))) {
    Xm <- X_nss(curva$m, grilla$t1[i], grilla$t2[i]); b <- qr.coef(qr(Xm), curva$z)
    if (anyNA(b)) { sse[i] <- Inf; next }
    betas[i, ] <- b; sse[i] <- sum((curva$z - Xm %*% b)^2)
  }
  i_b <- which.min(sse)
  beta <- betas[i_b, ]; tau1 <- grilla$t1[i_b]; tau2 <- grilla$t2[i_b]
  zf <- function(m) as.vector(X_nss(m, tau1, tau2) %*% beta)
  stopifnot(abs(zf(0) - (beta[1] + beta[2])) < 1e-12, abs(zf(1e6) - beta[1]) < 1e-4)   # límites de la curva
  list(z = zf, beta = beta, tau1 = tau1, tau2 = tau2, rmse_pb = sqrt(sse[i_b] / nrow(curva)) * 1e4,
       cal = cal, puntos = curva)
}

# ---- Black-Scholes-Merton con dividendo continuo
bs_merton <- function(S, K, r, q, s, T) {
  d1 <- (log(S / K) + (r - q + s^2 / 2) * T) / (s * sqrt(T)); d2 <- d1 - s * sqrt(T)
  list(call = S * exp(-q * T) * pnorm(d1) - K * exp(-r * T) * pnorm(d2),
       put  = K * exp(-r * T) * pnorm(-d2) - S * exp(-q * T) * pnorm(-d1), d1 = d1, d2 = d2)
}

# Restar n meses a una fecha; si el día no existe en el mes de llegada, el último día del mes
restar_meses <- function(f, n) {
  lt <- as.POSIXlt(f); tot <- (lt$year + 1900) * 12 + lt$mon - n
  yy <- tot %/% 12; mm <- tot %% 12 + 1
  fin_mes <- as.POSIXlt(as.Date(sprintf("%04d-%02d-01", yy + (mm == 12), mm %% 12 + 1)) - 1)$mday
  as.Date(sprintf("%04d-%02d-%02d", yy, mm, pmin(lt$mday, fin_mes)))
}

cobertura_D5 <- function(serie, prm, dir) {
  fecha_val <- fecha_de(prm, "fecha_valoracion"); inicio <- fecha_de(prm, "inicio")
  v <- as.integer(round(num_de(prm, "ventana"))); lambda <- num_de(prm, "lambda")
  g_a <- num_de(prm, "garch_alfa"); g_b <- num_de(prm, "garch_beta")
  S0 <- num_de(prm, "s0"); k_put <- num_de(prm, "k_put"); T_op <- num_de(prm, "t")
  H <- as.integer(round(num_de(prm, "horizonte_dias"))); N_bin <- as.integer(round(num_de(prm, "n_binomial")))
  n_mc <- as.integer(round(num_de(prm, "n_mc"))); semilla <- as.integer(round(num_de(prm, "semilla_mc")))
  shock <- num_de(prm, "shock_pb") / 1e4
  if (anyNA(c(v, lambda, g_a, g_b, S0, k_put, T_op, H, N_bin, n_mc, semilla, shock)))
    stop("parametros_D5.csv: falta un parámetro o no es numérico")
  A <- 252

  # ---- curva
  cu <- curva_nss(file.path(dir, "tasas_mercado.csv"))
  r_T <- cu$z(T_op)
  msg(sprintf("D5 curva: tau1 = %.2f, tau2 = %.1f, RMSE = %.3f pb, r = z(T) = %.6f", cu$tau1, cu$tau2, cu$rmse_pb, r_T))

  # ---- subyacente: cuota SIN dividendos, solo hasta la fecha de valoración (sin look-ahead)
  sel <- serie$U >= inicio & serie$U <= fecha_val
  fechas <- serie$U[sel]; rt <- serie$rt[sel]; rp <- serie$rp[sel]; rd <- rt - rp
  n <- length(rp)
  if (n <= v + 1) stop("D5: la muestra (", n, " días) no alcanza para la ventana de ", v)
  if (max(fechas) != fecha_val) warning("La fecha de valoración no es día del fondo: el último dato es ", format(max(fechas)))
  q <- log(1 + sum(rd[max(1, n - 251):n]))                        # dividendos de los últimos 252 días
  sig_hist <- sd(rp[(n - v + 1):n]) * sqrt(A)
  s2 <- rep(NA_real_, n); s2[v + 1] <- var(rp[1:v])
  for (t in (v + 2):n) s2[t] <- lambda * s2[t - 1] + (1 - lambda) * rp[t - 1]^2
  sig_ewma <- sqrt(A * (lambda * s2[n] + (1 - lambda) * rp[n]^2))
  s2_lp <- var(rp[1:v]); omega <- (1 - g_a - g_b) * s2_lp
  g2 <- rep(NA_real_, n); g2[v + 1] <- s2_lp
  for (t in (v + 2):n) g2[t] <- omega + g_a * rp[t - 1]^2 + g_b * g2[t - 1]
  g2_sig <- omega + g_a * rp[n]^2 + g_b * g2[n]                  # varianza del día siguiente (k = 1)
  s2_h <- s2_lp + (g_a + g_b)^(0:(H - 1)) * (g2_sig - s2_lp)      # E[s2_{n+k}], k = 1..H
  sig_garch <- sqrt(A * mean(s2_h))                               # sigma de la valoración
  if (any(rd < -1e-12)) warning("Hay días con parte de dividendo negativa: revise eventos_corporativos.csv")

  # ---- opciones europeas sobre la cuota
  K <- k_put * S0
  o <- bs_merton(S0, K, r_T, q, sig_garch, T_op)
  BS_PUT <- o$put; BS_CALL <- o$call
  PARIDAD <- BS_CALL - BS_PUT - (S0 * exp(-q * T_op) - K * exp(-r_T * T_op))
  dt <- T_op / N_bin; u <- exp(sig_garch * sqrt(dt)); dd <- 1 / u          # binomial CRR
  p_rn <- (exp((r_T - q) * dt) - dd) / (u - dd)
  j <- 0:N_bin; Vb <- pmax(K - S0 * u^j * dd^(N_bin - j), 0)
  for (i in seq_len(N_bin)) Vb <- exp(-r_T * dt) * (p_rn * Vb[-1] + (1 - p_rn) * Vb[-length(Vb)])
  BIN_PUT <- Vb[1]
  set.seed(semilla); n_par <- n_mc %/% 2; Z <- rnorm(n_par)                # Monte Carlo antitético
  deriva <- (r_T - q - sig_garch^2 / 2) * T_op; vol <- sig_garch * sqrt(T_op)
  pago <- (pmax(K - S0 * exp(deriva + vol * Z), 0) + pmax(K - S0 * exp(deriva - vol * Z), 0)) / 2
  MC_PUT <- exp(-r_T * T_op) * mean(pago); MC_SE <- exp(-r_T * T_op) * sd(pago) / sqrt(n_par)
  PUT_DELTA <- -exp(-q * T_op) * pnorm(-o$d1)
  PUT_GAMMA <- exp(-q * T_op) * dnorm(o$d1) / (S0 * sig_garch * sqrt(T_op))
  PUT_VEGA  <- S0 * exp(-q * T_op) * dnorm(o$d1) * sqrt(T_op) / 100     # por 1 punto porcentual de sigma
  PROB_EJ   <- pnorm(-o$d2)
  PUT_HIST <- bs_merton(S0, K, r_T, q, sig_hist, T_op)$put
  PUT_EWMA <- bs_merton(S0, K, r_T, q, sig_ewma, T_op)$put
  PERD_MAX <- (S0 - K + BS_PUT * exp(r_T * T_op)) / S0
  f_collar <- function(kc) bs_merton(S0, kc, r_T, q, sig_garch, T_op)$call - BS_PUT   # decrece en kc
  if (f_collar(S0) <= 0) {
    warning("La call en S0 ya vale menos que la put: no hay collar de costo cero con Kc > S0"); K_COLLAR <- NA_real_
  } else {
    hi <- 2 * S0; while (f_collar(hi) > 0) hi <- 2 * hi
    K_COLLAR <- uniroot(f_collar, c(S0, hi), tol = 1e-12, maxiter = 1000)$root
  }

  # ---- bonos vigentes: flujos, valor con la curva NSS, D, C, DV01 y shock paralelo
  bo <- leer_chico(file.path(dir, "bonos_fondo.csv")); chb <- attr(bo, "chileno")
  bo$nom <- a_num(bo$nominal_usd_mm, chb); bo$cup <- a_num(bo$cupon_anual_pct, chb)
  bo$frec <- a_num(bo$frecuencia, chb); bo$venc <- a_fecha(bo$vencimiento)
  vig <- bo$venc > fecha_val
  flujos <- NULL
  for (i in which(vig)) {                          # bucle sobre bonos (pocos)
    fr <- bo$frec[i]
    if (is.na(fr) || fr <= 0 || is.na(bo$cup[i]) || bo$cup[i] == 0) {   # cero cupón: solo el nominal
      fch <- bo$venc[i]; cf <- bo$nom[i]
    } else {
      paso <- 12 / fr
      kmax <- ceiling(as.numeric(bo$venc[i] - fecha_val) / 365 * fr) + 2
      fch  <- restar_meses(bo$venc[i], (0:kmax) * paso)
      fch  <- fch[fch > fecha_val]
      cf   <- rep(bo$nom[i] * bo$cup[i] / 100 / fr, length(fch))
      cf[fch == bo$venc[i]] <- cf[fch == bo$venc[i]] + bo$nom[i]        # al vencimiento, además, el nominal
    }
    flujos <- rbind(flujos, data.frame(bono = bo$bono[i], fecha = fch, cf = cf))
  }
  if (is.null(flujos)) stop("No hay bonos vigentes a la fecha de valoración")
  flujos$t <- as.numeric(flujos$fecha - fecha_val) / 365
  z_fl <- cu$z(flujos$t)
  valor <- function(h) sum(flujos$cf * exp(-(z_fl + h) * flujos$t))
  h <- 1e-4; V0 <- valor(0); Vm <- valor(-h); Vp <- valor(h)
  DUR <- (Vm - Vp) / (2 * V0 * h); CONV <- (Vp + Vm - 2 * V0) / (V0 * h^2); DV01 <- (Vm - Vp) / 2
  CAMBIO_REAL <- valor(shock) / V0 - 1

  nombres <- c("NSS_B0", "NSS_B1", "NSS_B2", "NSS_B3", "NSS_TAU1", "NSS_TAU2", "NSS_RMSE_PB", "R_T",
               "N_DIAS_HIST", "Q_DIVIDENDOS", "SIGMA_HIST", "SIGMA_EWMA", "SIGMA_GARCH_T",
               "BS_PUT", "BS_CALL", "PARIDAD", "BIN_PUT", "MC_PUT", "MC_SE", "PUT_DELTA", "PUT_GAMMA", "PUT_VEGA",
               "PROB_EJERCICIO", "BS_PUT_SIGMA_HIST", "BS_PUT_SIGMA_EWMA", "PERDIDA_MAX_CUBIERTA", "COLLAR_K_CALL",
               "N_BONOS_VIGENTES", "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "DV01",
               "CAMBIO_SHOCK_REAL", "CAMBIO_SHOCK_DURACION", "CAMBIO_SHOCK_DUR_CONV")
  valores <- c(cu$beta, cu$tau1, cu$tau2, cu$rmse_pb, r_T, n, q, sig_hist, sig_ewma, sig_garch,
               BS_PUT, BS_CALL, PARIDAD, BIN_PUT, MC_PUT, MC_SE, PUT_DELTA, PUT_GAMMA, PUT_VEGA, PROB_EJ,
               PUT_HIST, PUT_EWMA, PERD_MAX, K_COLLAR, sum(vig), V0, DUR, CONV, DV01,
               CAMBIO_REAL, -DUR * shock, -DUR * shock + 0.5 * CONV * shock^2)
  met <- setNames(valores, nombres)
  cal <- cu$cal; cal$BONOS_VENCIDOS <- sum(!vig)
  msg(sprintf("D5: n = %d | q = %.4f | sigma hist %.4f / EWMA %.4f / GARCH %.4f | put %.4f (bin %.4f, MC %.4f) | collar %.3f | V = %.3f MM, D = %.3f",
              n, q, sig_hist, sig_ewma, sig_garch, BS_PUT, BIN_PUT, MC_PUT, K_COLLAR, V0, DUR))
  if (abs(BIN_PUT / BS_PUT - 1) > 0.01) warning("D5: binomial y Black-Scholes difieren más de 1 %")
  if (abs(MC_PUT - BS_PUT) > 4 * MC_SE) warning("D5: Monte Carlo a más de 4 errores estándar de Black-Scholes")
  list(met = met, cal = cal, flujos = flujos)
}
