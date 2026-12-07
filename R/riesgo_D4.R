# =============================================================================
# riesgo_D4.R - ¿Cuánto puede perder la cartera en un día? (reglas de riesgo del enunciado del D4)
# VaR y ES histórico y normal, backtest de 5 modelos (histórico, normal, RiskMetrics, GARCH con
# parámetros dados y FHS), Kupiec, Christoffersen, Z2 de Acerbi-Székely y contra el mercado.
# Muestra: días del fondo con fecha >= inicio (parametros_riesgo.csv), hasta el último día del panel.
# =============================================================================
riesgo_D4 <- function(serie, prm) {
  alfa   <- nivel_de(num_de(prm, "alfa"))
  v      <- as.integer(round(num_de(prm, "ventana")))
  inicio <- fecha_de(prm, "inicio")
  lambda <- num_de(prm, "lambda")
  g_a    <- num_de(prm, "garch_alfa"); g_b <- num_de(prm, "garch_beta")
  if (anyNA(c(alfa, v, lambda, g_a, g_b))) stop("parametros_riesgo.csv: falta un parámetro o no es numérico")

  sel   <- serie$U >= inicio
  fecha <- serie$U[sel]; r <- serie$rt[sel]; rm_t <- serie$rm[sel]; L <- -r
  n <- length(L)
  if (n <= v) stop("D4: la muestra (", n, " días) no alcanza para una ventana de ", v)

  z  <- qnorm(alfa)
  qa <- function(x) quantile(x, alfa, names = FALSE, type = 7)   # interpolación lineal

  # --- toda la muestra
  VAR_HIST   <- qa(L)
  ES_HIST    <- mean(L[L >= VAR_HIST])
  VAR_NORMAL <- -mean(r) + sd(r) * z
  ES_NORMAL  <- -mean(r) + sd(r) * dnorm(z) / (1 - alfa)

  # --- backtest: t = v+1..n, siempre con las v pérdidas ANTERIORES (sin look-ahead)
  tt <- (v + 1):n; Tn <- length(tt)
  var_h <- es_h <- var_n <- numeric(Tn)
  for (i in seq_len(Tn)) {
    W <- L[(tt[i] - v):(tt[i] - 1)]
    var_h[i] <- qa(W)
    es_h[i]  <- mean(W[W >= var_h[i]])
    var_n[i] <- mean(W) + sd(W) * z                 # = -media(r) + s z
  }
  # RiskMetrics: sigma2_{v+1} = varianza muestral de r_1..r_v; GARCH: omega = (1-a-b) sigma2_{v+1}
  s2 <- rep(NA_real_, n); s2[v + 1] <- var(r[1:v])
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
  P_h <- pruebas_bt(I_h, alfa); P_n <- pruebas_bt(I_n, alfa); P_r <- pruebas_bt(I_r, alfa)
  P_g <- pruebas_bt(I_g, alfa); P_f <- pruebas_bt(I_f, alfa)
  ES_BT_Z2 <- sum(Lb * I_h / es_h) / (Tn * (1 - alfa)) - 1     # Acerbi y Székely (2014)

  # --- VaR del día siguiente (n+1)
  s2_sig <- lambda * s2[n] + (1 - lambda) * r[n]^2
  VAR_RM_SIG    <- z * sqrt(s2_sig)
  VAR_GARCH_SIG <- z * sqrt(omega + g_a * r[n]^2 + g_b * g2[n])
  VAR_FHS_SIG   <- sqrt(s2_sig) * qa(e[(n - v + 1):n])

  nombres <- c("VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL", "VAR_RM_SIGUIENTE", "VAR_GARCH_SIGUIENTE",
               "VAR_FHS_SIGUIENTE", "N_DIAS", "RET_ACUM", "BT_N_OBS", "BT_INCUMPL_HIST", "BT_INCUMPL_NORMAL",
               "BT_INCUMPL_RM", "BT_INCUMPL_GARCH", "KUPIEC_LR", "KUPIEC_PVALOR", "CHRIST_LR_IND",
               "CHRIST_PVALOR_IND", "CHRIST_LR_CC", "CHRIST_PVALOR_CC", "KUPIEC_PVALOR_RM", "CHRIST_PVALOR_CC_RM",
               "KUPIEC_PVALOR_GARCH", "CHRIST_PVALOR_CC_GARCH", "BT_N_OBS_FHS", "BT_INCUMPL_FHS",
               "KUPIEC_PVALOR_FHS", "ES_BT_Z2", "RET_ACUM_MERCADO", "BETA_MERCADO", "VAR_HIST_ACTIVO",
               # extras para el memo (no forman parte de las 31 del D4)
               "KUPIEC_PVALOR_NORMAL", "CHRIST_PVALOR_CC_NORMAL", "CHRIST_PVALOR_CC_FHS")
  valores <- unname(c(VAR_HIST, ES_HIST, VAR_NORMAL, ES_NORMAL, VAR_RM_SIG, VAR_GARCH_SIG, VAR_FHS_SIG,
                      n, prod(1 + r) - 1, Tn, sum(I_h), sum(I_n), sum(I_r), sum(I_g),
                      P_h["lr_uc"], P_h["p_uc"], P_h["lr_ind"], P_h["p_ind"], P_h["lr_cc"], P_h["p_cc"],
                      P_r["p_uc"], P_r["p_cc"], P_g["p_uc"], P_g["p_cc"],
                      sum(!is.na(I_f)), sum(I_f, na.rm = TRUE), P_f["p_uc"], ES_BT_Z2,
                      prod(1 + rm_t) - 1, cov(r, rm_t) / var(rm_t), qa(rm_t - r),
                      P_n["p_uc"], P_n["p_cc"], P_f["p_cc"]))
  met <- setNames(valores, nombres)
  backtest <- data.frame(fecha = format(fecha[tt], "%Y-%m-%d"), perdida = Lb, var_hist = var_h, es_hist = es_h,
                         var_normal = var_n, var_rm = var_rm, var_garch = var_g, var_fhs = var_f,
                         incumpl_hist = I_h, incumpl_normal = I_n, incumpl_rm = I_r, incumpl_garch = I_g,
                         incumpl_fhs = I_f)
  msg(sprintf("D4: n = %d (%s a %s) | VaR hist %.4f | ES hist %.4f | incumpl. hist %d de %d | beta %.3f",
              n, format(fecha[1]), format(fecha[n]), VAR_HIST, ES_HIST, sum(I_h), Tn, met[["BETA_MERCADO"]]))
  list(met = met, backtest = backtest, alfa = alfa)
}
