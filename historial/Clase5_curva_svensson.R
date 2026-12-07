# =============================================================================
# Programación en Finanzas — Ejercicio: evalúe y valide la curva (slide 10/35)
# Modelo Nelson-Siegel (1987) / Svensson (1994)
# =============================================================================

# --- Parámetros del enunciado ------------------------------------------------
par_nss <- c(b0 = 0.055, b1 = -0.010, b2 = 0.020, b3 = -0.015,
             tau1 = 1.5, tau2 = 8)

# --- 1) Programar z(m) ----------------------------------------------------------
# Carga de pendiente: (1 - e^{-x}) / x.  En x = 0 es 0/0, pero su límite es 1.
# Se reemplaza explícitamente para evitar el NaN (la "trampa" del enunciado).
carga_pend <- function(x) {
  ifelse(x == 0, 1, (1 - exp(-x)) / x)
}

# Carga de joroba: (1 - e^{-x}) / x - e^{-x}.  Límite en x = 0: 1 - 1 = 0.
carga_joroba <- function(x) {
  carga_pend(x) - exp(-x)
}

# Tasa cero de Svensson para un vector de plazos m (en años)
z_nss <- function(m, p = par_nss) {
  stopifnot(all(m >= 0))
  x1 <- m / p["tau1"]
  x2 <- m / p["tau2"]
  unname(p["b0"] +
         p["b1"] * carga_pend(x1) +
         p["b2"] * carga_joroba(x1) +
         p["b3"] * carga_joroba(x2))
}

# --- 2) Calcular z(1), z(5), z(10) ---------------------------------------------
plazos <- c(1, 5, 10)
tasas  <- z_nss(plazos)
print(data.frame(plazo = plazos,
                 z = round(tasas, 6),
                 z_pct = sprintf("%.4f%%", 100 * tasas)))
# Esperado: z(1) ≈ 5.1167%, z(5) ≈ 5.4055%, z(10) ≈ 5.2208%

# --- 3) Validar límites ---------------------------------------------------------
# Teoría:
#   m -> 0   : ambas cargas de joroba -> 0, carga de pendiente -> 1
#              => z(0) = b0 + b1  (tasa de corto plazo)
#   m -> Inf : todas las cargas -> 0
#              => z(Inf) = b0     (nivel de largo plazo)
lim_0   <- unname(par_nss["b0"] + par_nss["b1"])
lim_inf <- unname(par_nss["b0"])

chequeo <- data.frame(
  caso    = c("m = 0 exacto", "m = 1e-8", "m = Inf", "m = 1000"),
  z       = z_nss(c(0, 1e-8, Inf, 1000)),
  teorico = c(lim_0, lim_0, lim_inf, lim_inf)
)
chequeo$dif <- chequeo$z - chequeo$teorico
print(chequeo)

stopifnot(isTRUE(all.equal(z_nss(0),   lim_0)),
          isTRUE(all.equal(z_nss(Inf), lim_inf)),
          abs(z_nss(1e-8) - lim_0) < 1e-8)
cat("Validación OK: z(0) =", lim_0, "| z(Inf) =", lim_inf, "\n")

# Demostración del problema sin la corrección: la fórmula "cruda" da NaN en m = 0
z_cruda <- function(m, p = par_nss) {
  x1 <- m / p["tau1"]; x2 <- m / p["tau2"]
  unname(p["b0"] + p["b1"] * (1 - exp(-x1)) / x1 +
         p["b2"] * ((1 - exp(-x1)) / x1 - exp(-x1)) +
         p["b3"] * ((1 - exp(-x2)) / x2 - exp(-x2)))
}
cat("Fórmula cruda en m = 0:", z_cruda(0), "(NaN: divide por cero)\n")

# Nota: la convergencia a b0 es lenta (orden 1/m) porque el término b3 con
# tau2 = 8 decae como b3 * tau2 / m. A 30 años z sigue ~0.3 pp bajo b0.

# --- Gráfico (replica la figura de la slide) -----------------------------------
m_graf <- seq(0, 30, by = 0.05)
plot(m_graf, 100 * z_nss(m_graf), type = "l", lwd = 2, col = "steelblue",
     ylim = c(4, 6.5), xlab = "Plazo (años)", ylab = "Tasa (%)",
     main = "Curva Svensson")
abline(h = 100 * lim_inf, lty = 2, col = "grey40")
abline(h = 100 * lim_0,   lty = 2, col = "grey40")
text(25, 100 * lim_inf + 0.08, expression(beta[0] ~ "(largo plazo)"), cex = 0.8)
text(4,  100 * lim_0   - 0.08, expression(beta[0] + beta[1] ~ "(corto plazo)"), cex = 0.8)
points(plazos, 100 * tasas, pch = 19, col = "firebrick")
