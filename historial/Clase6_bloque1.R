# =============================================================================
# Clase 6 - Entrega en sala, Bloque 1: predecir sin hacerse trampa
# Nombre: Diego Valenzuela   RUT: 21332577-9
# Uso: Rscript clase6_bloque1.R  (en la carpeta "Desafio 6", junto a fondo_clase6.csv)
# Pide (lámina 17):
#   1. R2 dentro de muestra de MCO y R2 fuera de muestra de MCO (vs promedio días 1-1000)
#   2. R2 fuera de muestra de ridge con lambda = 3000 (estandarizando con días 1-1000)
#   3. R2 fuera de muestra de MCO agregando senal_revisada
# R base, sin paquetes.
# =============================================================================
options(stringsAsFactors = FALSE)

# -----------------------------------------------------------------------------
# 1. Datos y muestras (siempre en orden de fecha, nunca al azar)
# -----------------------------------------------------------------------------
d <- read.csv("fondo_clase6.csv")
d$fecha <- as.Date(d$fecha)
d <- d[order(d$fecha), ]                         # por si viniera desordenado
stopifnot(nrow(d) >= 1500, !anyNA(d[, -1]))

senales <- sprintf("x%02d", 1:10)                # x01 ... x10
ent  <- 1:1000                                   # estimación (entrenamiento)
prb  <- 1001:1500                                # prueba: se mira una sola vez
r    <- d$retorno
rbar <- mean(r[ent])                             # predicción "ingenua": promedio histórico de días 1-1000

cat(sprintf("Estimación: %s a %s | Prueba: %s a %s\n",
            d$fecha[1], d$fecha[1000], d$fecha[1001], d$fecha[1500]))

# R2 fuera de muestra (Campbell y Thompson, 2008): 1 - SCE(modelo) / SCE(promedio histórico)
r2_fm <- function(real, pred, bench) 1 - sum((real - pred)^2) / sum((real - bench)^2)

# -----------------------------------------------------------------------------
# 2. MCO con las 10 señales: estimado SOLO con días 1-1000, coeficientes fijos para la prueba
# -----------------------------------------------------------------------------
mco_r2 <- function(cols) {
  X   <- cbind(1, as.matrix(d[, cols]))
  b   <- solve(crossprod(X[ent, ]), crossprod(X[ent, ], r[ent]))   # (X'X)^-1 X'r
  hat <- as.vector(X %*% b)
  c(dentro = 1 - sum((r[ent] - hat[ent])^2) / sum((r[ent] - rbar)^2),
    fuera  = r2_fm(r[prb], hat[prb], rbar))
}
mco <- mco_r2(senales)

# Control cruzado con lm() (mismo resultado que el álgebra matricial)
fit_lm <- lm(retorno ~ ., data = d[ent, c("retorno", senales)])
stopifnot(abs(summary(fit_lm)$r.squared - mco["dentro"]) < 1e-10)

# -----------------------------------------------------------------------------
# 3. Ridge con lambda = 3000
#    z = (x - media_ent) / sd_ent  -> media y sd SOLO de días 1-1000 (si no, se mira el futuro)
#    b = (Z'Z + lambda I)^-1 Z'(r - rbar); el intercepto (rbar) no se castiga
# -----------------------------------------------------------------------------
lambda <- 3000
Xs  <- as.matrix(d[, senales])
mu  <- colMeans(Xs[ent, ])
de  <- apply(Xs[ent, ], 2, sd)
Z   <- sweep(sweep(Xs, 2, mu, "-"), 2, de, "/")
b_r <- solve(crossprod(Z[ent, ]) + lambda * diag(ncol(Z)), crossprod(Z[ent, ], r[ent] - rbar))
hat_r    <- rbar + as.vector(Z %*% b_r)
r2_ridge <- r2_fm(r[prb], hat_r[prb], rbar)

# Chequeo: con lambda = 0 ridge debe reproducir MCO
b0 <- solve(crossprod(Z[ent, ]), crossprod(Z[ent, ], r[ent] - rbar))
stopifnot(abs(r2_fm(r[prb], rbar + as.vector(Z[prb, ] %*% b0), rbar) - mco["fuera"]) < 1e-10)

# -----------------------------------------------------------------------------
# 4. MCO agregando senal_revisada (dato revisado después de conocer el retorno: no point-in-time)
# -----------------------------------------------------------------------------
mco_rev <- mco_r2(c(senales, "senal_revisada"))
cat(sprintf("Correlación contemporánea senal_revisada vs retorno (días 1-1000): %.3f\n",
            cor(d$senal_revisada[ent], r[ent])))

# -----------------------------------------------------------------------------
# 5. Resultados (en %, tres decimales)
# -----------------------------------------------------------------------------
cat("\n===== Clase 6 - Bloque 1 (en %) =====\n")
cat(sprintf("1. R2 dentro de muestra MCO            = %7.3f %%\n", 100 * mco["dentro"]))
cat(sprintf("   R2 fuera de muestra MCO             = %7.3f %%\n", 100 * mco["fuera"]))
cat(sprintf("2. R2 fuera de muestra ridge (l=3000)  = %7.3f %%\n", 100 * r2_ridge))
cat(sprintf("3. R2 fuera de muestra MCO + revisada  = %7.3f %%\n", 100 * mco_rev["fuera"]))
cat(sprintf("   (R2 dentro de muestra MCO + revisada = %7.3f %%)\n", 100 * mco_rev["dentro"]))
