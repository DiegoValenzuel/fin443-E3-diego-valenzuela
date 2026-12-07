# =============================================================================
# Clase 6 - Entrega en sala, Bloque 2: cifras de respaldo para la ficha de riesgo
# Nombre: Diego Valenzuela   RUT: 21332577-9
# Uso: Rscript clase6_bloque2.R  (en la carpeta "Desafio 6", junto a fondo_clase6.csv)
# Modelo evaluado: ridge (lambda = 3000) con x01-x10 del Bloque 1.
# Agrega la VALIDACIÓN que la ficha exige (lámina 22, punto 4):
#   a) estabilidad del R2 fuera de muestra por trimestre (~63 días) -> alarma
#   b) elegir lambda con validación (1-750 estimar, 751-1000 validar) SIN mirar la prueba
#   c) estrategia simple (invertido si r_hat > promedio, si no en caja) vs comprar y mantener
# R base, sin paquetes.
# =============================================================================
options(stringsAsFactors = FALSE)

d <- read.csv("fondo_clase6.csv")
d$fecha <- as.Date(d$fecha)
d <- d[order(d$fecha), ]
senales <- sprintf("x%02d", 1:10)
r  <- d$retorno
X  <- as.matrix(d[, senales])
ent <- 1:1000; prb <- 1001:1500

r2_fm <- function(real, pred, bench) 1 - sum((real - pred)^2) / sum((real - bench)^2)

# Ridge estimado con las filas 'idx': estandariza y centra SOLO con esas filas.
# Devuelve predicciones para todos los días, el promedio histórico y los coeficientes.
ridge <- function(idx, lambda) {
  rb <- mean(r[idx])
  mu <- colMeans(X[idx, ]); de <- apply(X[idx, ], 2, sd)
  Z  <- sweep(sweep(X, 2, mu, "-"), 2, de, "/")
  b  <- solve(crossprod(Z[idx, ]) + lambda * diag(ncol(Z)), crossprod(Z[idx, ], r[idx] - rb))
  list(pred = rb + as.vector(Z %*% b), rbar = rb, b = as.vector(b))
}

# -----------------------------------------------------------------------------
# 0. Cifras del Bloque 1 (deben coincidir con el correo anterior)
# -----------------------------------------------------------------------------
m  <- ridge(ent, 3000); m0 <- ridge(ent, 0)
cat(sprintf("R2 FM ridge l=3000 = %.3f %% | MCO (l=0) = %.3f %%\n",
            100 * r2_fm(r[prb], m$pred[prb], m$rbar), 100 * r2_fm(r[prb], m0$pred[prb], m0$rbar)))
cat("Coeficientes ridge (pb por 1 desv.):", round(1e4 * m$b, 2), "\n")
cat("Coeficientes MCO   (pb por 1 desv.):", round(1e4 * m0$b, 2), "\n")

# -----------------------------------------------------------------------------
# a) Estabilidad: R2 fuera de muestra por trimestre (bloques de 63 días de la prueba)
# -----------------------------------------------------------------------------
bloques <- split(prb, ceiling(seq_along(prb) / 63))
r2_trim <- sapply(bloques, function(i) 100 * r2_fm(r[i], m$pred[i], m$rbar))
neg     <- r2_trim < 0
racha   <- max(rle(neg)$lengths[rle(neg)$values], 0)
cat("\nR2 FM por trimestre (%):", round(r2_trim, 3), "\n")
cat(sprintf("Trimestres negativos: %d de %d | racha máxima negativa: %d\n",
            sum(neg), length(neg), racha))
cat(sprintf("R2 FM 1ª mitad prueba = %.3f %% | 2ª mitad = %.3f %%\n",
            100 * r2_fm(r[prb[1:250]], m$pred[prb[1:250]], m$rbar),
            100 * r2_fm(r[prb[251:500]], m$pred[prb[251:500]], m$rbar)))

# -----------------------------------------------------------------------------
# b) Lambda elegido con validación (como exige la lámina 11), no con la prueba
# -----------------------------------------------------------------------------
est <- 1:750; val <- 751:1000
lams <- c(0, 1, 3, 10, 30, 100, 300, 1000, 3000, 10000, 30000, 1e5)
tab <- t(sapply(lams, function(l) {
  mv <- ridge(est, l); mt <- ridge(ent, l)       # para la prueba se reestima con 1-1000
  c(lambda = l,
    R2_valid = 100 * r2_fm(r[val], mv$pred[val], mv$rbar),
    R2_prueba = 100 * r2_fm(r[prb], mt$pred[prb], mt$rbar))
}))
print(round(tab, 3))
l_val <- tab[which.max(tab[, "R2_valid"]), "lambda"]
cat(sprintf("Lambda elegido por validación = %g -> R2 FM prueba = %.3f %%\n",
            l_val, tab[tab[, "lambda"] == l_val, "R2_prueba"]))

# -----------------------------------------------------------------------------
# c) ¿Gana plata? Invertido (1) si r_hat > promedio histórico, en caja (0) si no
# -----------------------------------------------------------------------------
pos  <- as.numeric(m$pred[prb] > m$rbar)
estr <- pos * r[prb]
acierto <- mean(sign(m$pred[prb] - m$rbar) == sign(r[prb] - m$rbar))
cat(sprintf("\nAcierto de dirección = %.1f %%\n", 100 * acierto))
cat(sprintf("Estrategia: retorno anual = %.2f %%, vol = %.2f %% | Comprar y mantener: %.2f %%, vol = %.2f %%\n",
            100 * 252 * mean(estr), 100 * sqrt(252) * sd(estr),
            100 * 252 * mean(r[prb]), 100 * sqrt(252) * sd(r[prb])))
cat(sprintf("Cambios de posición en 500 días = %d (sin costos de transacción)\n", sum(abs(diff(pos)))))
cat(sprintf("Desv. de la predicción = %.2f pb vs desv. del retorno = %.2f pb\n",
            1e4 * sd(m$pred[prb]), 1e4 * sd(r[prb])))
