# =============================================================================
# verificar_E3.R - Corre la herramienta y compara sus cifras con la referencia independiente en Python
# (validacion/referencia_E3.py). Tolerancia relativa 1e-7 (el profesor usa 0,01 % = 1e-4).
# Uso (desde la carpeta del repositorio):
#   Rscript validacion/verificar_E3.R <carpeta_datos> [carpeta_esperados_extra]
# o con Source en RStudio, editando DATOS abajo. Corre la herramienta EN ESTA MISMA SESIÓN de R
# (no depende de que 'Rscript' esté en el PATH de Windows).
# =============================================================================
a <- commandArgs(TRUE)
DATOS  <- if (length(a) >= 1) a[1] else "../base_E3"
EXTRAS <- if (length(a) >= 2) a[2] else "../validacion_local/esperado"   # esperados de otros RUT (fuera del repo)
REPO <- local({
  f <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(f)) dirname(dirname(normalizePath(sub("^--file=", "", f[1])))) else getwd()
})
carpetas <- c(list.dirs(file.path(REPO, "validacion", "esperado"), recursive = FALSE),
              if (dir.exists(EXTRAS)) list.dirs(EXTRAS, recursive = FALSE))
if (!length(carpetas)) stop("No encuentro carpetas de esperados")
tol <- 1e-7; total_ok <- TRUE

for (ce in carpetas) {
  rut <- basename(ce)
  sal <- file.path(tempdir(), paste0("verif_", gsub("[^0-9kK]", "", rut)))
  unlink(sal, recursive = TRUE)
  cat("\n================ RUT", rut, "================\n")
  ARGS_E3 <- c(DATOS, rut, sal); DIR_CODIGO_E3 <- REPO
  t0 <- Sys.time()
  ok_run <- tryCatch({ source(file.path(REPO, "herramienta_E3.R"), local = new.env(), encoding = "UTF-8"); TRUE },
                     error = function(e) { cat("ERROR al correr la herramienta:", conditionMessage(e), "\n"); FALSE })
  rm(ARGS_E3, DIR_CODIGO_E3)
  if (!ok_run) { total_ok <- FALSE; next }
  cat(sprintf("tiempo: %.0f s\n", as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  # 1) las 30 métricas del contrato
  mi  <- read.csv(file.path(sal, "resultados_E3.csv"), stringsAsFactors = FALSE)
  ref <- read.csv(file.path(ce, "resultados_E3.csv"), stringsAsFactors = FALSE)
  stopifnot(identical(mi$metrica, ref$metrica))
  dif <- abs(mi$valor / ref$valor - 1); dif[ref$valor == 0] <- abs(mi$valor[ref$valor == 0])
  for (i in seq_len(nrow(mi)))
    cat(sprintf("%-8s %-18s R = %-22.15g ref = %-22.15g\n", if (dif[i] < tol) "[OK]" else "[DIFIERE]",
                mi$metrica[i], mi$valor[i], ref$valor[i]))
  cat(sprintf("Métricas iguales: %d de 30\n", sum(dif < tol)))
  total_ok <- total_ok && all(dif < tol)
  # 2) cifras complementarias (las del memo), si están en ambas salidas
  ex <- read.csv(file.path(ce, "extras_E3.csv"), stringsAsFactors = FALSE)
  ex$valor <- suppressWarnings(as.numeric(ex$valor)); ex <- ex[!is.na(ex$valor), ]
  otras <- do.call(rbind, lapply(c("riesgo_D4.csv", "resultados_D5.csv", "resultados_D6.csv", "extras_memo.csv",
                                   "calidad_tasas.csv", "calidad_D6.csv"), function(f) {
    d <- read.csv(file.path(sal, f), stringsAsFactors = FALSE); names(d) <- c("metrica", "valor"); d }))
  cmp <- merge(ex, otras, by = "metrica", suffixes = c("_ref", "_R"))
  cmp <- cmp[!duplicated(cmp$metrica), ]
  d2 <- abs(cmp$valor_R - cmp$valor_ref) / pmax(abs(cmp$valor_ref), 1e-12)
  malos <- cmp$metrica[d2 >= tol & !(cmp$metrica %in% c("MC_PUT", "MC_SE", "PARIDAD"))]   # MC: R y Python usan otros números
  cat(sprintf("Cifras complementarias iguales: %d de %d%s\n", sum(d2 < tol), nrow(cmp),
              if (length(malos)) paste0(" | difieren: ", paste(malos, collapse = ", ")) else ""))
  total_ok <- total_ok && !length(malos)
}
cat(if (total_ok) "\nTODO OK: la herramienta reproduce la referencia independiente.\n" else
      "\nHAY DIFERENCIAS: revise las líneas [DIFIERE].\n")
