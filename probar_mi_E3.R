# FIN443 - E3 Parte B: revise el contrato de su herramienta ANTES de entregar.
# Uso (desde la terminal o con Source en RStudio, editando las 3 líneas de abajo):
#   Rscript probar_mi_E3.R "<comando de su herramienta>" <carpeta_datos> <RUT>
# Ejemplo: Rscript probar_mi_E3.R "Rscript herramienta_E3.R" ../base_E3 21234567-8
# El script ejecuta su herramienta en una carpeta de salida NUEVA, mide el tiempo y revisa el formato y
# algunas propiedades que toda respuesta correcta cumple. Pasar estas pruebas NO garantiza cifras correctas.
a <- commandArgs(TRUE)
if (length(a) < 3) {                         # para usar con Source: edite aquí
  a <- c("Rscript herramienta_E3.R", "../base_E3", "21234567-8")
}
cmd <- a[1]; datos <- a[2]; rut <- a[3]
sal <- file.path(tempdir(), paste0("salida_E3_", format(Sys.time(), "%H%M%S")))
ok <- function(c, m) cat(if (isTRUE(c)) "[OK]   " else "[FALLA]", m, "\n")
t0 <- Sys.time()
st <- system(paste(cmd, shQuote(datos), shQuote(rut), shQuote(sal)))
seg <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
ok(st == 0, sprintf("el comando termina sin error (código %s)", st))
ok(seg < 1800, sprintf("tarda menos de 30 minutos (%.0f s)", seg))
f <- file.path(sal, "resultados_E3.csv")
ok(file.exists(f), "escribe resultados_E3.csv en la carpeta de salida")
if (!file.exists(f)) quit(status = 1)
x <- tryCatch(read.csv(f, stringsAsFactors = FALSE), error = function(e) NULL)
ok(!is.null(x) && identical(names(x), c("metrica", "valor")), "columnas: metrica,valor")
esp <- c("N_DIAS","RET_ACUM","VAR_HIST","ES_HIST","VAR_NORMAL","ES_NORMAL","BT_INCUMPL_HIST","KUPIEC_PVALOR",
  "CHRIST_PVALOR_CC","BETA_MERCADO","R_T","Q_DIVIDENDOS","SIGMA_HIST","BS_PUT","PUT_DELTA","COLLAR_K_CALL",
  "VALOR_BONOS","DURACION_MOD","CONVEXIDAD","CAMBIO_SHOCK_REAL","T_CLASICO","T_NW","ALFA_ANUAL","T_ALFA_NW",
  "GARCH_ALFA","GARCH_BETA","QLIKE_HIST","QLIKE_EWMA","QLIKE_GARCH","MEJOR_MODELO")
ok(identical(x$metrica, esp), "las 30 métricas, con esos nombres y en ese orden")
v <- setNames(suppressWarnings(as.numeric(x$valor)), x$metrica)
ok(all(is.finite(v[esp])), "todos los valores son números (punto decimal, sin %, sin NA)")
p <- function(n) v[[n]]
ok(p("ES_HIST") >= p("VAR_HIST") && p("ES_NORMAL") >= p("VAR_NORMAL"), "ES >= VaR")
ok(p("VAR_HIST") > 0 && p("VAR_HIST") < 0.2, "VAR_HIST positivo y en fracción (no en %)")
ok(all(c(p("KUPIEC_PVALOR"), p("CHRIST_PVALOR_CC")) >= 0 & c(p("KUPIEC_PVALOR"), p("CHRIST_PVALOR_CC")) <= 1), "valores p entre 0 y 1")
ok(p("R_T") > -0.05 && p("R_T") < 0.2, "R_T en fracción")
ok(p("BS_PUT") > 0 && p("PUT_DELTA") < 0 && p("PUT_DELTA") > -1, "put positiva con delta entre -1 y 0")
ok(p("COLLAR_K_CALL") > 100, "strike de la call del collar sobre S0 = 100")
ok(p("DURACION_MOD") > 0 && p("CONVEXIDAD") > 0 && p("CAMBIO_SHOCK_REAL") < 0, "duración y convexidad positivas; un alza de tasas hace perder")
ok(p("GARCH_ALFA") + p("GARCH_BETA") < 1, "GARCH estacionario (alfa + beta < 1)")
q <- c(p("QLIKE_HIST"), p("QLIKE_EWMA"), p("QLIKE_GARCH"))
ok(p("MEJOR_MODELO") == which.min(q), "MEJOR_MODELO = el de menor QLIKE")
cat("\nSalida en:", sal, "\n")
