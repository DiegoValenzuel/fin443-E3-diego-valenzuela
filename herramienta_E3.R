# =============================================================================
# herramienta_E3.R - Herramienta de riesgo de una cartera (FIN443 - Examen E3, Parte B)
# Autor: Diego Valenzuela (RUT 21332577-9) - Programación en Finanzas, UAI 2026
#
# Uso (un solo comando, desde la carpeta del repositorio):
#   Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
# Ejemplo:
#   Rscript herramienta_E3.R ../base_E3 21332577-9 salida
#
# Recorrido: datos crudos -> retornos (D2/D4) -> riesgo y backtest del VaR (D4)
#            -> cobertura con opciones y riesgo de tasas (D5) -> ¿habilidad o suerte? (D6)
# Escribe <carpeta_salida>/resultados_E3.csv (metrica,valor: las 30 métricas de metricas_E3.csv)
# y, además, las salidas completas de cada pieza y dos figuras. No modifica la carpeta de datos.
# R base, sin paquetes. Funciona con cualquier RUT de carteras_E3.csv.
# =============================================================================
options(stringsAsFactors = FALSE, warn = 1)
T_INICIO <- Sys.time()

# ---- argumentos: <carpeta_datos> <RUT> <carpeta_salida>
args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 3 && exists("ARGS_E3")) args <- get("ARGS_E3")   # lo usa validacion/verificar_E3.R
if (length(args) < 3 && interactive()) {          # para usar con Source en RStudio: edite estas 3 líneas
  args <- c("../base_E3", "21332577-9", "salida")
}
if (length(args) < 3) stop("Uso: Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>")
DIR_DATOS <- args[1]; RUT <- args[2]; DIR_SAL <- args[3]
if (!dir.exists(DIR_DATOS)) stop("No existe la carpeta de datos: ", DIR_DATOS)

# ---- carpeta del código (para cargar R/*.R sin rutas fijas, se ejecute desde donde se ejecute)
dir_codigo <- local({
  a <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (exists("DIR_CODIGO_E3")) get("DIR_CODIGO_E3") else
  if (length(a)) dirname(normalizePath(sub("^--file=", "", a[1]))) else {
    of <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
    if (!is.null(of)) dirname(normalizePath(of)) else getwd()
  }
})
if (!file.exists(file.path(dir_codigo, "R", "lector.R")))
  stop("No encuentro la carpeta R/ junto a herramienta_E3.R (busqué en ", dir_codigo, ")")
for (m in c("utilidades.R", "lector.R", "riesgo_D4.R", "cobertura_D5.R", "habilidad_D6.R"))
  source(file.path(dir_codigo, "R", m), encoding = "UTF-8", local = environment())

dir.create(DIR_SAL, showWarnings = FALSE, recursive = TRUE)
sal <- function(x) file.path(DIR_SAL, x)
msg("herramienta E3 | datos: ", normalizePath(DIR_DATOS), " | RUT: ", RUT, " | salida: ", normalizePath(DIR_SAL))

# ---- 1. datos crudos -> retornos (se construyen UNA vez y alimentan las tres piezas)
cart  <- leer_cartera(file.path(DIR_DATOS, "carteras_E3.csv"), RUT)
msg("cartera del RUT ", RUT, ": ", nrow(cart), " emisores, suma de pesos ", format(sum(cart$peso)))
serie <- construir_retornos(DIR_DATOS, cart)

# ---- 2. riesgo (D4) ; 3. cobertura y tasas (D5) ; 4. habilidad o suerte y volatilidad (D6)
d4 <- riesgo_D4(serie, leer_parametros(file.path(DIR_DATOS, "parametros_riesgo.csv")))
d5 <- cobertura_D5(serie, leer_parametros(file.path(DIR_DATOS, "parametros_D5.csv")), DIR_DATOS)
d6 <- habilidad_D6(serie, leer_parametros(file.path(DIR_DATOS, "parametros_D6.csv")), DIR_DATOS)

# ---- 5. resultados_E3.csv: las 30 métricas en el orden de metricas_E3.csv
METRICAS_E3 <- list(
  D4 = c("N_DIAS", "RET_ACUM", "VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL", "BT_INCUMPL_HIST",
         "KUPIEC_PVALOR", "CHRIST_PVALOR_CC", "BETA_MERCADO"),
  D5 = c("R_T", "Q_DIVIDENDOS", "SIGMA_HIST", "BS_PUT", "PUT_DELTA", "COLLAR_K_CALL", "VALOR_BONOS",
         "DURACION_MOD", "CONVEXIDAD", "CAMBIO_SHOCK_REAL"),
  D6 = c("T_CLASICO", "T_NW", "ALFA_ANUAL", "T_ALFA_NW", "GARCH_ALFA", "GARCH_BETA", "QLIKE_HIST",
         "QLIKE_EWMA", "QLIKE_GARCH", "MEJOR_MODELO"))
orden <- unlist(METRICAS_E3, use.names = FALSE)    # mismo orden que metricas_E3.csv del enunciado
todas <- c(d4$met, d5$met, d6$met)
valores <- todas[orden]
if (length(valores) != 30 || anyNA(valores)) stop("Faltan métricas: ", paste(orden[is.na(valores)], collapse = ", "))
escribir_tabla(orden, valores, sal("resultados_E3.csv"))

# ---- 6. salidas completas de cada pieza (con los nombres de los desafíos)
n31 <- 31
escribir_tabla(names(d4$met)[1:n31], d4$met[1:n31], sal("riesgo_D4.csv"))
write.csv(d4$backtest, sal("backtest_D4.csv"), row.names = FALSE, na = "")
ind_d4 <- c("FILAS_SCL", "FILAS_NYC", "DIAS_FONDO", "PARES_DUPLICADOS", "EMISORES_CON_CAMBIO_TICKER",
            "DIAS_FONDO_SIN_TC", "FILAS_POST_SALIDA", "SPLITS_CARTERA", "DIVIDENDOS_CARTERA")   # orden del D4
escribir_tabla(ind_d4, unlist(serie$calidad[ind_d4]), sal("calidad_datos.csv"), col1 = "indicador")
escribir_tabla(names(d5$met), d5$met, sal("resultados_D5.csv"))
escribir_tabla(names(d5$cal), unlist(d5$cal), sal("calidad_tasas.csv"), col1 = "indicador")
escribir_tabla(names(d6$met)[1:25], d6$met[1:25], sal("resultados_D6.csv"))
escribir_tabla(names(d6$cal), unlist(d6$cal), sal("calidad_D6.csv"), col1 = "indicador")
extras <- c(d4$met[-(1:n31)], d6$met[-(1:25)])
escribir_tabla(names(extras), extras, sal("extras_memo.csv"))
write.csv(data.frame(fecha = format(serie$U, "%Y-%m-%d"), r_cartera = serie$rt, r_precio_cartera = serie$rp,
                     r_mercado = serie$rm), sal("series_cartera.csv"), row.names = FALSE)

# ---- 7. figuras (opcionales: si el equipo no tiene dispositivo gráfico, la herramienta sigue)
tryCatch({
  bt <- d4$backtest
  png(sal("fig_backtest_VaR.png"), width = 1100, height = 550, res = 110)
  plot(as.Date(bt$fecha), bt$perdida, type = "h", col = "grey60", xlab = "", ylab = "Pérdida diaria (fracción)",
       main = sprintf("Backtest del VaR al %.1f %% - cartera %s", 100 * d4$alfa, RUT))
  lines(as.Date(bt$fecha), bt$var_hist, col = "firebrick", lwd = 1.5)
  lines(as.Date(bt$fecha), bt$var_garch, col = "steelblue", lwd = 1.2)
  legend("topleft", c("Pérdida", "VaR histórico", "VaR GARCH (dado)"), col = c("grey60", "firebrick", "steelblue"),
         lwd = c(1, 1.5, 1.2), bty = "n")
  dev.off()
  o <- d6$oos
  png(sal("fig_volatilidad_FM.png"), width = 1100, height = 550, res = 110)
  plot(as.Date(o$fecha), abs(o$r) * sqrt(252), type = "h", col = "grey75", xlab = "",
       ylab = "Volatilidad anualizada", main = "Pronósticos de volatilidad fuera de muestra (D6)")
  lines(as.Date(o$fecha), sqrt(252 * o$h_hist), col = "darkgreen", lwd = 1.5)
  lines(as.Date(o$fecha), sqrt(252 * o$h_ewma), col = "orange", lwd = 1.2)
  lines(as.Date(o$fecha), sqrt(252 * o$h_garch), col = "steelblue", lwd = 1.2)
  legend("topleft", c("|r| anualizado", "Histórica", "RiskMetrics", "GARCH estimado"),
         col = c("grey75", "darkgreen", "orange", "steelblue"), lwd = c(1, 1.5, 1.2, 1.2), bty = "n")
  dev.off()
}, error = function(e) { try(dev.off(), silent = TRUE); warning("No se pudieron dibujar las figuras: ", conditionMessage(e)) })

cat("\n"); print(data.frame(metrica = orden, valor = a_txt(valores)), row.names = FALSE)
msg("listo: ", sal("resultados_E3.csv"))
