# Herramienta de riesgo de una cartera — FIN443 Programación en Finanzas (E3, Parte B)

**Autor:** Diego Valenzuela · RUT 21332577-9 · Magíster en Finanzas UAI 2026
**Lenguaje:** R base (sin paquetes) · probado en R 4.2.3 (Windows)

Un solo comando lee los archivos crudos de un mercado (dos bolsas, tipo de cambio, eventos corporativos,
salidas de bolsa, tasas, bonos y T-bill), toma la cartera de un RUT y entrega 30 métricas de riesgo,
cobertura y desempeño. Es la unión de las piezas que construí en los desafíos 2 a 6 del curso.

---

## 1. Qué preguntas responde

| Pieza | Pregunta del comité | Métricas en `resultados_E3.csv` |
|---|---|---|
| Lector (D2, D4) | ¿Cuál es el retorno diario real en USD de la cartera y del mercado, con dividendos, splits, tipo de cambio, filas corregidas, cambios de ticker y salidas de bolsa? | (insumo de todo lo demás) |
| Riesgo (D4) | ¿Cuánto puede perder la cartera en un día y qué modelo de VaR pasa el backtest? | `N_DIAS`, `RET_ACUM`, `VAR_HIST`, `ES_HIST`, `VAR_NORMAL`, `ES_NORMAL`, `BT_INCUMPL_HIST`, `KUPIEC_PVALOR`, `CHRIST_PVALOR_CC`, `BETA_MERCADO` |
| Cobertura y tasas (D5) | ¿Cuánto cuesta proteger la cartera con una put o un collar? ¿Cuánto pierde la cartera de bonos si las tasas suben? | `R_T`, `Q_DIVIDENDOS`, `SIGMA_HIST`, `BS_PUT`, `PUT_DELTA`, `COLLAR_K_CALL`, `VALOR_BONOS`, `DURACION_MOD`, `CONVEXIDAD`, `CAMBIO_SHOCK_REAL` |
| Habilidad o suerte (D6) | ¿El retorno sobre la tasa libre y el alfa contra el mercado son habilidad o suerte? ¿Qué modelo de volatilidad pronostica mejor fuera de muestra? | `T_CLASICO`, `T_NW`, `ALFA_ANUAL`, `T_ALFA_NW`, `GARCH_ALFA`, `GARCH_BETA`, `QLIKE_HIST`, `QLIKE_EWMA`, `QLIKE_GARCH`, `MEJOR_MODELO` |

Todas las cifras van en **fracción** (no en %), con punto decimal, y cada métrica se define igual que en el
enunciado del desafío correspondiente, con los parámetros de `parametros_riesgo.csv`, `parametros_D5.csv` y
`parametros_D6.csv`.

## 2. Cómo instalar lo que necesita

- **R ≥ 4.0** (https://cran.r-project.org). No usa paquetes: no hay nada más que instalar.
- En Windows, si la terminal dice que `Rscript` no se reconoce, use la ruta completa
  (por ejemplo `"C:\Program Files\R\R-4.2.3\bin\Rscript.exe"`) o agregue esa carpeta `bin` al `PATH`.
- Opcional, solo para la validación independiente: Python 3 con `pandas`, `numpy` y `scipy`.

## 3. El comando exacto

Desde la carpeta del repositorio:

```
Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
```

Ejemplo, con la base del examen descomprimida al lado del repositorio:

```
Rscript herramienta_E3.R ../base_E3 21332577-9 salida
```

- Funciona con **cualquier RUT** de `carteras_E3.csv` (acepta `21332577-9` o `21.332.577-9`).
- Se puede ejecutar desde otra carpeta (`Rscript ruta/al/repo/herramienta_E3.R ...`): el programa encuentra
  sus módulos en `R/` por sí solo. No usa `setwd()` ni rutas fijas.
- Tarda alrededor de un minuto (límite del examen: 30 minutos).
- En RStudio: abra `herramienta_E3.R`, edite las tres líneas marcadas al inicio y use *Source*.

## 4. Dónde poner los datos y qué archivos produce

**Datos** (no vienen en el repositorio): descomprima `base_E3.zip` en cualquier carpeta y pásela como
`<carpeta_datos>`. Debe contener, con los nombres y formatos de los desafíos:

```
maestro_emisores.csv  precios_SCL.csv  precios_NYC.csv  tipo_cambio.csv  eventos_corporativos.csv
salidas_de_bolsa.csv  parametros_riesgo.csv  tasas_mercado.csv  bonos_fondo.csv  parametros_D5.csv
tbill_3m.csv  parametros_D6.csv  carteras_E3.csv
```

La herramienta **solo lee** esa carpeta (no escribe nada en ella).

**Salidas** en `<carpeta_salida>` (se crea si no existe):

| Archivo | Contenido |
|---|---|
| `resultados_E3.csv` | **El entregable**: `metrica,valor`, las 30 métricas en el orden de `metricas_E3.csv` |
| `riesgo_D4.csv`, `backtest_D4.csv`, `calidad_datos.csv` | Salidas completas del D4 (31 métricas, backtest diario de 5 modelos, 9 indicadores de calidad) |
| `resultados_D5.csv`, `calidad_tasas.csv` | Salidas completas del D5 (35 métricas, 11 indicadores de la curva y los bonos) |
| `resultados_D6.csv`, `calidad_D6.csv` | Salidas completas del D6 (25 métricas, 4 indicadores del T-bill) |
| `extras_memo.csv` | Pruebas adicionales usadas en el memo (Kupiec del VaR normal, del FHS y de los modelos fuera de muestra) |
| `series_cartera.csv` | Retorno diario total y de precio de la cartera y retorno del índice de mercado |
| `fig_backtest_VaR.png`, `fig_volatilidad_FM.png` | Figuras del backtest y de los pronósticos de volatilidad (si el equipo puede dibujar) |

## 5. Estructura del código

```
herramienta_E3.R        # el comando: argumentos, orden de las piezas y escritura de resultados
R/utilidades.R          # lectura robusta (separador, formato chileno, fechas, comentarios) y pruebas de Kupiec/Christoffersen
R/lector.R              # datos crudos -> retornos diarios en USD de la cartera y del índice (reglas del D4)
R/riesgo_D4.R           # VaR/ES, backtest de 5 modelos, Kupiec, Christoffersen, Z2, beta
R/cobertura_D5.R        # curva NSS, Black-Scholes-Merton, binomial, Monte Carlo, collar, bonos (D, C, DV01, shock)
R/habilidad_D6.R        # T-bill, t clásico y Newey-West, alfa/beta con HAC, GARCH en grilla, QLIKE fuera de muestra
probar_mi_E3.R          # probador del profesor (formato y propiedades)
validacion/             # referencia independiente en Python, cifras esperadas y verificador
historial/              # los programas de los desafíos y actividades del curso de los que sale cada pieza
```

## 6. Cómo la verifiqué

1. **Referencia independiente en Python** (`validacion/referencia_E3.py`): reimplementa desde cero, con
   pandas, las reglas de los enunciados del D4, D5 y D6 (no es una traducción del código R). Sus cifras para mi
   RUT están en `validacion/esperado/21332577-9/`.
   `Rscript validacion/verificar_E3.R ../base_E3` corre la herramienta y compara las 30 métricas y unas 60 cifras
   complementarias con tolerancia relativa 1e-7 (el examen exige 1e-4). Monte Carlo no se compara: R y Python
   generan números aleatorios distintos con la misma semilla.
2. **Probador del curso**: `Rscript probar_mi_E3.R "Rscript herramienta_E3.R" ../base_E3 21332577-9`
   (formato, 30 métricas en orden, ES ≥ VaR, p-valores en [0, 1], put con delta en (−1, 0), GARCH estacionario,
   `MEJOR_MODELO` = menor QLIKE). Lo corrí con mi RUT y con otros dos RUT del archivo.
3. **Controles internos en el código**: límites de la curva NSS (z(0) = β0 + β1, z(∞) = β0); paridad put-call ≈ 0;
   binomial y Monte Carlo cerca de Black-Scholes (aviso si no); Newey-West con el ejemplo de la clase
   (error estándar 0,7817); GARCH con el ejemplo de la clase (1,30 y 1,255); coeficientes iguales a `lm()`.
4. **Continuidad con los desafíos**: cada pieza parte de mi programa del desafío (en `historial/`), que en su
   momento reprodujo la referencia en Python al último dígito con los datos del curso y con mercados
   sintéticos ocultos.
5. **Impacto de las trampas** (`validacion/impacto_E3.py`): mide cuánto cambian las cifras si se ignora cada
   problema de los datos (por ejemplo, quedarse con la primera fila en vez de la versión corregida lleva el
   retorno acumulado de 151 % a 437 %).

## 7. Limitaciones

- **Supuestos de los enunciados**: pesos fijos con rebalanceo diario, índice de mercado equiponderado,
  T-bill como tasa libre, valoración de opciones europeas con volatilidad constante (Black-Scholes-Merton).
- **GARCH en grilla**: α ∈ {0,01..0,30}, β ∈ {0,50..0,98}. Si el óptimo cae en un borde (con mi cartera, α = 0,01),
  el verdadero máximo puede estar fuera de la grilla. El GARCH del D4 y el del D5 usan parámetros dados, no estimados.
- **VaR**: un solo horizonte (1 día) y un nivel por archivo de parámetros; el VaR normal ignora colas pesadas
  (el Z2 del ES histórico es positivo con mi cartera: el ES subestima el riesgo).
- **Datos**: la herramienta corrige las trampas conocidas del curso (versiones, cambios de ticker, salidas, formatos,
  convenciones de tasas, “.” en el T-bill), pero no adivina splits que no estén en `eventos_corporativos.csv`.
- **Monte Carlo**: el precio depende del generador de números aleatorios del lenguaje (no forma parte de las 30 métricas).

## 8. Qué partes hice con IA

Usé Claude (Anthropic) como coequipero durante todo el semestre; los prompts principales y lo que verifiqué de cada
respuesta están en `prompts_E3.md`. En resumen:

- **Con IA**: el armado modular de la herramienta a partir de mis programas del D4, D5 y D6; la referencia en Python;
  el verificador; los textos de este LEEME y del memo.
- **Verificado por mí**: corrí la herramienta y el verificador en mi computador (R 4.2.3), comparé con la referencia,
  revisé las reglas de los datos con ejemplos de mi cartera y corregí lo que la IA propuso mal (ver `prompts_E3.md`).
- No partí de ninguna pauta comentada: las tres piezas vienen de mis propias entregas del D4, D5 y D6.
- No se suben datos del curso (ni la base del examen ni las de los desafíos): ver `.gitignore`.
