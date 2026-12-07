# prompts_E3.md — Uso de IA en la E3 (Parte B)

**Estudiante:** Diego Valenzuela · RUT 21332577-9
**Herramienta de IA:** Claude (Anthropic), en un proyecto que acompañó todo el curso (desafíos 2 a 6, E1, E2 y E3).
**Regla que seguí:** la IA no ve mis datos ni corre R en su entorno; cada cifra se valida en mi computador
(R 4.2.3) contra una referencia independiente y con ejemplos concretos de mi cartera.

---

## Prompt 1 — Visión general y plan

> «Necesito realizar la E3 (toda la información está en la carpeta E3). Analiza los distintos archivos para obtener
> una visión general del trabajo. Entrégame el resultado (en R) listo para la entrega. Ten ojo con los distintos
> tipos de errores implantados que normalmente nos encontramos. […] Para esta entrega hay que hacer un repositorio
> que cubra todo lo que hemos visto en el curso.»

**Qué hizo la IA:** leyó el enunciado de la Parte B, `metricas_E3.csv`, `probar_mi_E3.R.txt`, la base y mis entregas
del D4, D5 y D6; propuso unir mis tres programas en una herramienta modular (`R/lector.R`, `R/riesgo_D4.R`,
`R/cobertura_D5.R`, `R/habilidad_D6.R`) con un solo comando.

**Qué verifiqué:**
- Que las 30 métricas y su orden coinciden con `metricas_E3.csv` (el probador lo revisa).
- Que cada métrica usa los parámetros de su archivo (p. ej., el D4 usa α = 0,975 y ventana 300 de
  `parametros_riesgo.csv`; el D6 usa α = 0,95 y λ = 0,90 de `parametros_D6.csv`, no los del D4).
- Que mi RUT está en `carteras_E3.csv` (20 emisores, pesos que suman 1).

## Prompt 2 — Revisión de trampas en la base nueva

> «Revisa la base del examen como texto antes de programar: formatos, filas repetidas, cambios de ticker, salidas
> de bolsa, la nota del proveedor de tasas y el T-bill.»

**Qué encontró la IA (y comprobé abriendo los archivos):**
| Trampa | Cómo la vi | Qué pasa si se ignora (mi cartera) |
|---|---|---|
| Filas corregidas (versión 2) | 12.368 pares repetidos en SCL y 7.930 en NYC | Con la primera fila del archivo el retorno acumulado sube de 151 % a 437 % y la σ histórica de 14,3 % a 17,3 % |
| Cambios de ticker | 24 emisores con dos tickers (uno de mi cartera, EMI0740: ERAS → DBAW en 2019) | Se cortan sus retornos |
| Salidas de bolsa | 39 salidas; EMI2490 de mi cartera quiebra el 30-07-2018 (−74 %) | El retorno acumulado sube a 160 % y el α queda en −8,05 % |
| Nota del proveedor “todas continuas” | 8 efectivas, 2 nominales semestrales, 5 continuas; 9 tasas en %; 3 versiones antiguas y 3 *stale* | Valor de los bonos 65,43 en vez de 65,71 MM |
| T-bill | fechas mm/dd/aaaa, 148 filas con “.”, tasa en % anual, 177 días del fondo sin dato ese día | Sin /100 el α pasa de −7,8 % a −14,1 % y el t de la media a −15,6 |
| Look-ahead fuera de muestra | pronóstico del día t con r_t | Gana RiskMetrics en vez del GARCH |

## Prompt 3 — Referencia independiente

> «Escribe una referencia en Python que no traduzca el R, sino que aplique las reglas de los enunciados, y un
> verificador en R que compare las dos.»

**Qué verifiqué:** que la referencia reproduce las cifras de mis desafíos con los datos del curso (mismo método
usado en el D4, D5 y D6) y que `validacion/verificar_E3.R` da **30 de 30** métricas iguales con mi RUT y con otros
RUT. La comparación usa tolerancia 1e-7.

## Prompt 4 — Memo para el comité

> «Con las cifras de mi cartera, redacta un memo de una página: VaR y modelo recomendado, put/collar/no cubrir y
> shock de +100 pb a los bonos, habilidad o suerte y mejor modelo de volatilidad, y una limitación.»

**Qué verifiqué:** cada cifra del memo contra `resultados_E3.csv` y `extras_memo.csv`; la recomendación de VaR con
los incumplimientos esperados (2.316 × 2,5 % = 57,9); que el t de Newey-West de la media (1,35) no alcanza 1,96.

---

## Errores de la IA que detecté y corregí

1. **El orden de las métricas se iba a leer desde `metricas_E3.csv` dentro de la carpeta de datos.** Ese archivo
   no viene en `base_E3.zip` (está aparte en Webcursos). Se dejó el orden fijo en el código, igual al del enunciado.
2. **Cifras esperadas de otros RUT dentro del repositorio.** La IA guardó las cifras de referencia de otras dos
   carteras del archivo para probar “con otro RUT”. Eso podía confundirse con entregar cifras de otra cartera, así
   que quedaron fuera del repositorio (solo en mi carpeta local).
3. **`Rscript` en Windows.** La IA asumía `Rscript` en el PATH; en mi computador no está. El verificador corre la
   herramienta en la misma sesión de R, y el LEEME explica cómo usar la ruta completa.

## Partes hechas con IA y partes propias

- **Con IA:** estructura modular, referencia en Python, verificador, borradores del LEEME, del memo y del guion.
- **Propias:** las decisiones del memo, la revisión de cada regla con ejemplos de mi cartera, la corrida en mi
  computador y el video.
