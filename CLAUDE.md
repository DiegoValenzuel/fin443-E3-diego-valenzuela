# CLAUDE.md — Herramienta E3 · Programación en Finanzas (FIN443, UAI 2026)

Instrucciones para la IA que trabaje en este repositorio. Léelas antes de tocar código.

## Contexto
- Examen E3, Parte B: unir en **un solo comando** las piezas del curso — lector de datos crudos (D2/D4), riesgo y
  backtest del VaR (D4), cobertura con opciones y riesgo de tasas (D5), habilidad o suerte con Newey–West y GARCH (D6).
- Estudiante: Diego Valenzuela, RUT 21332577-9. Individual, con IA (declarada en `prompts_E3.md`).
- Lenguaje: **R base, sin paquetes**. El equipo del estudiante usa R 4.2.3 en Windows. En la nube no hay R:
  las cifras se validan con `validacion/referencia_E3.py` y el estudiante corre el `.R` en su computador.

## Contrato (no romper)
- `Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>`; cualquier RUT de `carteras_E3.csv`.
- Escribe `<carpeta_salida>/resultados_E3.csv` (`metrica,valor`), **30 filas en el orden de `metricas_E3.csv`**,
  punto decimal, fracciones (no %), sin notación científica. Tolerancia del profesor: 0,01 % relativo.
- No modifica la carpeta de datos. Sin `setwd()` ni rutas fijas: los módulos se cargan desde la carpeta del script
  (`--file=`), o desde `DIR_CODIGO_E3` si existe (lo usa el verificador). Menos de 30 minutos (tarda ~1 min).
- Parámetros: D4 con `parametros_riesgo.csv`, D5 con `parametros_D5.csv`, D6 con `parametros_D6.csv`
  (cada pieza tiene su propio inicio, nivel, ventana y λ: **no mezclar**).

## Reglas por pieza (detalle en los CLAUDE.md de cada desafío)
1. **Lector (`R/lector.R`)**: U = unión de fechas de ambas bolsas; versión más alta por par fecha–ticker; ticker→id
   por vigencia y bolsa; filas posteriores a `ultimo_dia` fuera y `retorno_final` el primer día de U posterior;
   TC LOCF; r = ((P·k + D)/X)/(P′/X′) − 1; índice = promedio de todos los emisores con retorno ese día.
   Se construye **una vez** y entrega `rt` (total), `rp` (precio, sin dividendo) y `rm` (índice).
2. **D4**: muestra U ≥ `inicio` hasta el final del panel. `quantile(type = 7)`; backtest t = v+1..n con la ventana
   anterior; RM y GARCH arrancan en var(r₁..r_v); FHS desde 2v+1; Kupiec/Christoffersen con 0·ln0 = 0.
3. **D5**: solo días ≤ `fecha_valoracion` (equivale a recortar los precios antes de construir U). σ con `rp`;
   q = ln(1 + Σ dividendos de los últimos 252 días). Curva: versión más alta → solo `ok` → escala (≥ 0,25 = %)
   → plazo (días/365, meses/12) → convención de cada fila (la nota del proveedor miente) → NSS en grilla.
   Bonos: vencimiento > valoración; cupones hacia atrás desde el vencimiento (fin de mes si el día no existe).
4. **D6**: muestra U ≥ `inicio`; DM ≤ `fin_estimacion`. T-bill: fecha fila por fila (mm/dd si ningún primer campo
   > 12), “.” = sin dato, LOCF, rf = DTB3/100/252. NW con L = ⌊4(n/100)^{2/9}⌋, Bartlett, sin corrección g.l.
   GARCH en grilla de enteros/100, empate → el primero. FM: pronóstico de t con datos hasta t−1.

## Validación (obligatoria antes de entregar)
1. `Rscript validacion/verificar_E3.R ../base_E3` → 30/30 métricas iguales a la referencia (tolerancia 1e-7) para
   mi RUT y para los RUT de `../validacion_local/esperado/` si existen.
2. `Rscript probar_mi_E3.R "Rscript herramienta_E3.R" ../base_E3 21332577-9` y con otro RUT.
3. Cifras de referencia (RUT 21332577-9): N_DIAS 2616 · VAR_HIST 0,0179026 · BT_INCUMPL_HIST 68 · BETA 0,936067 ·
   R_T 0,0489561 · BS_PUT 2,109969 · COLLAR 107,3432 · VALOR_BONOS 65,71386 · DURACION 6,186651 ·
   T_NW 1,348430 · ALFA_ANUAL −0,0782017 · T_ALFA_NW −2,610367 · GARCH 0,01/0,91 · MEJOR_MODELO 3.

## Compatibilidad (R 4.2.3 en Windows)
- Nunca `c(fecha, número)` ni `as.Date(número)` sin `origin`. Fechas siempre con formato explícito.
- Caracteres no ASCII en cadenas con `\uXXXX` (BOM, tildes); los módulos se cargan con `encoding = "UTF-8"`.
- `Rscript` puede no estar en el PATH: el verificador corre la herramienta en la misma sesión (`ARGS_E3`).

## Reglas para la IA
- **No inventar datos, cifras ni referencias.** Toda cifra del memo sale de `resultados_E3.csv`, `extras_memo.csv`
  o `validacion/impacto_E3.py`.
- **No subir datos del curso** al repositorio (ni la base del examen ni las de los desafíos) ni cifras de otras
  carteras (integridad: las entregas se comparan).
- No usar pautas comentadas sin declararlo en el LEEME. Código comentado en español. Al terminar, actualizar la bitácora.

## Estructura
```
herramienta_E3.R · R/ (utilidades, lector, riesgo_D4, cobertura_D5, habilidad_D6)
probar_mi_E3.R · LEEME.md · prompts_E3.md · CLAUDE.md · .gitignore
validacion/ (referencia_E3.py, impacto_E3.py, verificar_E3.R, esperado/21332577-9/)
historial/ (programas de los desafíos D2–D6, E1 y actividades de clase de los que sale cada pieza)
```
