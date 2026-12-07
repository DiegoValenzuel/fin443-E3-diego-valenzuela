# Historial del curso: de dónde sale cada pieza de la herramienta

Programas que entregué durante el semestre (FIN443, UAI 2026). No se ejecutan desde la herramienta: quedan como
registro de cómo se construyó cada pieza. Los datos de cada desafío no se suben al repositorio.

| Archivo | Entrega | Qué aporta a la herramienta E3 |
|---|---|---|
| `D2_desafio2.R` | Desafío 2 | Primer lector robusto: separador y formato chileno detectados; CAGR, volatilidad y Sharpe |
| `D3_desafio3.R` | Desafío 3 | Carteras y backtest sin *look-ahead* (la regla que se repite en el backtest del VaR y en la validación fuera de muestra) |
| `E1_analisis_cartera.R` | Evaluación 1 | Auditoría de código hecho con IA: supervivencia, salidas de bolsa, heurística de splits |
| `D4_desafio4.R` | Desafío 4 | Lector de 7 bases crudas (→ `R/lector.R`) y riesgo/backtest del VaR (→ `R/riesgo_D4.R`) |
| `Clase5_curva_svensson.R` | Ejercicio Clase 5 | Evaluación y límites de la curva Nelson–Siegel–Svensson |
| `Clase5_bloque2.R` | Actividad Clase 5 | Insumos de la put sobre mi cartera: cuota sin dividendos vs. con dividendos (origen de `rp` y de q) |
| `D5_desafio5.R` | Desafío 5 | Curva NSS, opciones (BS, binomial, Monte Carlo), collar y bonos (→ `R/cobertura_D5.R`) |
| `Clase6_bloque1.R`, `Clase6_bloque2.R` | Actividades Clase 6 | Predecir sin hacerse trampa (R² fuera de muestra) y ficha de riesgo de modelo |
| `D6_desafio6.R` | Desafío 6 | T-bill, Newey–West, GARCH en grilla y QLIKE (→ `R/habilidad_D6.R`) |

La E2 fue grupal (repositorio del grupo); no se incluye aquí porque su código no es solo mío.
