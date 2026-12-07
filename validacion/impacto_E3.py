# Cuantifica qué pasa con las cifras si se cae en cada trampa de los datos (para el memo y el informe).
# Uso: python impacto_E3.py <carpeta_datos> <RUT> <carpeta_salida>
import subprocess, sys, os, pandas as pd
D, RUT, OUT = sys.argv[1:4]; aqui = os.path.dirname(os.path.abspath(__file__))
modos = ["correcto", "version_primera", "sin_salidas", "nota_continua", "tbill_sin_div100", "lookahead"]
tab = {}
for m in modos:
    o = os.path.join(OUT, m); subprocess.run([sys.executable, "-I", os.path.join(aqui, "referencia_E3.py"), D, RUT, o, m], check=True, capture_output=True)
    tab[m] = pd.read_csv(os.path.join(o, "resultados_E3.csv")).set_index("metrica").valor
t = pd.DataFrame(tab); t.to_csv(os.path.join(OUT, "impacto_errores_E3.csv"), float_format="%.10g")
print(t.to_string())
