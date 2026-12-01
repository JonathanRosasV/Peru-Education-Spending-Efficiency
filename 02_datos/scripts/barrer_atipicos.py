"""Barrido de valores atipicos en el panel (PENDIENTES_DATOS 4.3).

Marca un dato como sospechoso cuando forma un pico o un valle aislado:
se aparta mucho de sus DOS vecinos (anio previo y siguiente) en la misma
direccion, mientras los vecinos son parecidos entre si. Ese patron (caida y
rebote, como Tumbes 2002) es tipico de un error de digitacion en la fuente,
no de un cambio real. No modifica nada: solo reporta.

Uso: python barrer_atipicos.py  (desde 02_datos/scripts)
Salida: 03_analisis/tablas/tabla00_atipicos.csv
"""
import numpy as np
import pandas as pd
from pathlib import Path

RAIZ = Path(__file__).resolve().parents[2]
ENTRADA = RAIZ / "02_datos/procesados/panel_dea.csv"
SALIDA = RAIZ / "03_analisis/tablas/tabla00_atipicos.csv"

# Variables a revisar (se excluyen llaves, dummies y derivadas)
VARS = ["alum_docente", "alum_pc", "analfabetismo", "doc_titulados",
        "gasto_alumno_escale", "gasto_devengado", "gasto_infra", "gasto_pim",
        "internet", "locales_buen_estado", "locales_servicios", "tco", "tna",
        "locales_carpetas", "locales_pizarras", "apre", "desnutricion", "tnm"]
UMBRAL = 0.40   # pico: |log(x_t / vecino)| > 0.40 (~ +49% / -33%) contra ambos vecinos
TOL_VEC = 0.25  # y los vecinos difieren entre si menos que esto en log


def main():
    d = pd.read_csv(ENTRADA, dtype={"cod_dep": str})
    filas = []
    for (dep, niv), g in d.sort_values("anio").groupby(["departamento", "nivel"]):
        g = g.set_index("anio")
        for v in VARS:
            s = g[v].astype(float)
            s = s[s > 0]
            if len(s) < 3:
                continue
            anios = s.index.to_list()
            for i in range(1, len(anios) - 1):
                a0, a, a1 = anios[i - 1], anios[i], anios[i + 1]
                if a - a0 != 1 or a1 - a != 1:
                    continue
                x0, x, x1 = s[a0], s[a], s[a1]
                l0, l1 = np.log(x / x0), np.log(x / x1)
                vec = abs(np.log(x1 / x0))
                if np.sign(l0) == np.sign(l1) and min(abs(l0), abs(l1)) > UMBRAL and vec < TOL_VEC + min(abs(l0), abs(l1)) * 0.5:
                    filas.append(dict(departamento=dep, nivel=niv, variable=v, anio=a,
                                      previo=x0, valor=x, siguiente=x1,
                                      razon_vs_previo=round(x / x0, 2),
                                      razon_vs_siguiente=round(x / x1, 2),
                                      tipo="pico" if l0 > 0 else "valle"))
    out = pd.DataFrame(filas).sort_values(["variable", "departamento", "nivel", "anio"]) if filas else pd.DataFrame()
    out.to_csv(SALIDA, index=False)
    print(f"{len(out)} datos sospechosos -> {SALIDA}")
    if len(out):
        print(out.groupby("variable").size().to_string())


if __name__ == "__main__":
    main()
