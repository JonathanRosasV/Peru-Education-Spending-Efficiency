"""Incidencia de pobreza monetaria por departamento, 2004-2025, desde la ENAHO (sumaria).

Pobreza = % de personas en hogares con pobreza 1 (extrema) o 2 (no extrema).
Peso = factor07 x mieperho (personas), como en el Informe Tecnico del INEI.
Departamento = dos primeros digitos de ubigeo; Lima va entera (15) y Callao aparte (07),
igual que el resto del panel.

Lectura: pandas.read_stata con convert_categoricals=False y todo a float, para evitar
el problema de tipos int8 de las lecciones previas.

Entrada : D:\\Datos_PE\\01_bases_originales\\enaho\\AAAA\\...\\sumaria-AAAA.dta
Salida  : 02_datos/crudos/enaho_pobreza_departamental.csv  (calculo propio, no oficial)
Uso     : python calcular_pobreza_enaho.py <carpeta_enaho>
"""
import sys
from pathlib import Path
import numpy as np
import pandas as pd

RAIZ = Path(__file__).resolve().parents[2]
SALIDA = RAIZ / "02_datos/crudos/enaho_pobreza_departamental.csv"


def buscar_sumaria(carpeta: Path, anio: int) -> Path:
    cand = [p for p in carpeta.joinpath(str(anio)).rglob("*")
            if p.suffix.lower() == ".dta" and p.stem.lower() == f"sumaria-{anio}"]
    if not cand:
        raise FileNotFoundError(f"sin sumaria-{anio}.dta")
    return cand[0]


def main(carpeta_enaho: str):
    carpeta = Path(carpeta_enaho)
    filas = []
    for anio in range(2004, 2026):
        try:
            ruta = buscar_sumaria(carpeta, anio)
        except FileNotFoundError as e:
            print(anio, e)
            continue
        try:
            d = pd.read_stata(ruta, convert_categoricals=False)
        except ValueError as e:
            # Las sumarias 2004-2011 (salvo 2006) vienen en formato Stata 110,
            # que pandas no lee. pyreadstat si (pip install pyreadstat).
            try:
                import pyreadstat
                d, _ = pyreadstat.read_dta(str(ruta))
            except ImportError:
                print(anio, "formato Stata antiguo; instale pyreadstat:", str(e)[:40])
                continue
        d.columns = [c.lower() for c in d.columns]
        d = d[["ubigeo", "pobreza", "factor07", "mieperho"]].copy()
        d["cod_dep"] = d["ubigeo"].astype(str).str.zfill(6).str[:2]
        for c in ("pobreza", "factor07", "mieperho"):
            d[c] = pd.to_numeric(d[c], errors="coerce").astype(float)
        d = d.dropna(subset=["pobreza", "factor07", "mieperho"])
        d["w"] = d["factor07"] * d["mieperho"]
        d["pobre"] = d["pobreza"].isin([1, 2]).astype(float)
        d["pobre_ext"] = (d["pobreza"] == 1).astype(float)
        nac = np.average(d["pobre"], weights=d["w"]) * 100
        for dep, g in d.groupby("cod_dep"):
            filas.append(dict(anio=anio, cod_dep=dep,
                              pobreza=round(np.average(g["pobre"], weights=g["w"]) * 100, 4),
                              pobreza_extrema=round(np.average(g["pobre_ext"], weights=g["w"]) * 100, 4),
                              n_hogares=len(g)))
        print(anio, ruta.name, f"nacional = {nac:.1f}%", f"departamentos = {d['cod_dep'].nunique()}")
    pd.DataFrame(filas).to_csv(SALIDA, index=False)
    print("->", SALIDA)


if __name__ == "__main__":
    main(sys.argv[1])
