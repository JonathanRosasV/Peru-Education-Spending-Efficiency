"""Une los insumos nuevos (2026-11-23) en una tabla larga compatible con el panel.

Lee de 02_datos/crudos/:
  censo_escolar_matricula_publica_2004_2008.csv      (2004-2007; 2008 solo valida)
  escale_matricula_publica_2008_2025.csv             (2008-2025)
  censo_escolar_matricula_publica_rural_2004_2008.csv
  escale_matricula_publica_rural_2008_2025.csv
  enaho_pobreza_departamental.csv
  bcrp_ipc.csv
y el panel actual 02_datos/procesados/panel_dea.csv (para gasto_devengado y gasto_alumno_escale).

Escribe 02_datos/procesados/insumos_nuevos.csv con una fila por departamento-nivel-anio:
  matricula_publica, ruralidad (% de la matricula publica en area rural), pobreza,
  pobreza_extrema, pbi_pc_real (soles de 2007 por habitante, 2001-2025; 2001-2006 empalmados), trabajo_infantil (% de 6-13 anios, ENAHO), deflactor (IPC promedio 2025 = 100) y gasto_alumno_propio
  (gasto devengado del MEF / matricula publica, en soles de 2025).

No modifica el panel: la integracion definitiva se hace en 02_limpiar.R / 03_construir_panel.R.
"""
import unicodedata
from pathlib import Path
import numpy as np
import pandas as pd
ANIO_BASE = 2025  # anio base de los precios constantes (IPC promedio anual = 100)

RAIZ = Path(__file__).resolve().parents[2]
CR = RAIZ / "02_datos/crudos"
PR = RAIZ / "02_datos/procesados"


def norm(s):
    s = unicodedata.normalize("NFKD", str(s)).encode("ascii", "ignore").decode().lower().strip()
    return s


def largo(df, cols, nombre):
    out = df.melt(id_vars=["anio", "cod_dep"], value_vars=cols, var_name="nivel", value_name=nombre)
    out["nivel"] = out["nivel"].str.split("_").str[0]
    return out


def lima_escale(var="gasto_alumno_escale"):
    """Gasto por alumno de ESCALE para Lima, corregido.

    ESCALE publica Lima Metropolitana y Lima Provincias por separado desde 2007; hasta 2006 la
    fila 'Lima Metropolitana' es el departamento entero. colapsar_lima() de 00_utils.R suma toda
    variable 'gasto_*', y con ello SUMO los dos gastos por alumno (una razon), lo que duplicaba
    el valor de Lima. Aqui se rehace como media ponderada por matricula publica de cada DRE
    (Magnitudes, crudos/escale_matricula_publica_lima_dre_2008_2025.csv; 2001-2007 usan pesos 2008).
    Para tna y tco las dos mitades existen desde 2001; el peso por matricula publica es una
    aproximacion (el denominador correcto es la poblacion en edad normativa).
    """
    w = pd.read_csv(CR / "escale_matricula_publica_lima_dre_2008_2025.csv")
    w = pd.concat([w] + [w[w.anio == 2008].assign(anio=a) for a in range(2001, 2008)])  # antes de 2008: pesos 2008
    filas = []
    for nivel in ("primaria", "secundaria"):
        g = []
        for f in sorted(CR.glob(f"escale_{var}_{nivel}_*")):
            t = pd.read_excel(f, header=None)
            fila_anios = t.index[t.iloc[:, 2].astype(str).str.match(r"^(19|20)\d\d")][0]
            anios = t.iloc[fila_anios, 2:].tolist()
            for etiqueta in ("Lima Metropolitana", "Lima Provincias"):
                r = t[t.iloc[:, 1].astype(str).str.startswith(etiqueta)].iloc[0, 2:]
                for a, v in zip(anios, r):
                    if pd.notna(a) and str(a)[:2] in ("19", "20"):
                        g.append((int(str(a)[:4]), etiqueta, pd.to_numeric(v, errors="coerce")))
        g = pd.DataFrame(g, columns=["anio", "dre", "g"]).drop_duplicates(["anio", "dre"])
        for a, x in g.groupby("anio"):
            x = x.set_index("dre").g
            if (var.startswith("gasto") and a < 2007) or pd.isna(x.get("Lima Provincias")):
                val = x["Lima Metropolitana"]
            else:
                ww = w[w.anio == a].set_index("dre")[f"{nivel}_publica"]
                val = (x * ww).sum() / ww.sum()
            filas.append(dict(anio=a, cod_dep="15", nivel=nivel, g_lima=val))
    # (tambien sirve para tna/tco: colapsar_lima() las promedio sin peso porque el panel no trae matricula)
    return pd.DataFrame(filas)


def main():
    panel = pd.read_csv(PR / "panel_dea.csv", dtype={"cod_dep": str})
    panel["cod_dep"] = panel["cod_dep"].str.zfill(2)
    mapa = {norm(n): c for n, c in panel[["departamento", "cod_dep"]].drop_duplicates().values}

    ce = pd.read_csv(CR / "censo_escolar_matricula_publica_2004_2008.csv", dtype={"cod_dep": str})
    mg = pd.read_csv(CR / "escale_matricula_publica_2008_2025.csv")
    mg = mg[mg.departamento != "Total"].copy()
    mg["cod_dep"] = mg.departamento.map(lambda n: mapa[norm(n)])
    mat = pd.concat([ce[ce.anio < 2008], mg])[["anio", "cod_dep", "primaria_publica", "secundaria_publica"]]
    mat = largo(mat, ["primaria_publica", "secundaria_publica"], "matricula_publica")

    cr = pd.read_csv(CR / "censo_escolar_matricula_publica_rural_2004_2008.csv", dtype={"cod_dep": str})
    mr = pd.read_csv(CR / "escale_matricula_publica_rural_2008_2025.csv")
    mr = mr[mr.departamento != "Total"].copy()
    mr["cod_dep"] = mr.departamento.map(lambda n: mapa[norm(n)])
    rur = pd.concat([cr[cr.anio < 2008], mr])[["anio", "cod_dep", "primaria_publica_rural", "secundaria_publica_rural"]]
    rur = largo(rur, ["primaria_publica_rural", "secundaria_publica_rural"], "matricula_publica_rural")

    pob = pd.read_csv(CR / "enaho_pobreza_departamental.csv", dtype={"cod_dep": str})[["anio", "cod_dep", "pobreza", "pobreza_extrema"]]
    pbi = pd.read_csv(CR / "inei_pbi_departamental_2001_2025.csv", dtype={"cod_dep": str})[["anio", "cod_dep", "pbi_pc_real"]]
    pbi["cod_dep"] = pbi["cod_dep"].str.zfill(2)
    ti = pd.read_csv(CR / "enaho_trabajo_infantil_departamental.csv", dtype={"cod_dep": str})[["anio", "cod_dep", "trabajo_infantil"]]
    ti["cod_dep"] = ti["cod_dep"].str.zfill(2)
    ipc = pd.read_csv(CR / "bcrp_ipc.csv")
    ipc["deflactor"] = ipc.ipc_prom / ipc.loc[ipc.anio == ANIO_BASE, "ipc_prom"].iloc[0] * 100

    d = panel[["cod_dep", "departamento", "nivel", "anio", "gasto_devengado", "gasto_alumno_escale", "tna", "tco"]].copy()
    for var in ("gasto_alumno_escale", "tna", "tco"):
        lim = lima_escale(var)
        d = d.merge(lim, on=["anio", "cod_dep", "nivel"], how="left")
        d[var] = d.g_lima.combine_first(d[var])
        d = d.drop(columns="g_lima")
    d = (d.merge(mat, on=["anio", "cod_dep", "nivel"], how="left")
          .merge(rur, on=["anio", "cod_dep", "nivel"], how="left")
          .merge(pob, on=["anio", "cod_dep"], how="left")
          .merge(pbi, on=["anio", "cod_dep"], how="left")
          .merge(ti, on=["anio", "cod_dep"], how="left")
          .merge(ipc[["anio", "deflactor"]], on="anio", how="left"))
    d["ruralidad"] = 100 * d.matricula_publica_rural / d.matricula_publica
    # Quiebres de definicion del area en ESCALE: 2020 (+12 pp en primaria, +14 en secundaria a nivel
    # nacional) y 2014 (-5 pp). ruralidad_emp lleva toda la serie a la definicion vigente desde 2020:
    # desplaza hacia arriba o abajo cada tramo anterior en el salto observado en ese departamento y
    # nivel entre el ultimo anio del tramo y el primero del siguiente (empalme aditivo; supone que
    # el cambio real en ese anio fue nulo). Las indicadoras permiten controlarlo en la regresion.
    d["quiebre_rural_2014"] = (d.anio >= 2014).astype(int)
    d["quiebre_rural_2020"] = (d.anio >= 2020).astype(int)
    d["quiebre_enaho_2020"] = (d.anio == 2020).astype(int)   # ENAHO telefonica (pandemia)
    d = d.sort_values(["cod_dep", "nivel", "anio"])
    def empalmar(g):
        g = g.set_index("anio").ruralidad.copy()
        for corte in (2020, 2014):
            if corte in g.index and corte - 1 in g.index and pd.notna(g[corte]) and pd.notna(g[corte - 1]):
                g.loc[g.index < corte] += g[corte] - g[corte - 1]
        return g.clip(0, 100)
    emp = pd.concat([empalmar(g).rename("ruralidad_emp").reset_index().assign(cod_dep=k[0], nivel=k[1])
                     for k, g in d.groupby(["cod_dep", "nivel"])])
    d = d.merge(emp, on=["cod_dep", "nivel", "anio"], how="left")
    d["gasto_alumno_propio"] = d.gasto_devengado / d.matricula_publica * 100 / d.deflactor
    d["gasto_alumno_escale_real"] = d.gasto_alumno_escale * 100 / d.deflactor
    d = d.sort_values(["nivel", "cod_dep", "anio"])
    d.to_csv(PR / "insumos_nuevos.csv", index=False)
    print("filas", len(d))
    print(d.groupby("nivel")[["matricula_publica", "ruralidad", "pobreza", "gasto_alumno_propio"]]
          .apply(lambda g: g.notna().groupby(d.loc[g.index, "anio"]).all().all(axis=1).pipe(lambda s: f"{s.idxmax()}-{s[::-1].idxmax()}" if s.any() else "-")).to_string())
    return d


if __name__ == "__main__":
    main()
