"""PBI departamental real (INEI, precios de 2007) y PBI per capita, 2007-2025.

Entrada : crudos/pbi_departamentos_2007_2025.xlsm (cuadro pbi_d_1, miles de soles de 2007;
          2023-2024 preliminares, 2025 estimado), descargado a mano por Jonathan del INEI.
          Poblacion: suma de factor07 x mieperho de las sumarias ENAHO (poblacion en
          viviendas particulares; aproximacion a la proyeccion del INEI).
Lima    : en el cuadro, 'Lima' = Callao + 'Provincia de Lima' + 'Region Lima' (Lima provincias).
          El panel usa Lima sin Callao (15) = Provincia de Lima + Region Lima, y Callao aparte (07).
Nota    : la suma departamental es el VAB (sin impuestos ni derechos de importacion).
Empalme : 2001-2006 se retropolan con las tasas de la serie base 1994 (INEI, PBI por
          Departamentos 2001-2010, cuadro 1; crudos/inei_pbi_departamental_base1994_2001_2007.csv):
          VAB07(t) = VAB07(2007) x VAB94(t) / VAB94(2007). En base 1994 Lima incluye Callao, por lo
          que Lima (15) y Callao (07) usan la misma tasa. Columna 'estado' = 'empalme_base1994'.
          Poblacion 2001-2003: la ENAHO con factor07 empieza en 2004; se extrapola hacia atras con
          la tasa media de crecimiento 2004-2008 de cada departamento (aproximacion).
Salida  : crudos/inei_pbi_departamental_2001_2025.csv (con 2001-2006 empalmados)
Uso     : python armar_pbi_departamental.py <carpeta_enaho> [pob_2004_2011.csv]
"""
import sys, unicodedata
from pathlib import Path
import pandas as pd

R = Path(__file__).resolve().parents[1]
COD = {'amazonas':'01','ancash':'02','apurimac':'03','arequipa':'04','ayacucho':'05','cajamarca':'06',
       'prov. const. del callao':'07','cusco':'08','huancavelica':'09','huanuco':'10','ica':'11','junin':'12',
       'la libertad':'13','lambayeque':'14','lima15':'15','loreto':'16','madre de dios':'17','moquegua':'18',
       'pasco':'19','piura':'20','puno':'21','san martin':'22','tacna':'23','tumbes':'24','ucayali':'25'}
def norm(s): return unicodedata.normalize('NFKD', str(s)).encode('ascii', 'ignore').decode().strip().lower()

def pbi():
    d = pd.read_excel(R / 'crudos/pbi_departamentos_2007_2025.xlsm', 'pbi_d_1', header=None)
    anios = [int(str(a)[:4]) for a in d.iloc[6, 1:20]]
    t = d.iloc[8:35, :20].copy(); t.columns = ['dep'] + anios
    t['n'] = t.dep.map(norm)
    lim = t.set_index('n').loc[['lima', 'prov. const. del callao', 'region lima', 'provincia de lima'], anios].astype(float)
    assert (abs(lim.loc['lima'] - lim.iloc[1:].sum()) < 5).all()
    l15 = lim.loc['region lima'] + lim.loc['provincia de lima']
    t = pd.concat([t, pd.DataFrame([{'dep': 'Lima sin Callao', 'n': 'lima15', **l15.to_dict()}])], ignore_index=True)
    t = t[t.n.isin(COD)]; t['cod_dep'] = t.n.map(COD)
    assert t.cod_dep.nunique() == 25
    return t.melt(id_vars='cod_dep', value_vars=anios, var_name='anio', value_name='pbi_real_miles').astype({'anio': int, 'pbi_real_miles': float})

def poblacion(carpeta, previo):
    filas = []
    for a in list(range(2004, 2026)):
        f = [p for p in Path(carpeta, str(a)).rglob('*') if p.suffix.lower() == '.dta' and p.stem.lower() == f'sumaria-{a}']
        if not f: continue
        try:
            s = pd.read_stata(f[0], convert_categoricals=False, columns=None)
        except ValueError:
            continue   # Stata 110: viene del archivo previo (pyreadstat)
        s.columns = [c.lower() for c in s.columns]
        s['cod_dep'] = s.ubigeo.astype(str).str.zfill(6).str[:2]
        s['p'] = s.factor07.astype(float) * s.mieperho.astype(float)
        for k, v in s.groupby('cod_dep').p.sum().items(): filas.append((a, k, round(v)))
    p = pd.DataFrame(filas, columns=['anio', 'cod_dep', 'poblacion_enaho'])
    if previo:
        q = pd.read_csv(previo, dtype={'cod_dep': str}); q['cod_dep'] = q.cod_dep.str.zfill(2)
        p = pd.concat([q[~q.anio.isin(p.anio)], p])
    return p.sort_values(['anio', 'cod_dep'])

if __name__ == '__main__':
    b = pbi(); p = poblacion(sys.argv[1], sys.argv[2] if len(sys.argv) > 2 else None)
    # --- empalme 2001-2006 con base 1994
    v = pd.read_csv(R / 'crudos/inei_pbi_departamental_base1994_2001_2007.csv')
    v['n'] = v.departamento.map(norm).replace({'lima (incluye callao)': 'lima15'})
    v = pd.concat([v, v[v.n == 'lima15'].assign(n='prov. const. del callao')])
    v['cod_dep'] = v.n.map(COD); assert v.cod_dep.notna().all() and v.cod_dep.nunique() == 25
    base07 = b[b.anio == 2007].set_index('cod_dep').pbi_real_miles
    filas = []
    for _, r in v.iterrows():
        for a in range(2001, 2007):
            filas.append(dict(cod_dep=r.cod_dep, anio=a, pbi_real_miles=base07[r.cod_dep] * r[str(a)] / r['2007']))
    b = pd.concat([pd.DataFrame(filas), b]).sort_values(['anio', 'cod_dep'])
    # --- poblacion 2001-2003 por extrapolacion
    import numpy as np
    ext = []
    for k, g in p.groupby('cod_dep'):
        g = g.set_index('anio').poblacion_enaho.astype(float)
        tasa = (np.log(g[2008]) - np.log(g[2004])) / 4
        for a in (2001, 2002, 2003): ext.append((a, k, round(g[2004] * np.exp(-tasa * (2004 - a)))))
    p = pd.concat([pd.DataFrame(ext, columns=p.columns), p]).sort_values(['anio', 'cod_dep'])
    out = b.merge(p, on=['anio', 'cod_dep'], how='left')
    out['poblacion_enaho'] = out.poblacion_enaho.astype(float); out['pbi_pc_real'] = (out.pbi_real_miles * 1000 / out.poblacion_enaho).round(1)
    out['estado'] = out.anio.map(lambda a: 'estimado' if a == 2025 else ('preliminar' if a >= 2023 else ('empalme_base1994' if a < 2007 else 'definitivo')))
    out.to_csv(R / 'crudos/inei_pbi_departamental_2001_2025.csv', index=False)
    p.to_csv(R / 'procesados/poblacion_enaho_2004_2025.csv', index=False)
    print(out.groupby('anio').agg(pbi=('pbi_real_miles', 'sum'), pob=('poblacion_enaho', 'sum')).round(0).to_string())
    print(out[out.anio == 2024].sort_values('pbi_pc_real')[['cod_dep', 'pbi_pc_real']].to_string())
