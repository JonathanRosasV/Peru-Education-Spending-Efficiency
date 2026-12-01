"""Tasa de trabajo infantil (6-13 anios) por departamento, 2004-2025, desde la ENAHO (modulo 200).

Definicion (calculo propio, no oficial): porcentaje de residentes habituales de 6 a 13 anios que
la semana pasada trabajaron (p210 = 1) o realizaron alguna actividad economica (p211a / t211 en
1-7: ayudar en negocio familiar, labores domesticas en otra vivienda, elaborar o vender productos,
chacra o pastoreo, prestar servicios; t211 = 12 'trabajando'). No cuenta los quehaceres del propio
hogar (8). Peso: facpob07. Residente: p204 = 1 (miembro del hogar).
Por que 6-13: el modulo 200 pregunta p210 solo a ese grupo; los de 14 a mas van al modulo 500.
Lectura: pandas (convert_categoricals=False); Stata 110 (2004-2011 salvo 2006) con pyreadstat.
Salida : crudos/enaho_trabajo_infantil_departamental.csv
Uso    : python calcular_trabajo_infantil_enaho.py <carpeta_enaho> [anio_desde anio_hasta] [salida]
"""
import sys
from pathlib import Path
import numpy as np, pandas as pd

R = Path(__file__).resolve().parents[1]

def leer(ruta, cols):
    try:
        with pd.read_stata(ruta, convert_categoricals=False, iterator=True) as it:
            disp = [c for c in it.variable_labels() if c.lower() in cols]
        d = pd.read_stata(ruta, convert_categoricals=False, columns=disp)
    except ValueError:
        import pyreadstat
        _, meta = pyreadstat.read_dta(str(ruta), metadataonly=True)
        disp = [c for c in meta.column_names if c.lower() in cols]
        d, _ = pyreadstat.read_dta(str(ruta), usecols=disp)
    d.columns = [c.lower() for c in d.columns]
    return d

def main(carpeta, desde=2004, hasta=2025, salida=None):
    filas = []
    for a in range(desde, hasta + 1):
        f = [p for p in Path(carpeta, str(a)).rglob('*') if p.suffix.lower() == '.dta' and p.stem.lower() == f'enaho01-{a}-200']
        if not f: print(a, 'sin modulo 200'); continue
        d = leer(f[0], {'ubigeo', 'p204', 'p208a', 'p210', 'p211a', 't211', 'facpob07'})
        for c in d.columns:
            if c != 'ubigeo': d[c] = pd.to_numeric(d[c], errors='coerce').astype(float)
        if 'facpob07' not in d: print(a, 'sin facpob07'); continue
        d = d[(d.p204 == 1) & d.p208a.between(6, 13) & d.facpob07.notna()]
        econ = set(range(1, 8))
        trab = (d.p210 == 1)
        if 'p211a' in d: trab |= d.p211a.isin(econ)
        if 't211' in d: trab |= d.t211.isin(econ | {12})
        d = d.assign(t=trab.astype(float), cod_dep=d.ubigeo.astype(str).str.strip().str.split('.').str[0].str.zfill(6).str[:2])
        for k, g in d.groupby('cod_dep'):
            filas.append(dict(anio=a, cod_dep=k, trabajo_infantil=round(np.average(g.t, weights=g.facpob07) * 100, 4), n_ninos=len(g)))
        print(a, f[0].name, 'nacional = %.1f%%' % (np.average(d.t, weights=d.facpob07) * 100), 'vars:', sorted(set(d.columns) & {'p211a', 't211'}))
    out = salida or (R / 'crudos/enaho_trabajo_infantil_departamental.csv')
    pd.DataFrame(filas).to_csv(out, index=False); print('->', out)

if __name__ == '__main__':
    a = sys.argv
    main(a[1], int(a[2]) if len(a) > 2 else 2004, int(a[3]) if len(a) > 3 else 2025, a[4] if len(a) > 4 else None)
