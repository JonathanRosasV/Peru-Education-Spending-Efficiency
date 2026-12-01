"""Indice de Malmquist orientado al producto (Fare, Grosskopf, Norris y Zhang, 1994).

Un insumo (gasto por alumno real) y dos productos (TNA, TCO), por nivel, entre anios consecutivos.
Distancias de Shephard D = 1/phi con rendimientos constantes (CRS) para M = EC x TC, y con VRS
para partir EC en eficiencia pura (PEC) y de escala (SEC = EC / PEC).
M > 1: mejora de productividad. EC > 1: acercamiento a la frontera. TC > 1: la frontera se desplaza.
Uso: python malmquist.py <insumo> <desde> <salida.csv>
"""
import sys, numpy as np, pandas as pd
from scipy.optimize import linprog
from pathlib import Path
U = str(Path(__file__).resolve().parents[1] / 'procesados') + '/'  # 02_datos/procesados/

def phi(X, Y, x0, y0, vrs):
    n = len(X); c = np.r_[-1.0, np.zeros(n)]
    A = [np.r_[y0[j], -Y[:, j]] for j in range(Y.shape[1])] + [np.r_[0.0, X]]
    b = [0.0] * Y.shape[1] + [x0]
    kw = dict(A_eq=np.r_[0.0, np.ones(n)][None, :], b_eq=[1.0]) if vrs else {}
    r = linprog(c, A_ub=np.array(A), b_ub=np.array(b), bounds=[(0, None)] * (n + 1), method='highs', **kw)
    return r.x[0] if r.status == 0 else np.nan     # VRS entre periodos puede ser infactible

def D(Xr, Yr, X, Y, vrs=False):
    return np.array([1 / phi(Xr, Yr, X[i], Y[i], vrs) for i in range(len(X))])

def main(insumo, desde, salida):
    p = pd.read_csv(U + 'panel_dea.csv', dtype={'cod_dep': str}); n = pd.read_csv(U + 'insumos_nuevos.csv', dtype={'cod_dep': str})
    p['cod_dep'] = p.cod_dep.str.zfill(2); n['cod_dep'] = n.cod_dep.str.zfill(2)
    d = p[['cod_dep', 'departamento', 'nivel', 'anio']].merge(n[['cod_dep', 'nivel', 'anio', 'tna', 'tco', insumo]], on=['cod_dep', 'nivel', 'anio'])
    d = d[d.anio >= desde].dropna()
    filas = []
    for niv, g in d.groupby('nivel'):
        anios = sorted(g.anio.unique())
        for t0, t1 in zip(anios[:-1], anios[1:]):
            a = g[g.anio == t0].set_index('cod_dep'); b = g[g.anio == t1].set_index('cod_dep')
            com = a.index.intersection(b.index); a = a.loc[com]; b = b.loc[com]
            X0, Y0 = a[insumo].values.astype(float), a[['tna', 'tco']].values.astype(float)
            X1, Y1 = b[insumo].values.astype(float), b[['tna', 'tco']].values.astype(float)
            d00, d01 = D(X0, Y0, X0, Y0), D(X0, Y0, X1, Y1)    # D^t(t), D^t(t+1)
            d11, d10 = D(X1, Y1, X1, Y1), D(X1, Y1, X0, Y0)    # D^{t+1}(t+1), D^{t+1}(t)
            v00, v11 = D(X0, Y0, X0, Y0, True), D(X1, Y1, X1, Y1, True)
            ec = d11 / d00; tc = np.sqrt((d01 / d11) * (d00 / d10)); pec = v11 / v00
            for i, k in enumerate(com):
                filas.append(dict(cod_dep=k, departamento=a.departamento.iloc[i], nivel=niv, anio=t1,
                                  M=ec[i] * tc[i], EC=ec[i], TC=tc[i], PEC=pec[i], SEC=ec[i] / pec[i]))
    out = pd.DataFrame(filas); out.to_csv(salida, index=False)
    gm = lambda s: float(np.exp(np.log(s).mean()))
    print(out.groupby('nivel')[['M', 'EC', 'TC', 'PEC', 'SEC']].agg(gm).round(4))
    acum = out.groupby(['nivel', 'cod_dep'])[['M', 'EC', 'TC']].prod().groupby('nivel').agg(gm)
    print('acumulado (media geometrica de departamentos):'); print(acum.round(3))

if __name__ == '__main__':
    main(sys.argv[1], int(sys.argv[2]), sys.argv[3])
