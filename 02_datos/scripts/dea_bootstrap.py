"""DEA-VRS orientado a producto (1 insumo, 2 productos) + bootstrap de Simar y Wilson (1998)."""
import sys, numpy as np, pandas as pd
from scipy.optimize import linprog
from pathlib import Path
U = str(Path(__file__).resolve().parents[1] / 'procesados') + '/'  # 02_datos/procesados/

def phi_vrs(X, Y, x0, y0):
    # max phi s.t. Y'l >= phi*y0 ; X'l <= x0 ; sum l = 1 ; l>=0   (variables: phi, l)
    n = len(X); c = np.r_[-1.0, np.zeros(n)]
    A = [np.r_[y0[j], -Y[:, j]] for j in range(Y.shape[1])] + [np.r_[0.0, X]]
    b = [0.0]*Y.shape[1] + [x0]
    r = linprog(c, A_ub=np.array(A), b_ub=np.array(b), A_eq=np.r_[0.0, np.ones(n)][None, :], b_eq=[1.0],
                bounds=[(0, None)]*(n+1), method='highs')
    return r.x[0]

def dea(X, Y, Xr=None, Yr=None):
    Xr = X if Xr is None else Xr; Yr = Y if Yr is None else Yr
    return np.array([phi_vrs(Xr, Yr, X[i], Y[i]) for i in range(len(X))])

def bootstrap(X, Y, B, rng):
    phi = dea(X, Y); d = 1/phi                      # Farrell-Shephard: d in (0,1]
    n = len(d); refl = np.r_[d, 2-d]
    h = 1.06*min(np.std(refl), (np.percentile(refl,75)-np.percentile(refl,25))/1.34)*(2*n)**(-1/5)
    out = np.empty((B, n))
    for b in range(B):
        beta = rng.choice(refl, n)
        bs = beta.mean() + (beta + h*rng.standard_normal(n) - beta.mean())/np.sqrt(1 + h**2/np.var(refl))   # suavizado y corregido en varianza
        bs = np.where(bs > 1, 2-bs, bs)            # reflejo
        Yb = Y * (bs/d)[:, None]                   # pseudo-muestra: frontera estimada Y/d contraida por bs
        out[b] = 1/dea(X, Y, X, Yb)
    bias = out.mean(0) - d
    return d, d - bias, np.percentile(out - d, 2.5, 0), np.percentile(out - d, 97.5, 0)

def uno(X, Y, B, seed):
    if not B:
        return 1/dea(X, Y), None, None, None
    return bootstrap(X, Y, B, np.random.default_rng(seed))

def main(insumo, desde, B, tag):
    p = pd.read_csv(U+'panel_dea.csv', dtype={'cod_dep': str}); n = pd.read_csv(U+'insumos_nuevos.csv', dtype={'cod_dep': str})
    p['cod_dep']=p.cod_dep.str.zfill(2); n['cod_dep']=n.cod_dep.str.zfill(2)
    # tna y tco de insumos_nuevos: Lima corregida (media ponderada de sus dos DRE, no simple)
    d = p.drop(columns=['tna','tco']).merge(n[['cod_dep','nivel','anio','tna','tco','gasto_alumno_propio','gasto_alumno_escale_real','pobreza','ruralidad','matricula_publica','pbi_pc_real','trabajo_infantil']], on=['cod_dep','nivel','anio'], how='left')
    d = d[d.anio >= desde].dropna(subset=[insumo, 'tna', 'tco']); d = d[d[insumo] > 0]
    grupos = list(d.groupby(['nivel', 'anio']))
    from multiprocessing import Pool
    with Pool() as pool:
        salidas = pool.starmap(uno, [(g[insumo].values.astype(float), g[['tna','tco']].values.astype(float), B, 20261123 + i) for i, (_, g) in enumerate(grupos)])
    res = []
    for ((niv, a), g), (ef, bc, lo, hi) in zip(grupos, salidas):
        r = g[['cod_dep','departamento','nivel','anio',insumo,'tna','tco','pobreza','ruralidad','pbi_pc_real','trabajo_infantil','gasto_infra','analfabetismo','desnutricion','alum_docente','matricula_publica']].copy()
        r['ef'] = ef
        if B: r['ef_bc'] = bc; r['ic_inf'] = ef - hi; r['ic_sup'] = ef - lo
        res.append(r)
        print(niv, a, len(g), round(ef.mean(), 3), flush=True)
    pd.concat(res).to_csv(f'eficiencia_{tag}.csv', index=False)

if __name__ == '__main__':
    main(sys.argv[1], int(sys.argv[2]), int(sys.argv[3]), sys.argv[4])
