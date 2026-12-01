"""Segunda etapa: determinantes de la ineficiencia. Regresion truncada con bootstrap
(Simar y Wilson, 2007, algoritmo 1) y Tobit comparativo.

Variable dependiente: delta = 1/ef >= 1 (eficiencia de Farrell orientada al producto; delta = 1 en la
frontera, delta = 1,05 significa que podria producir 5 % mas con el mismo gasto). Coeficiente
positivo = el factor AUMENTA la ineficiencia.
Algoritmo 1: (i) se estiman delta por DEA; (ii) regresion truncada en 1 sobre las observaciones con
delta > 1; (iii) L replicas: delta*_i = z_i b + e_i, con e_i ~ N(0, s^2) truncada en 1 - z_i b, y se
reestima; IC percentiles al 95 %.
Uso: python segunda_etapa.py <eficiencia.csv> <desde> <hasta> <L> <tag> [con_desnutricion]
"""
import sys, numpy as np, pandas as pd
from scipy import optimize, stats
from pathlib import Path
U = str(Path(__file__).resolve().parents[1] / 'procesados') + '/'  # 02_datos/procesados/

def truncreg(y, Z, b0=None):
    """MLE de y = Zb + e, e ~ N(0,s2), truncada por la izquierda en 1."""
    if b0 is None:
        b0 = np.linalg.lstsq(Z, y, rcond=None)[0]; s0 = np.std(y - Z @ b0)
        b0 = np.r_[b0, np.log(s0)]
    def nll(t):
        b, s = t[:-1], np.exp(t[-1]); m = Z @ b
        return -(stats.norm.logpdf((y - m) / s) - np.log(s) - stats.norm.logsf((1 - m) / s)).sum()
    r = optimize.minimize(nll, b0, method='BFGS', options={'maxiter': 2000, 'gtol': 1e-6})
    return r.x, r

def tobit(y, Z):
    """Tobit censurado por la izquierda en 1 (lo que usa la literatura previa)."""
    b0 = np.linalg.lstsq(Z, y, rcond=None)[0]; t0 = np.r_[b0, np.log(np.std(y - Z @ b0))]
    cen = y <= 1 + 1e-9
    def nll(t):
        b, s = t[:-1], np.exp(t[-1]); m = Z @ b
        return -(np.where(cen, stats.norm.logcdf((1 - m) / s), stats.norm.logpdf((y - m) / s) - np.log(s))).sum()
    r = optimize.minimize(nll, t0, method='BFGS', options={'maxiter': 2000})
    H = r.hess_inv; se = np.sqrt(np.diag(H))
    return r.x, se

def main(fef, desde, hasta, L, tag, con_desn=False):
    e = pd.read_csv(fef, dtype={'cod_dep': str}); e['cod_dep'] = e.cod_dep.str.zfill(2)
    n = pd.read_csv(U + 'insumos_nuevos.csv', dtype={'cod_dep': str}); n['cod_dep'] = n.cod_dep.str.zfill(2)
    p = pd.read_csv(U + 'panel_dea.csv', dtype={'cod_dep': str}); p['cod_dep'] = p.cod_dep.str.zfill(2)
    d = (e[['cod_dep', 'nivel', 'anio', 'ef']]
         .merge(n[['cod_dep', 'nivel', 'anio', 'pobreza', 'ruralidad_emp', 'trabajo_infantil', 'pbi_pc_real']], on=['cod_dep', 'nivel', 'anio'])
         .merge(p[['cod_dep', 'nivel', 'anio', 'analfabetismo', 'desnutricion']], on=['cod_dep', 'nivel', 'anio']))
    d = d[d.anio.between(desde, hasta)].copy()
    d['delta'] = 1 / d.ef
    d['log_pbi_pc'] = np.log(d.pbi_pc_real)
    X = ['pobreza', 'ruralidad_emp', 'trabajo_infantil', 'analfabetismo', 'log_pbi_pc'] + (['desnutricion'] if con_desn else [])
    rng = np.random.default_rng(20261124); res = []
    for niv, g in d.groupby('nivel'):
        g = g.dropna(subset=X + ['delta'])
        anios = pd.get_dummies(g.anio, prefix='a', drop_first=True).astype(float)
        Zdf = pd.concat([pd.Series(1.0, index=g.index, name='const'), g[X].astype(float), anios], axis=1)
        nombres = list(Zdf.columns); Z = Zdf.values; y = g.delta.values
        dentro = y > 1 + 1e-6
        bh, r = truncreg(y[dentro], Z[dentro]); b, s = bh[:-1], np.exp(bh[-1])
        Zt = Z[dentro]; m = Zt @ b; B = []
        for _ in range(L):
            a = (1 - m) / s                       # truncamiento por la izquierda (estandarizado)
            eps = stats.truncnorm.rvs(a, np.inf, loc=0, scale=s, random_state=rng)
            bb, rr = truncreg(m + eps, Zt, bh)
            if rr.success or rr.status == 2: B.append(bb[:-1])
        B = np.array(B); lo, hi = np.percentile(B, [2.5, 97.5], axis=0)
        tb, tse = tobit(y, Z)
        for j, k in enumerate(nombres):
            if k.startswith('a_'): continue
            res.append(dict(nivel=niv, variable=k, coef=b[j], ic_inf=lo[j], ic_sup=hi[j],
                            signif=bool(lo[j] > 0 or hi[j] < 0), tobit=tb[j], tobit_z=tb[j] / tse[j],
                            n_total=len(y), n_trunc=int(dentro.sum()), replicas=len(B), sigma=s))
        print(niv, 'n =', len(y), 'en la frontera =', int((~dentro).sum()), 'replicas validas =', len(B))
    out = pd.DataFrame(res); out.to_csv(f'segunda_etapa_{tag}.csv', index=False)
    with pd.option_context('display.width', 200):
        print(out[['nivel', 'variable', 'coef', 'ic_inf', 'ic_sup', 'signif', 'tobit', 'tobit_z']].round(4).to_string(index=False))

if __name__ == '__main__':
    a = sys.argv
    main(a[1], int(a[2]), int(a[3]), int(a[4]), a[5], len(a) > 6)
