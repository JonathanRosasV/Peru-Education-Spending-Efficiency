"""Cuanto del gasto en infraestructura educativa (grupo funcional 0010)
se puede atribuir a un nivel educativo leyendo el nombre del proyecto.

Recorre los 25 departamentos de un anio, lista los proyectos y reparte el
devengado en cuatro categorias: menciona solo primaria, solo secundaria,
menciona varios niveles a la vez, o no menciona ninguno.
"""
import re
import sys
import time
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from descargar_mef import Navegador

ANIO = int(sys.argv[1]) if len(sys.argv) > 1 else 2024
PAT = re.compile(r"^([A-Z0-9]{1,8})\s*:")


def celdas(nav):
    """Filas de datos como (codigo, nombre, [montos])."""
    out = []
    for tr in nav.soup.select("tr"):
        tds = [re.sub(r"\s+", " ", td.get_text(" ", strip=True))
               for td in tr.select("td")]
        if not tds:
            continue
        # La primera celda suele ser la del radio y viene vacia; la etiqueta
        # es la primera celda que empieza con "codigo:".
        idx = next((i for i, c in enumerate(tds) if PAT.match(c)), None)
        if idx is None:
            continue
        etiqueta = tds[idx]
        m = PAT.match(etiqueta)
        montos = []
        for c in tds[idx + 1:]:
            c = c.replace(",", "").strip()
            try:
                montos.append(float(c))
            except ValueError:
                montos.append(None)
        out.append((m.group(1), etiqueta, montos))
    return out


def paso(nav, boton, codigo=None):
    disponibles = nav.botones()
    b = next((x for x in ([boton] if isinstance(boton, str) else boton)
              if x in disponibles), None)
    if b is None:
        raise SystemExit(f"no hay {boton}; hay {sorted(disponibles)}")
    datos = dict(nav.campos)
    if codigo is not None:
        for tr in nav.soup.select("tr"):
            textos = [re.sub(r"\s+", " ", td.get_text(" ", strip=True))
                      for td in tr.select("td")]
            if any(PAT.match(t) and PAT.match(t).group(1) == codigo
                   for t in textos):
                rad = tr.select_one("input[type=radio]")
                if rad is None:
                    continue
                datos["grp1"] = rad.get("value")
                break
        else:
            raise SystemExit(f"no aparece {codigo}; hay "
                             f"{[c for c, _, _ in celdas(nav)][:8]}")
    datos["ctl00$CPH1$" + b] = "x"
    time.sleep(nav.espera)
    return nav._guardar(nav.s.post(nav.accion, data=datos, timeout=90))


def clasificar(nombre):
    tiene = {n for n in ("INICIAL", "PRIMARIA", "SECUNDARIA") if n in nombre}
    if tiene == {"PRIMARIA"}:
        return "solo primaria"
    if tiene == {"SECUNDARIA"}:
        return "solo secundaria"
    if tiene == {"INICIAL"}:
        return "solo inicial"
    if len(tiene) > 1:
        return "varios niveles a la vez"
    return "no menciona nivel"


nav = Navegador(espera=0.8)
nav.abrir(ANIO)
paso(nav, "BtnFuncion")
paso(nav, ["BtnDivFuncional", "BtnPrograma"], "22")
paso(nav, ["BtnGrupoFuncional", "BtnSubPrograma"], "047")
paso(nav, "BtnDepartamentoMeta", "0010")

deps = [(c, m[5] if len(m) > 5 and m[5] is not None else 0.0)
        for c, _, m in celdas(nav)]
dev_grupo = sum(d for _, d in deps)
print(f"Infraestructura educativa {ANIO}: {len(deps)} departamentos, "
      f"devengado del grupo 0010 = {dev_grupo:,.0f}\n")

totales, n_proy = {}, {}
cubierto = 0.0

for dep, dev_dep in deps:
    # Sesion nueva por departamento: reutilizar el __VIEWSTATE de una
    # consulta anterior hace que el portal devuelva tablas vacias sin avisar.
    nd = Navegador(espera=0.6)
    nd.abrir(ANIO)
    paso(nd, "BtnFuncion")
    paso(nd, ["BtnDivFuncional", "BtnPrograma"], "22")
    paso(nd, ["BtnGrupoFuncional", "BtnSubPrograma"], "047")
    paso(nd, "BtnDepartamentoMeta", "0010")
    paso(nd, "BtnProdProy", dep)

    filas_dep = [(c, e, m) for c, e, m in celdas(nd) if len(c) >= 6]
    suma_dep = 0.0
    for cod, etiqueta, montos in filas_dep:
        nombre = etiqueta.split(":", 1)[1]
        cat = clasificar(nombre)
        dev = montos[5] if len(montos) > 5 and montos[5] is not None else 0.0
        totales[cat] = totales.get(cat, 0.0) + dev
        n_proy[cat] = n_proy.get(cat, 0) + 1
        suma_dep += dev
    cubierto += suma_dep
    print(f"  {dep}: {len(filas_dep):>3} proyectos, {suma_dep:>15,.0f} "
          f"de {dev_dep:,.0f}")

total = sum(totales.values())
print(f"\n{'categoria':<26} {'proyectos':>10} {'devengado':>18} {'%':>7}")
for cat in sorted(totales, key=lambda k: -totales[k]):
    print(f"{cat:<26} {n_proy[cat]:>10} {totales[cat]:>18,.0f} "
          f"{100*totales[cat]/total:>6.1f}%")
print(f"{'TOTAL detallado':<26} {sum(n_proy.values()):>10} {total:>18,.0f}")
print(f"\nDevengado del grupo 0010 : {dev_grupo:>18,.0f}")
print(f"Cubierto por proyectos   : {cubierto:>18,.0f} "
      f"({100*cubierto/dev_grupo:.1f}%)")
print(f"No aparece como proyecto : {dev_grupo-cubierto:>18,.0f} "
      f"({100*(dev_grupo-cubierto)/dev_grupo:.1f}%)")

atribuible = totales.get("solo primaria", 0) + totales.get("solo secundaria", 0)
print(f"\nAtribuible a primaria o secundaria sin ambiguedad: "
      f"{atribuible:,.0f} ({100*atribuible/dev_grupo:.1f}% del grupo 0010)")
