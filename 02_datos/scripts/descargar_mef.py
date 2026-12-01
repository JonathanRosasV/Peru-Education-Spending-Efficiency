"""
descargar_mef.py
Descarga el gasto público en educación básica por departamento, nivel y año
desde Consulta Amigable del MEF, replicando la navegación del portal.

Por qué un script y no clics: el portal no ofrece descarga masiva (la pestaña
Descargas exige usuario registrado con CAPTCHA) y son 78 consultas. Además el
MEF revisa cifras hacia atrás, así que la única forma de que el resultado sea
replicable es dejar registrada la fecha de cada extracción, que es lo que hace
la bitácora FUENTES.md.

Cómo navega el portal (verificado el 2026-08-02):
  - El formulario postea a Navegar_7.aspx, no a Navegar.aspx.
  - Seleccionar una fila NO dispara un postback: el radio `grp1` solo se marca
    del lado del cliente. La selección y el botón de la dimensión siguiente
    viajan juntos en el MISMO post. Mandarlos por separado devuelve
    "No hay resultados" sin explicar por qué.

Dos rutas distintas según el año:
  2000-2008  Función 09 EDUCACION Y CULTURA -> Programa 027 primaria / 028 secundaria
  2009-2025  Función 22 EDUCACION -> División funcional 047 EDUCACION BASICA
             -> Grupo funcional 0104 primaria / 0105 secundaria

Uso:
    python descargar_mef.py                      # 2000-2025, ambos niveles
    python descargar_mef.py --desde 2020 --hasta 2025
    python descargar_mef.py --infraestructura    # además la partida sin nivel
    python descargar_mef.py --forzar             # rebaja archivos ya existentes
"""

import argparse
import hashlib
import re
import sys
import time
from datetime import date
from pathlib import Path
from urllib.parse import urljoin

import requests
from bs4 import BeautifulSoup

BASE = "https://apps5.mineco.gob.pe/transparencia/Navegador/"
ANIO_CORTE = 2009  # primer año del clasificador funcional vigente

# Código del programa (antiguo) o grupo funcional (vigente) por nivel.
CODIGOS = {
    "primaria":        {"antiguo": "027", "vigente": "0104"},
    "secundaria":      {"antiguo": "028", "vigente": "0105"},
    # No se reparte entre niveles; se descarga aparte para decidir después.
    "infraestructura": {"antiguo": "061", "vigente": "0010"},
}

N_DEPARTAMENTOS = 25  # el MEF entrega Lima entera; ver 00_utils.R


class Navegador:
    """Sesión contra Consulta Amigable, un año a la vez."""

    def __init__(self, espera=1.5):
        self.s = requests.Session()
        self.s.headers["User-Agent"] = "Mozilla/5.0 (investigacion academica)"
        self.espera = espera
        self.accion = None
        self.campos = {}
        self.soup = None

    def _guardar(self, r):
        r.raise_for_status()
        self.soup = BeautifulSoup(r.text, "html.parser")
        form = self.soup.find("form")
        if form is not None:
            self.accion = urljoin(r.url, form.get("action"))
            self.campos = {i["name"]: i.get("value", "")
                           for i in self.soup.select("input[type=hidden]")
                           if i.get("name")}
        return r

    def abrir(self, anio):
        r = self.s.get(BASE + "Navegar.aspx",
                       params={"y": anio, "ap": "ActProy"}, timeout=90)
        return self._guardar(r)

    def filas(self):
        """Filas seleccionables de la tabla, como (texto, valor del radio)."""
        out = []
        for tr in self.soup.select("tr"):
            txt = tr.get_text(" ", strip=True)
            if re.match(r"^\d{2,4}:", txt):
                rad = tr.select_one("input[type=radio]")
                if rad is not None:
                    out.append((txt, rad.get("value")))
        return out

    def botones(self):
        """Nombres de los botones de dimensión disponibles ahora mismo."""
        return {i.get("name", "").replace("ctl00$CPH1$", "")
                for i in self.soup.select("input[type=submit]")}

    def paso(self, botones, codigo=None):
        """Selecciona una fila (opcional) y pulsa un botón, en un solo post.

        `botones` puede ser una lista de alternativas: entre 2009 y 2011 el
        portal todavía llama "Programas" y "Sub-Programas" a lo que desde
        2012 son "División Funcional" y "Grupo Funcional", aunque los
        códigos son los mismos. Se usa el primero que exista en la página.
        """
        if isinstance(botones, str):
            botones = [botones]
        disponibles = self.botones()
        for b in botones:
            if b in disponibles:
                boton = b
                break
        else:
            raise LookupError(
                f"ninguno de {botones} está en la página; hay {sorted(disponibles)}")

        datos = dict(self.campos)
        if codigo is not None:
            for txt, valor in self.filas():
                if re.match(r"^" + re.escape(codigo) + r":", txt):
                    datos["grp1"] = valor
                    break
            else:
                codigos = [t.split(":")[0] for t, _ in self.filas()]
                raise LookupError(
                    f"no aparece el código {codigo}; hay {codigos}")
        datos["ctl00$CPH1$" + boton] = "x"
        time.sleep(self.espera)
        return self._guardar(self.s.post(self.accion, data=datos, timeout=90))

    def exportar(self):
        datos = dict(self.campos)
        datos["__EVENTTARGET"] = "ctl00$CPH1$lbtnExportar"
        datos["__EVENTARGUMENT"] = ""
        time.sleep(self.espera)
        r = self.s.post(self.accion, data=datos, timeout=120)
        r.raise_for_status()
        return r.content


def descargar(nav, anio, nivel):
    """Recorre el árbol hasta la tabla por departamento y exporta."""
    nav.abrir(anio)
    nav.paso("BtnFuncion")

    if anio < ANIO_CORTE:
        codigo = CODIGOS[nivel]["antiguo"]
        nav.paso("BtnPrograma", "09")
        nav.paso("BtnDepartamentoMeta", codigo)
        ruta_filtros = f"Función 09 > Programa {codigo}"
    else:
        codigo = CODIGOS[nivel]["vigente"]
        nav.paso(["BtnDivFuncional", "BtnPrograma"], "22")
        nav.paso(["BtnGrupoFuncional", "BtnSubPrograma"], "047")
        nav.paso("BtnDepartamentoMeta", codigo)
        ruta_filtros = f"Función 22 > División 047 > Grupo {codigo}"

    n_filas = len(nav.filas())
    contenido = nav.exportar()
    return contenido, codigo, ruta_filtros, n_filas


def verificar(contenido, anio, codigo):
    """Comprueba que el archivo sea el que se pidió antes de guardarlo.

    Sin esto, un cambio en el portal produciría 78 archivos con el filtro
    equivocado y nadie se enteraría hasta la etapa de estimación.

    Devuelve (errores, avisos). Los errores impiden guardar; los avisos se
    registran y el archivo se guarda igual. La distinción importa: que un
    departamento no tenga una partida en un año es un dato, no un fallo, y
    descartarlo por eso sería inventar un hueco que el portal no tiene.
    """
    txt = contenido.decode("latin-1")
    errores, avisos = [], []

    if "o de Ejecuci" not in txt:
        errores.append("no declara el año de ejecución")
    if codigo not in txt:
        errores.append(f"no menciona el código {codigo}")

    codigos = set(re.findall(r">\s*(\d{2}):\s*[A-ZÁÉÍÓÚÑ]", txt))

    # El MEF abre una fila "00: SIN DESCRIPCION" con el gasto que no asigna
    # a ningún departamento. Aparece sobre todo en los años más antiguos.
    if "00" in codigos:
        codigos.discard("00")
        avisos.append("incluye gasto sin asignar a departamento (fila 00)")

    reales = len(codigos)
    if reales > N_DEPARTAMENTOS:
        errores.append(f"trae {reales} departamentos, más de los {N_DEPARTAMENTOS} "
                       "esperados")
    elif reales == 0:
        errores.append("no trae ninguna fila de departamento")
    elif reales < N_DEPARTAMENTOS:
        esperados = {f"{i:02d}" for i in range(1, 26)}
        faltan = sorted(esperados - codigos)
        avisos.append(f"sin ejecución en {reales} de {N_DEPARTAMENTOS} "
                      f"departamentos; faltan {','.join(faltan)}")

    return errores, avisos


def main():
    p = argparse.ArgumentParser(description=__doc__,
                                formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("--desde", type=int, default=2000)
    p.add_argument("--hasta", type=int, default=2025)
    p.add_argument("--salida", default=None,
                   help="por defecto 02_datos/crudos/ relativo a la raíz del proyecto")
    p.add_argument("--infraestructura", action="store_true",
                   help="descarga también la partida que no se reparte por nivel")
    p.add_argument("--forzar", action="store_true",
                   help="rebaja archivos que ya existen")
    p.add_argument("--espera", type=float, default=1.5,
                   help="segundos entre peticiones, para no golpear el portal")
    args = p.parse_args()

    raiz = Path(__file__).resolve().parents[2]
    destino = Path(args.salida) if args.salida else raiz / "02_datos" / "crudos"
    destino.mkdir(parents=True, exist_ok=True)

    niveles = ["primaria", "secundaria"]
    if args.infraestructura:
        niveles.append("infraestructura")

    nav = Navegador(espera=args.espera)
    hoy = date.today().isoformat()
    bitacora = []
    fallos = []
    observados = []
    n_ok = n_saltados = 0

    tareas = [(a, n) for a in range(args.desde, args.hasta + 1) for n in niveles]
    print(f"{len(tareas)} consultas: {args.desde}-{args.hasta}, "
          f"niveles {', '.join(niveles)}\n")

    for i, (anio, nivel) in enumerate(tareas, 1):
        nombre = f"mef_gasto_{nivel}_{anio}.xls"
        ruta = destino / nombre

        if ruta.exists() and not args.forzar:
            print(f"[{i:>3}/{len(tareas)}] {nombre:<38} ya existe, se salta")
            n_saltados += 1
            continue

        try:
            contenido, codigo, filtros, n_filas = descargar(nav, anio, nivel)
        except LookupError as e:
            print(f"[{i:>3}/{len(tareas)}] {nombre:<38} SIN DATO: {e}")
            fallos.append((nombre, str(e)))
            continue
        except requests.RequestException as e:
            print(f"[{i:>3}/{len(tareas)}] {nombre:<38} ERROR DE RED: {e}")
            fallos.append((nombre, f"red: {e}"))
            continue

        errores, avisos = verificar(contenido, anio, codigo)
        if errores:
            print(f"[{i:>3}/{len(tareas)}] {nombre:<38} NO CUADRA: "
                  f"{'; '.join(errores)}")
            fallos.append((nombre, "; ".join(errores)))
            continue

        ruta.write_bytes(contenido)
        sha = hashlib.sha256(contenido).hexdigest()[:12]
        nota = ("  <- " + "; ".join(avisos)) if avisos else ""
        print(f"[{i:>3}/{len(tareas)}] {nombre:<38} ok "
              f"({len(contenido):,} bytes, {n_filas} filas){nota}")
        bitacora.append(f"| `{nombre}` | {anio} | {nivel} | {hoy} | "
                        f"{filtros} | sha256:{sha} | {'; '.join(avisos) or '-'} |")
        n_ok += 1
        if avisos:
            observados.append((nombre, "; ".join(avisos)))

    print(f"\n{n_ok} descargados, {n_saltados} ya estaban, {len(fallos)} con problema")

    if bitacora:
        registro = destino / "FUENTES_mef_registro.md"
        cabecera = ("| Archivo | Año | Nivel | Fecha descarga | Filtros | Checksum "
                    "| Observaciones |\n|---|---|---|---|---|---|---|\n")
        previo = registro.read_text(encoding="utf-8") if registro.exists() else cabecera
        registro.write_text(previo + "\n".join(bitacora) + "\n", encoding="utf-8")
        print(f"Bitácora actualizada: {registro.name}")

    if observados:
        print(f"\nGuardados con observación ({len(observados)}), anotados en la bitácora:")
        for nombre, motivo in observados:
            print(f"  {nombre}: {motivo}")

    if fallos:
        print("\nNo se guardaron:")
        for nombre, motivo in fallos:
            print(f"  {nombre}: {motivo}")
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
