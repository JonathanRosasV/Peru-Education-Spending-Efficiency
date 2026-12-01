"""
descargar_escale.py
Descarga los indicadores educativos de ESCALE (modulo Tendencias) para el
panel del estudio.

Por que este modulo y no Magnitudes: Magnitudes solo llega hasta 2008, y el
panel empieza en 2000. Tendencias cubre 1998-2025 repartido en dos series,
cada una con su propio portlet y su propio formato de archivo:

  serie          anios        portlet                  formato
  ------------------------------------------------------------------
  historica      1998-2015    tendencias-portlet       .xls legado (OLE2)
  vigente        2016-2025    tendencias-2016-portlet  .xlsx (zip)

Cada indicador tiene un idCuadro y se baja de
  /<portlet>/servlet/tendencias/archivo?idCuadro=N&tipo=excel

Cada archivo trae el indicador por anio en columnas y, en bloques sucesivos,
los cortes por sexo, area, lengua materna, pobreza y REGION. El corte por
region tiene 26 unidades, con Lima Metropolitana y Lima Provincias
separadas: hay que colapsarlas a Lima con colapsar_lima() de 00_utils.R
para cuadrar con las 25 unidades del MEF.

Los archivos incluyen ademas el ERROR MUESTRAL de cada estimacion, porque
la mayoria de estos indicadores provienen de la ENAHO y no de un censo.

Uso:
    python descargar_escale.py                 # todo lo configurado
    python descargar_escale.py --listar        # solo lista lo disponible
    python descargar_escale.py --forzar
"""

import argparse
import hashlib
import re
import sys
import time
import unicodedata
import warnings
from datetime import date
from pathlib import Path
from urllib.parse import urlparse, parse_qs

import requests
from bs4 import BeautifulSoup

warnings.filterwarnings("ignore")

BASE = "https://escale.minedu.gob.pe"

SERIES = {
    "1998_2015": {"pagina": "/ueetendencias20002015", "portlet": "tendencias-portlet"},
    "2016_2025": {"pagina": "/ueetendencias2016", "portlet": "tendencias-2016-portlet"},
}

# Que bajar. La clave es el nombre del archivo; el valor es el patron con
# que se reconoce el indicador en el listado de ESCALE.
#
# Se usa regex sobre el texto normalizado (sin tildes, en minusculas) porque
# ESCALE escribe el mismo indicador con y sin tilde entre una serie y otra
# ("Distribucion" y "Distribuciòn" conviven en el listado historico).
INDICADORES = {
    # --- Productos del modelo -------------------------------------
    "tna_primaria":       r"^tasa neta de asistencia, educacion primaria",
    "tna_secundaria":     r"^tasa neta de asistencia, educacion secundaria",
    "tco_primaria":       r"^tasa de conclusion, primaria, grupo de edades 12-14",
    "tco_secundaria":     r"^tasa de conclusion, secundaria, grupo de edades 17-19",
    # Las dos series redactan distinto el mismo indicador. En la vigente es
    # "del segundo grado de primaria"; en la historica, "del grado (% de
    # alumnos de 2º grado de primaria participantes...)". Se aceptan ambas,
    # cuidando de no capturar el de cuarto grado.
    "apre_primaria":      r"alumnos que logran los aprendizajes.*(segundo grado de primaria|2. grado de primaria)",
    "apre_secundaria":    r"alumnos que logran los aprendizajes.*(segundo grado de secundaria|2. grado de secundaria)",

    # --- Insumos ---------------------------------------------------
    # vigente: "Ratio de alumnos por docente"; historica: "Numero de alumnos
    # por docente".
    "alum_docente_primaria":   r"^(ratio|numero) de alumnos por docente, primaria",
    "alum_docente_secundaria": r"^(ratio|numero) de alumnos por docente, secundaria",

    # --- Componentes del indice de infraestructura -----------------
    # Ojo: estos dos son por LOCAL escolar, no por nivel educativo, porque
    # un mismo local puede albergar varios niveles. Entran replicados en
    # ambos niveles, como los demas indicadores que no dependen del nivel.
    # Estos dos se discontinuaron despues de 2015: no existen en la serie
    # vigente. Se bajan igual, pero NO pueden entrar al indice sintetico,
    # porque un indice con componentes distintos antes y despues de 2016 no
    # es comparable en el tiempo y el Malmquist lo leeria como cambio
    # tecnologico. Quedan para caracterizar el subperiodo antiguo.
    "locales_buen_estado":  r"^locales publicos en buen estado",
    "locales_servicios":    r"^locales publicos con los tres servicios basicos",
    # Estos dos si estan en ambas series, asi que son los que sirven para
    # el indice junto con internet y alum_pc.
    "locales_pizarras":     r"^locales publicos con suficientes pizarras",
    "locales_carpetas":     r"^locales publicos con suficientes carpetas",
    "internet_primaria":    r"acceso a internet, primaria",
    "internet_secundaria":  r"acceso a internet, secundaria",
    # vigente: "Ratio alumnos por computadora"; historica: "Relacion
    # alumnos-computadoras".
    "alum_pc_primaria":     r"^(ratio alumnos por computadora|relacion alumnos-computadoras), primaria",
    "alum_pc_secundaria":   r"^(ratio alumnos por computadora|relacion alumnos-computadoras), secundaria",

    # --- Factores no discrecionales --------------------------------
    "doc_titulados_primaria":   r"^profesores titulados, primaria",
    "doc_titulados_secundaria": r"^profesores titulados, secundaria",
    "analfabetismo":            r"^tasa de analfabetismo \(% del grupo de edades 15 a mas",
    "desnutricion":             r"^tasa de desnutricion cronica infantil",

    # --- Robustez y contraste --------------------------------------
    "tnm_primaria":         r"^tasa neta de matricula, educacion primaria",
    "tnm_secundaria":       r"^tasa neta de matricula, educacion secundaria",
    # ESCALE publica su propio gasto por alumno. No se usa como insumo, pero
    # sirve para contrastar el que se construye desde el MEF: si difieren
    # mucho, algo esta mal en el numerador o en el denominador.
    "gasto_alumno_escale_primaria":   r"^gasto publico en educacion por alumno, primaria",
    "gasto_alumno_escale_secundaria": r"^gasto publico en educacion por alumno, secundaria",
}


def normalizar(txt):
    txt = unicodedata.normalize("NFKD", txt)
    txt = "".join(c for c in txt if not unicodedata.combining(c))
    return re.sub(r"\s+", " ", txt).strip().lower()


def catalogo(sesion, serie):
    """Devuelve {idCuadro: nombre} de una serie."""
    r = sesion.get(BASE + SERIES[serie]["pagina"], timeout=90)
    r.raise_for_status()
    soup = BeautifulSoup(r.text, "html.parser")
    out = {}
    for a in soup.select("a[href]"):
        q = parse_qs(urlparse(a["href"]).query)
        for k, v in q.items():
            if k.endswith("idCuadro"):
                nombre = a.get_text(" ", strip=True)
                if nombre:
                    out[v[0]] = nombre
    return out


def bajar(sesion, serie, id_cuadro):
    url = f"{BASE}/{SERIES[serie]['portlet']}/servlet/tendencias/archivo"
    r = sesion.get(url, params={"idCuadro": id_cuadro, "tipo": "excel"}, timeout=120)
    r.raise_for_status()
    return r.content


def extension(contenido):
    """ESCALE mezcla formatos: la serie vigente entrega xlsx y la historica
    xls legado. Se nombra el archivo segun lo que realmente es, no segun lo
    que dice el Content-Disposition, para que readxl no se confunda."""
    if contenido[:4] == b"PK\x03\x04":
        return ".xlsx"
    if contenido[:8] == bytes([0xD0, 0xCF, 0x11, 0xE0, 0xA1, 0xB1, 0x1A, 0xE1]):
        return ".xls"
    return ".desconocido"


def main():
    p = argparse.ArgumentParser(description=__doc__,
                                formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("--salida", default=None)
    p.add_argument("--listar", action="store_true",
                   help="muestra el catalogo completo y sale, sin descargar")
    p.add_argument("--forzar", action="store_true")
    p.add_argument("--espera", type=float, default=1.0)
    args = p.parse_args()

    raiz = Path(__file__).resolve().parents[2]
    destino = Path(args.salida) if args.salida else raiz / "02_datos" / "crudos"
    destino.mkdir(parents=True, exist_ok=True)

    s = requests.Session()
    s.headers["User-Agent"] = "Mozilla/5.0 (investigacion academica)"
    s.verify = False

    catalogos = {}
    for serie in SERIES:
        catalogos[serie] = catalogo(s, serie)
        print(f"catalogo {serie}: {len(catalogos[serie])} indicadores")

    if args.listar:
        for serie, cat in catalogos.items():
            print(f"\n===== {serie} =====")
            for k, v in sorted(cat.items(), key=lambda x: x[1]):
                print(f"  {k:>5}  {v[:95]}")
        return 0

    hoy = date.today().isoformat()
    bitacora, faltantes = [], []
    n_ok = n_saltados = 0

    for clave, patron in INDICADORES.items():
        rx = re.compile(patron)
        for serie, cat in catalogos.items():
            coincidencias = [(k, v) for k, v in cat.items() if rx.search(normalizar(v))]

            if not coincidencias:
                faltantes.append((clave, serie))
                print(f"  [falta] {clave:<32} {serie}: sin coincidencia")
                continue
            if len(coincidencias) > 1:
                # Ambiguo: mejor avisar que elegir a ciegas.
                print(f"  [ojo]   {clave:<32} {serie}: {len(coincidencias)} "
                      f"coincidencias, se toma la primera")
                for k, v in coincidencias[:3]:
                    print(f"            {k}: {v[:80]}")

            id_cuadro, nombre = coincidencias[0]
            base_nombre = f"escale_{clave}_{serie}"

            ya = list(destino.glob(base_nombre + ".*"))
            if ya and not args.forzar:
                print(f"  [ya]    {base_nombre} existe")
                n_saltados += 1
                continue

            time.sleep(args.espera)
            try:
                contenido = bajar(s, serie, id_cuadro)
            except requests.RequestException as e:
                print(f"  [error] {base_nombre}: {e}")
                faltantes.append((clave, serie))
                continue

            ext = extension(contenido)
            if ext == ".desconocido" or len(contenido) < 2000:
                print(f"  [error] {base_nombre}: respuesta no reconocida "
                      f"({len(contenido)} bytes)")
                faltantes.append((clave, serie))
                continue

            ruta = destino / (base_nombre + ext)
            ruta.write_bytes(contenido)
            sha = hashlib.sha256(contenido).hexdigest()[:12]
            print(f"  [ok]    {ruta.name:<46} {len(contenido):>8,} bytes")
            bitacora.append(f"| `{ruta.name}` | {nombre[:70]} | {serie} | "
                            f"idCuadro {id_cuadro} | {hoy} | sha256:{sha} |")
            n_ok += 1

    print(f"\n{n_ok} descargados, {n_saltados} ya estaban, "
          f"{len(faltantes)} sin resolver")

    if bitacora:
        registro = destino / "FUENTES_escale_registro.md"
        cabecera = ("| Archivo | Indicador | Serie | idCuadro | Fecha descarga "
                    "| Checksum |\n|---|---|---|---|---|---|\n")
        previo = registro.read_text(encoding="utf-8") if registro.exists() else cabecera
        registro.write_text(previo + "\n".join(bitacora) + "\n", encoding="utf-8")
        print(f"Bitacora: {registro.name}")

    if faltantes:
        print("\nSin resolver (revisar el patron con --listar):")
        for clave, serie in faltantes:
            print(f"  {clave} [{serie}]")
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
