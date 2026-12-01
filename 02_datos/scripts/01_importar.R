# =====================================================================
# 01_importar.R
# Lee todo lo que haya en 02_datos/crudos/ sin transformarlo, y reporta
# la estructura de cada archivo.
#
# Este script no limpia nada a proposito. Su unico trabajo es dejar los
# crudos en memoria y decirnos que columnas trae cada portal, para poder
# escribir el mapeo de 02_limpiar.R sobre datos reales y no sobre
# suposiciones.
# =====================================================================

source(here::here("02_datos", "scripts", "00_utils.R"))

# ---------------------------------------------------------------------
# Lectores tolerantes: si un archivo esta corrupto o vacio, se reporta
# y se sigue, en vez de abortar toda la importacion.
# ---------------------------------------------------------------------

#' Los exports de Consulta Amigable llevan extension .xls pero son HTML.
#' readxl los rechaza, asi que hay que olfatear el contenido y no fiarse
#' de la extension.
es_html <- function(ruta) {
  cabecera <- tryCatch(readBin(ruta, "raw", n = 512),
                       error = function(e) raw(0))
  if (length(cabecera) < 8) return(FALSE)

  # Firmas binarias: xlsx es un ZIP (PK\003\004) y xls clasico es OLE2.
  # Si es cualquiera de las dos, no hay que mirar el texto.
  zip <- all(cabecera[1:4] == as.raw(c(0x50, 0x4B, 0x03, 0x04)))
  ole <- all(cabecera[1:8] == as.raw(c(0xD0, 0xCF, 0x11, 0xE0,
                                       0xA1, 0xB1, 0x1A, 0xE1)))
  if (zip || ole) return(FALSE)

  # Solo bytes ASCII imprimibles; asi tolower() no revienta con basura
  # multibyte de un binario que no reconocimos.
  legibles <- cabecera[cabecera >= as.raw(0x20) & cabecera <= as.raw(0x7E)]
  if (length(legibles) == 0) return(FALSE)
  txt <- tolower(rawToChar(legibles))
  grepl("<html|<table|<style|<!doctype|<meta", txt)
}

leer_html_seguro <- function(ruta) {
  tryCatch({
    doc    <- xml2::read_html(ruta, encoding = "UTF-8")
    tablas <- rvest::html_table(doc, fill = TRUE)
    # Se queda con las tablas que tienen forma de datos, no las de maquetado.
    tablas <- Filter(function(t) nrow(t) >= 5 && ncol(t) >= 3, tablas)
    if (length(tablas) == 0) {
      message("  ! ", basename(ruta), ": HTML sin tabla de datos.")
      return(NULL)
    }
    setNames(tablas, paste0("tabla", seq_along(tablas)))
  }, error = function(e) {
    message("  ! No se pudo leer como HTML ", basename(ruta), ": ",
            conditionMessage(e))
    NULL
  })
}

leer_excel_seguro <- function(ruta) {
  if (es_html(ruta)) return(leer_html_seguro(ruta))

  tryCatch({
    hojas <- readxl::excel_sheets(ruta)
    setNames(
      lapply(hojas, function(h) readxl::read_excel(ruta, sheet = h,
                                                   .name_repair = "minimal")),
      hojas
    )
  }, error = function(e) {
    message("  ! No se pudo leer ", basename(ruta), ": ", conditionMessage(e))
    NULL
  })
}

leer_csv_seguro <- function(ruta) {
  tryCatch({
    # Los portales peruanos alternan entre separador coma y punto y coma,
    # y entre UTF-8 y Latin-1. read_delim con guess resuelve la mayoria.
    readr::read_delim(ruta, delim = NULL, show_col_types = FALSE,
                      locale = readr::locale(encoding = "UTF-8"),
                      name_repair = "minimal")
  }, error = function(e) {
    tryCatch(
      readr::read_delim(ruta, delim = ";", show_col_types = FALSE,
                        locale = readr::locale(encoding = "latin1"),
                        name_repair = "minimal"),
      error = function(e2) {
        message("  ! No se pudo leer ", basename(ruta), ": ", conditionMessage(e2))
        NULL
      }
    )
  })
}

leer_archivo <- function(ruta) {
  ext <- tolower(tools::file_ext(ruta))
  if (ext %in% c("xlsx", "xls")) leer_excel_seguro(ruta)
  else if (ext %in% c("csv", "txt")) list(unico = leer_csv_seguro(ruta))
  else NULL
}

# ---------------------------------------------------------------------
# Descubrimiento
# ---------------------------------------------------------------------
archivos <- list.files(RUTAS$crudos,
                       pattern = "\\.(xlsx|xls|csv|txt)$",
                       full.names = TRUE, ignore.case = TRUE)

if (length(archivos) == 0) {
  stop("No hay archivos en 02_datos/crudos/.\n",
       "Sigue 02_datos/crudos/GUIA_DESCARGA.md antes de correr este script.",
       call. = FALSE)
}

message("\nArchivos encontrados: ", length(archivos), "\n")

CRUDOS <- list()

for (ruta in archivos) {
  nombre <- tools::file_path_sans_ext(basename(ruta))
  message("--- ", basename(ruta))
  contenido <- leer_archivo(ruta)
  if (is.null(contenido)) next

  CRUDOS[[nombre]] <- contenido

  for (h in names(contenido)) {
    d <- contenido[[h]]
    if (is.null(d)) next
    message("    hoja '", h, "': ", nrow(d), " filas x ", ncol(d), " columnas")
    message("      columnas: ",
            paste(utils::head(names(d), 12), collapse = " | "),
            if (ncol(d) > 12) " ..." else "")
  }
}

# ---------------------------------------------------------------------
# Persistencia
# ---------------------------------------------------------------------
saveRDS(CRUDOS, file.path(RUTAS$procesados, "crudos_raw.rds"))

message("\nGuardado: 02_datos/procesados/crudos_raw.rds")
message("Objetos importados: ", length(CRUDOS))
message("\nSiguiente paso: revisar el listado de columnas de arriba y ajustar",
        "\nlos mapeos marcados con [CONFIRMAR] en 02_limpiar.R.")
