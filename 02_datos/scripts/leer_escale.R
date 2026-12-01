# =====================================================================
# leer_escale.R
# Lector de los archivos de indicadores de ESCALE (modulo Tendencias).
# Lo carga 02_limpiar.R; no se ejecuta solo.
#
# Estructura de cada archivo (verificada el 2026-08-02):
#   - Los rotulos NO estan en la columna A sino en la B.
#   - Una fila de encabezado con los anios, uno por columna.
#   - Debajo, varios bloques uno tras otro: total nacional, sexo, area,
#     lengua materna, nivel de pobreza y REGION.
#   - Y despues TODO otra vez, pero con el ERROR MUESTRAL de cada
#     estimacion, porque la mayoria de estos indicadores salen de la
#     ENAHO y no de un censo.
#
# De ahi que no baste con buscar los nombres de departamento: aparecen
# dos veces y la segunda vez son errores, no valores. Se toma el primer
# bloque como indicador y el segundo, si existe, como error muestral.
# =====================================================================

#' Extrae el anio de una celda que puede venir como numero o como texto.
#'
#' Los archivos de aprendizajes escriben el anio con llamada al pie,
#' "2016 1/", asi que convertir a numerico devuelve NA y la fila de
#' anios queda sin detectar. Se extrae con expresion regular.
.anio_de <- function(x) {
  x <- as.character(x)
  extraido <- stringr::str_extract(stringr::str_squish(x),
                                   "^(19|20)\\d{2}")
  a <- suppressWarnings(as.integer(extraido))
  ifelse(!is.na(a) & a >= 1995 & a <= 2030, a, NA_integer_)
}

#' Ubica la fila de anios: la que tiene mas celdas que parecen un anio.
.fila_anios <- function(d) {
  puntajes <- vapply(seq_len(nrow(d)), function(i) {
    sum(!is.na(.anio_de(unlist(d[i, ]))))
  }, integer(1))
  if (max(puntajes) < 3) return(NA_integer_)
  which.max(puntajes)
}

#' Detecta un encabezado cruzado del tipo area x anio.
#'
#' En los archivos de aprendizajes la fila anterior a la de anios trae
#' "Lectura" y "Matematica" alternados, de modo que cada columna es una
#' combinacion de area y anio. Devuelve NULL si no hay tal fila.
.fila_areas <- function(d, i_anios, cols) {
  if (i_anios < 2) return(NULL)
  arriba <- stringr::str_squish(as.character(unlist(d[i_anios - 1, ])))
  candidatas <- arriba[cols]
  # Un encabezado de area tiene texto repetido y pocas categorias.
  validas <- candidatas[!is.na(candidatas) & candidatas != ""]
  if (length(validas) < length(cols) * 0.8) return(NULL)
  if (dplyr::n_distinct(validas) > 4) return(NULL)
  candidatas
}

#' Columna donde viven los rotulos: la que trae mas texto no numerico.
.columna_rotulos <- function(d) {
  puntajes <- vapply(seq_along(d), function(j) {
    v <- as.character(d[[j]])
    sum(!is.na(v) & is.na(suppressWarnings(as.numeric(v))) & nchar(v) > 2)
  }, integer(1))
  which.max(puntajes)
}

#' Parte las filas de departamento en bloques consecutivos.
#' Dos filas pertenecen al mismo bloque si no hay un salto grande entre
#' ellas; el salto marca el corte entre el indicador y el error muestral.
.partir_bloques <- function(filas) {
  if (length(filas) == 0) return(list())
  corte <- c(0, which(diff(filas) > 5))
  split(filas, cumsum(seq_along(filas) %in% (corte + 1)))
}

#' Lee un archivo de ESCALE y devuelve formato largo.
#'
#' @return tibble con cod_dep, departamento, anio, valor, bloque.
#'   `bloque` vale "indicador" o "error_muestral".
leer_indicador_escale <- function(ruta) {
  d <- suppressMessages(readxl::read_excel(
    ruta, sheet = 1, col_names = FALSE, .name_repair = "minimal"))
  if (nrow(d) == 0 || ncol(d) < 3) return(NULL)

  i_anios <- .fila_anios(d)
  if (is.na(i_anios)) {
    message("  ! ", basename(ruta), ": no se ubico la fila de anios.")
    return(NULL)
  }

  anios <- .anio_de(unlist(d[i_anios, ]))
  cols_anio <- which(!is.na(anios))
  names(cols_anio) <- anios[cols_anio]

  # Encabezado cruzado area x anio (archivos de aprendizajes)
  areas <- .fila_areas(d, i_anios, cols_anio)

  j_rot <- .columna_rotulos(d)
  rotulos <- as.character(d[[j_rot]])

  # Se limpian las llamadas al pie: "Lima Metropolitana 1/" -> "Lima
  # Metropolitana". Sin esto ninguna de las dos mitades de Lima cruza.
  limpio <- stringr::str_squish(stringr::str_remove(
    normalizar_texto(rotulos), "\\s*\\d+\\s*$"))

  referencia <- setNames(
    c(DEPARTAMENTOS_FUENTE$departamento),
    normalizar_texto(DEPARTAMENTOS_FUENTE$departamento))

  filas_dep <- which(limpio %in% names(referencia))
  bloques <- .partir_bloques(filas_dep)

  if (length(bloques) == 0) {
    message("  ! ", basename(ruta), ": sin bloque regional.")
    return(NULL)
  }

  etiquetas <- c("indicador", "error_muestral")

  purrr::imap_dfr(bloques, function(filas, k) {
    idx <- as.integer(k)
    if (idx > length(etiquetas)) return(NULL)   # bloques extra: se ignoran
    purrr::map_dfr(filas, function(i) {
      dep <- unname(referencia[limpio[i]])
      tibble::tibble(
        departamento = dep,
        anio  = as.integer(names(cols_anio)),
        area  = if (is.null(areas)) NA_character_ else areas,
        valor = suppressWarnings(as.numeric(as.character(
          unlist(d[i, cols_anio])))),
        bloque = etiquetas[idx]
      )
    })
  }) |>
    left_join(DEPARTAMENTOS_FUENTE, by = "departamento") |>
    select(cod_dep, departamento, anio, area, valor, bloque)
}

#' Lee todos los archivos de un indicador (las dos series) y los une.
#'
#' Las series historica y vigente no se solapan (1998-2015 y 2016-2025),
#' asi que basta apilarlas; si algun dia se solaparan, se avisa.
leer_indicador_completo <- function(clave, carpeta = RUTAS$crudos) {
  archivos <- list.files(carpeta, full.names = TRUE,
                         pattern = paste0("^escale_", clave, "_.*\\.(xls|xlsx)$"))
  if (length(archivos) == 0) return(NULL)

  piezas <- purrr::map(archivos, leer_indicador_escale)
  piezas <- piezas[!vapply(piezas, is.null, logical(1))]
  if (length(piezas) == 0) return(NULL)

  juntos <- dplyr::bind_rows(piezas)

  duplicados <- juntos |>
    filter(bloque == "indicador", !is.na(valor)) |>
    count(cod_dep, anio, area) |>
    filter(n > 1)
  if (nrow(duplicados) > 0) {
    message("  [aviso] ", clave, ": ", nrow(duplicados),
            " combinaciones aparecen en ambas series; se promedian.")
  }

  juntos
}
