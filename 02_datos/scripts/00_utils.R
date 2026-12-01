# =====================================================================
# 00_utils.R
# Utilidades compartidas: rutas, departamentos canonicos, validaciones.
# No se ejecuta solo; lo cargan los scripts 01 a 03.
# =====================================================================

suppressPackageStartupMessages({
  library(here)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(readr)
  library(readxl)
})

# ---------------------------------------------------------------------
# Rutas del proyecto. `here()` ancla en la raiz, asi que los scripts
# corren igual desde RStudio, desde Rscript o desde otra maquina.
# ---------------------------------------------------------------------
RUTAS <- list(
  crudos     = here("02_datos", "crudos"),
  procesados = here("02_datos", "procesados"),
  scripts    = here("02_datos", "scripts"),
  figuras    = here("03_analisis", "figuras"),
  tablas     = here("03_analisis", "tablas")
)

invisible(lapply(RUTAS, dir.create, recursive = TRUE, showWarnings = FALSE))

# ---------------------------------------------------------------------
# Las 25 unidades de decision del DEA, con el ubigeo de dos digitos del
# INEI.
#
# Por que 25 y no 26 (decision de 2026-08-02, verificada en el portal):
# Consulta Amigable del MEF entrega el gasto por Departamento (Meta) en
# 25 unidades, con "15: LIMA" entera, y su geografia por meta no baja a
# provincia. ESCALE en cambio separa Lima Metropolitana de Lima
# Provincias. Como el numerador del gasto por alumno no se puede partir,
# la unidad comun es Lima entera.
#
# Se descarto repartir el gasto de Lima por participacion de matricula:
# eso igualaria por construccion el gasto por alumno de las dos mitades,
# que es justamente la variacion que el modelo deberia medir. Agregar los
# productos es menos danino que imputar el insumo principal.
# ---------------------------------------------------------------------
DEPARTAMENTOS <- tibble::tribble(
  ~cod_dep, ~departamento,
  "01",     "Amazonas",
  "02",     "Ancash",
  "03",     "Apurimac",
  "04",     "Arequipa",
  "05",     "Ayacucho",
  "06",     "Cajamarca",
  "07",     "Callao",
  "08",     "Cusco",
  "09",     "Huancavelica",
  "10",     "Huanuco",
  "11",     "Ica",
  "12",     "Junin",
  "13",     "La Libertad",
  "14",     "Lambayeque",
  "15",     "Lima",
  "16",     "Loreto",
  "17",     "Madre de Dios",
  "18",     "Moquegua",
  "19",     "Pasco",
  "20",     "Piura",
  "21",     "Puno",
  "22",     "San Martin",
  "23",     "Tacna",
  "24",     "Tumbes",
  "25",     "Ucayali"
)

stopifnot(nrow(DEPARTAMENTOS) == 25)

# ---------------------------------------------------------------------
# Nombres que las fuentes SI pueden traer. ESCALE reporta las dos mitades
# de Lima por separado, asi que hay que reconocerlas para poder sumarlas
# despues; si se mapearan a "Lima" de una vez, llegarian dos filas
# identicas al panel y el consolidador las promediaria, que es incorrecto
# tanto para conteos como para razones.
# ---------------------------------------------------------------------
# El MEF ya entrega "15: LIMA" entera, asi que las tres formas conviven:
# las dos mitades llegan de ESCALE y el entero llega del MEF.
SUBUNIDADES_LIMA <- c("Lima Metropolitana", "Lima Provincias")

DEPARTAMENTOS_FUENTE <- dplyr::bind_rows(
  DEPARTAMENTOS,
  tibble::tibble(cod_dep = c("15A", "15B"), departamento = SUBUNIDADES_LIMA)
)

# ---------------------------------------------------------------------
# normalizar_texto(): minusculas, sin tildes, sin puntuacion, sin
# espacios repetidos. Es la base para cruzar nombres entre portales,
# que escriben "Ancash", "Áncash", "ANCASH" y "ANCASH " indistintamente.
# ---------------------------------------------------------------------
normalizar_texto <- function(x) {
  x |>
    as.character() |>
    stringr::str_replace_all("[À-Åà-å]", "a") |>
    stringr::str_replace_all("[È-Ëè-ë]", "e") |>
    stringr::str_replace_all("[Ì-Ïì-ï]", "i") |>
    stringr::str_replace_all("[Ò-Öò-ö]", "o") |>
    stringr::str_replace_all("[Ù-Üù-ü]", "u") |>
    stringr::str_replace_all("[Ññ]", "n") |>
    tolower() |>
    stringr::str_replace_all("[^a-z0-9 ]", " ") |>
    stringr::str_squish()
}

# ---------------------------------------------------------------------
# Variantes observadas en los portales. Ampliar esta lista conforme
# aparezcan formas nuevas; el validador avisa cuando algo no cruza.
# ---------------------------------------------------------------------
ALIAS_DEP <- c(
  "prov const del callao"        = "Callao",
  "provincia constitucional del callao" = "Callao",
  "callao"                       = "Callao",
  "lima"                         = "Lima",
  "departamento de lima"         = "Lima",
  "lima metropolitana"           = "Lima Metropolitana",
  "municipalidad metropolitana de lima" = "Lima Metropolitana",
  "lima provincias"              = "Lima Provincias",
  "lima region"                  = "Lima Provincias",
  "region lima"                  = "Lima Provincias",
  "madre de dios"                = "Madre de Dios",
  "la libertad"                  = "La Libertad",
  "san martin"                   = "San Martin"
)

#' Lleva cualquier grafia de departamento a un nombre reconocido, que
#' puede ser una de las 25 unidades o una de las dos mitades de Lima.
#' Devuelve NA cuando no reconoce el nombre, para que el validador lo
#' reporte en vez de dejarlo pasar en silencio.
canonizar_departamento <- function(x) {
  clave <- normalizar_texto(x)
  base  <- setNames(DEPARTAMENTOS_FUENTE$departamento,
                    normalizar_texto(DEPARTAMENTOS_FUENTE$departamento))
  mapa  <- c(base, ALIAS_DEP)
  unname(mapa[clave])
}

#' Adjunta cod_dep y departamento reconocido. Aborta si algo no cruza.
adjuntar_departamento <- function(df, col) {
  col <- rlang::ensym(col)
  fuera <- df |>
    mutate(.canon = canonizar_departamento(!!col)) |>
    filter(is.na(.canon)) |>
    distinct(!!col) |>
    pull()

  if (length(fuera) > 0) {
    stop("Nombres de departamento no reconocidos:\n  ",
         paste(unique(fuera), collapse = "\n  "),
         "\nAgregalos a ALIAS_DEP en 00_utils.R", call. = FALSE)
  }

  df |>
    mutate(departamento = canonizar_departamento(!!col)) |>
    left_join(DEPARTAMENTOS_FUENTE, by = "departamento")
}

# ---------------------------------------------------------------------
# Colapso de Lima Metropolitana + Lima Provincias en un solo Lima.
#
# La regla depende de que mide la variable, y equivocarla sesga:
#   - conteos (matricula, docentes, gasto): se SUMAN.
#   - tasas y porcentajes: media PONDERADA por matricula publica del
#     nivel y el anio. Para las tasas de base poblacional (tna, tco) esto
#     es una aproximacion, porque el denominador correcto es la poblacion
#     en edad normativa y no la matricula; queda declarado como tal.
#   - razones tipo alumnos por docente: NO se pueden promediar. La
#     agregacion correcta es (M1+M2)/(D1+D2), asi que se reconstruyen a
#     partir de sus componentes despues del colapso. Si el componente no
#     esta descargado, se avisa y se devuelve NA en vez de inventar.
# ---------------------------------------------------------------------
VARIABLES_SUMA <- c("matricula", "docentes", "locales", "computadoras",
                    "poblacion", "instituciones")

VARIABLES_RECONSTRUIR <- c("alum_docente", "alum_pc")

#' Colapsa las dos mitades de Lima. Espera formato largo con columnas
#' cod_dep, departamento, nivel, anio, variable, valor, fuente.
colapsar_lima <- function(df) {
  partes <- df |> filter(departamento %in% SUBUNIDADES_LIMA)
  if (nrow(partes) == 0) {
    message("  Colapso de Lima: no hay mitades que combinar.")
    return(df)
  }

  resto <- df |> filter(!departamento %in% SUBUNIDADES_LIMA)

  pesos <- partes |>
    filter(variable == "matricula", !is.na(valor)) |>
    select(departamento, nivel, anio, peso = valor)

  if (nrow(pesos) == 0) {
    warning("Colapso de Lima sin matricula para ponderar; las tasas se ",
            "promedian sin peso.", call. = FALSE)
  }

  reconstruir <- intersect(VARIABLES_RECONSTRUIR, unique(partes$variable))
  if (length(reconstruir) > 0) {
    message("  [aviso] Estas razones no se pueden agregar promediando y ",
            "quedan NA en Lima: ", paste(reconstruir, collapse = ", "),
            ".\n          Derivalas de sus componentes en 03_construir_panel.R.")
  }

  combinado <- partes |>
    left_join(pesos, by = c("departamento", "nivel", "anio")) |>
    group_by(nivel, anio, variable) |>
    summarise(
      n_mitades = sum(!is.na(valor)),
      valor = dplyr::case_when(
        variable[1] %in% VARIABLES_RECONSTRUIR ~ NA_real_,
        # Falta una de las dos mitades: sumar seria subestimar y
        # promediar seria fingir cobertura completa.
        sum(!is.na(valor)) < 2                 ~ NA_real_,
        # gasto_alumno_* es una razon: NO se suma (error corregido 2026-11-24;
        # antes duplicaba el gasto por alumno de Lima). Cae en la media ponderada.
        (variable[1] %in% VARIABLES_SUMA |
          stringr::str_starts(variable[1], "gasto_")) &
          !stringr::str_starts(variable[1], "gasto_alumno") ~ sum(valor, na.rm = TRUE),
        all(is.na(peso))                       ~ mean(valor, na.rm = TRUE),
        TRUE ~ stats::weighted.mean(valor, w = peso, na.rm = TRUE)
      ),
      fuente = paste(unique(fuente), collapse = "+"),
      .groups = "drop"
    ) |>
    select(-n_mitades) |>
    mutate(cod_dep = "15", departamento = "Lima") |>
    select(cod_dep, departamento, nivel, anio, variable, valor, fuente)

  incompletas <- combinado |> filter(is.na(valor),
                                     !variable %in% VARIABLES_RECONSTRUIR)
  if (nrow(incompletas) > 0) {
    message("  [aviso] ", nrow(incompletas), " combinaciones de Lima quedan NA ",
            "(falta una de las dos mitades, o falta su ponderador).")
  }

  message("  Colapso de Lima: ", nrow(partes), " filas de las dos mitades -> ",
          nrow(combinado), " filas de Lima.")

  bind_rows(resto, combinado)
}

# ---------------------------------------------------------------------
# Rejilla completa esperada: 25 unidades x 2 niveles x 26 anios.
# Sirve como referencia para detectar huecos.
#
# El periodo es 2001-2025 (decision de 2026-08-02, revisada tras medir
# la cobertura real de ESCALE).
#
# Empieza en 2001 y no en 2000 porque los productos del modelo no llegan
# mas atras: la tasa neta de asistencia y la tasa de conclusion arrancan
# en 2001 en la serie historica de ESCALE. El gasto del MEF si existe
# para 2000, y de hecho esta descargado, pero sin productos ese anio la
# frontera no es estimable.
#
# El informe de validacion de 03_construir_panel.R reporta hasta donde
# llega cada variable; no se rellena nada a mano.
# ---------------------------------------------------------------------
ANIOS   <- 2001:2025
NIVELES <- c("primaria", "secundaria")

REJILLA <- tidyr::expand_grid(
  cod_dep = DEPARTAMENTOS$cod_dep,
  nivel   = NIVELES,
  anio    = ANIOS
) |>
  left_join(DEPARTAMENTOS, by = "cod_dep")

# ---------------------------------------------------------------------
# Validadores. Reportan y devuelven el data frame, para encadenarlos.
# ---------------------------------------------------------------------

#' Avisa si hay filas duplicadas en las llaves del panel.
validar_duplicados <- function(df, llaves = c("cod_dep", "nivel", "anio", "variable")) {
  llaves <- intersect(llaves, names(df))
  dup <- df |> count(across(all_of(llaves))) |> filter(n > 1)
  if (nrow(dup) > 0) {
    warning("Hay ", nrow(dup), " combinaciones duplicadas. Primeras 10:", call. = FALSE)
    print(utils::head(dup, 10))
  } else {
    message("  Duplicados: ninguno.")
  }
  invisible(df)
}

#' Reporta que combinaciones de la rejilla faltan, por variable.
validar_cobertura <- function(df) {
  resumen <- df |>
    group_by(variable) |>
    summarise(
      n_obs      = sum(!is.na(valor)),
      n_esperado = nrow(REJILLA),
      anio_min   = suppressWarnings(min(anio[!is.na(valor)])),
      anio_max   = suppressWarnings(max(anio[!is.na(valor)])),
      deps       = n_distinct(cod_dep[!is.na(valor)]),
      .groups    = "drop"
    ) |>
    mutate(cobertura = round(100 * n_obs / n_esperado, 1)) |>
    arrange(cobertura)

  message("  Cobertura por variable:")
  print(as.data.frame(resumen), row.names = FALSE)
  invisible(df)
}

#' Verifica que ningun valor sea negativo donde no tiene sentido.
validar_rangos <- function(df) {
  porcentajes <- c("tna", "tnm", "tco", "apre_mat", "apre_lec",
                   "doc_titulados", "rural", "internet",
                   "locales_buen_estado", "locales_servicios",
                   "pobreza", "desnutricion", "analfabetismo", "trabajo_infantil")

  malos <- df |>
    filter(variable %in% porcentajes, !is.na(valor), valor < 0 | valor > 100)

  if (nrow(malos) > 0) {
    warning("Hay ", nrow(malos), " valores fuera de [0, 100] en variables de porcentaje.",
            call. = FALSE)
    print(utils::head(malos, 10))
  } else {
    message("  Rangos de porcentajes: correctos.")
  }

  negativos <- df |> filter(!is.na(valor), valor < 0, !variable %in% porcentajes)
  if (nrow(negativos) > 0) {
    warning("Hay ", nrow(negativos), " valores negativos inesperados.", call. = FALSE)
  }
  invisible(df)
}

#' Comprueba que los archivos crudos esperados existan; lista los que faltan.
exigir_archivos <- function(nombres) {
  rutas  <- file.path(RUTAS$crudos, nombres)
  faltan <- nombres[!file.exists(rutas)]
  if (length(faltan) > 0) {
    stop("Faltan archivos en 02_datos/crudos/:\n  ",
         paste(faltan, collapse = "\n  "),
         "\nVer 02_datos/crudos/GUIA_DESCARGA.md", call. = FALSE)
  }
  invisible(rutas)
}

message("00_utils.R cargado. ", nrow(DEPARTAMENTOS), " departamentos, ",
        length(ANIOS), " anios, ", length(NIVELES), " niveles. ",
        "Rejilla completa = ", nrow(REJILLA), " filas por variable.")
