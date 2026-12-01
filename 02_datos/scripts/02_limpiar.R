# =====================================================================
# 02_limpiar.R
# Lleva cada fuente cruda al formato largo comun:
#   cod_dep | departamento | nivel | anio | variable | valor | fuente
#
# Los bloques marcados con [CONFIRMAR] dependen de como venga cada
# archivo. Correr antes 01_importar.R, mirar el listado de columnas que
# imprime, y ajustar solo esas lineas.
# =====================================================================

source(here::here("02_datos", "scripts", "00_utils.R"))

ruta_raw <- file.path(RUTAS$procesados, "crudos_raw.rds")
if (!file.exists(ruta_raw)) {
  stop("Falta crudos_raw.rds. Corre antes 01_importar.R", call. = FALSE)
}
CRUDOS <- readRDS(ruta_raw)

# ---------------------------------------------------------------------
# Helper: deja cualquier tabla en formato largo canonico.
# ---------------------------------------------------------------------
a_formato_largo <- function(df, col_dep, nombre_variable, nivel_valor,
                            anio_col = NULL, valor_col = NULL, fuente) {
  df <- adjuntar_departamento(df, !!rlang::sym(col_dep))

  if (is.null(anio_col)) {
    # Formato ancho: una columna por anio. Se detectan por el nombre.
    cols_anio <- names(df)[stringr::str_detect(names(df), "^(19|20)\\d{2}$")]
    if (length(cols_anio) == 0) {
      stop("No se detectaron columnas de anio en la fuente '", fuente,
           "'. Pasa anio_col explicitamente.", call. = FALSE)
    }
    df <- df |>
      tidyr::pivot_longer(all_of(cols_anio), names_to = "anio", values_to = "valor")
  } else {
    df <- df |> rename(anio = all_of(anio_col), valor = all_of(valor_col))
  }

  df |>
    mutate(
      anio     = suppressWarnings(as.integer(anio)),
      valor    = suppressWarnings(as.numeric(valor)),
      nivel    = nivel_valor,
      variable = nombre_variable,
      fuente   = fuente
    ) |>
    filter(!is.na(anio), anio %in% ANIOS) |>
    select(cod_dep, departamento, nivel, anio, variable, valor, fuente)
}

PIEZAS <- list()

# =====================================================================
# A. GASTO MEF
# =====================================================================
# Se esperan 46 archivos: mef_gasto_{nivel}_{anio}.xls
# El bloque 1 (2000-2008) y el bloque 2 (2009-2022) tienen clasificadores
# distintos, asi que se marca el origen para el empalme del anexo.
# ---------------------------------------------------------------------

nombres_mef <- grep("^mef_gasto_", names(CRUDOS), value = TRUE)

# El export de Consulta Amigable trae el encabezado repartido en dos filas,
# asi que rvest devuelve las columnas sin nombre (X1...Xn). El ancho de la
# tabla cambia con los anios, porque el SIAF fue agregando conceptos.
# Los tres formatos estan verificados leyendo los encabezados de los
# archivos descargados (2026-08-02):
#
#   5 columnas (2000-2003): dep | PIA | Compromiso | Devengado | Girado
#   7 columnas (2004-2011): dep | PIA | PIM | Compromiso | Devengado |
#                           Girado | Avance %
#   9 columnas (2012-2025): dep | PIA | PIM | Certificacion |
#                           Compromiso Anual | Atencion de Compromiso
#                           Mensual | Devengado | Girado | Avance %
#
# Ojo con 2000-2003: NO traen PIM. En esos anios la tasa de ejecucion
# presupuestal no es calculable, y por eso queda NA en vez de inventarse.
COLUMNAS_MEF <- list(
  `5` = c("dep", "pia", "compromiso", "devengado", "girado"),
  `7` = c("dep", "pia", "pim", "compromiso", "devengado", "girado", "avance"),
  `9` = c("dep", "pia", "pim", "certificacion", "compromiso", "atencion",
          "devengado", "girado", "avance")
)

leer_gasto_mef <- function(d, nm) {
  layout <- COLUMNAS_MEF[[as.character(ncol(d))]]
  if (is.null(layout)) {
    message("  ! ", nm, " trae ", ncol(d), " columnas; no coincide con ninguno ",
            "de los formatos conocidos (5, 7 o 9). Se omite.")
    return(NULL)
  }
  names(d) <- layout
  if (!"pim" %in% names(d)) d$pim <- NA_real_

  d <- d |>
    mutate(dep = as.character(dep)) |>
    filter(!is.na(dep), stringr::str_detect(dep, "^\\s*\\d{2}\\s*:"))

  if (nrow(d) == 0) {
    message("  ! ", nm, " no trae filas de departamento.")
    return(NULL)
  }

  d <- d |>
    mutate(
      # La celda viene como "01: AMAZONAS". El codigo es el ubigeo, que es
      # mas confiable que el nombre para cruzar; el nombre queda para el
      # validador de 00_utils.R.
      cod_mef = stringr::str_squish(stringr::str_extract(dep, "^\\s*\\d{2}")),
      dep     = stringr::str_squish(stringr::str_remove(dep, "^\\s*\\d{2}\\s*:")),
      # Montos con separador de miles; se limpia lo que no sea digito,
      # signo o punto decimal.
      across(all_of(c("pim", "devengado")),
             ~ suppressWarnings(as.numeric(gsub("[^0-9.-]", "", as.character(.x)))))
    )

  # El MEF abre una fila "00: SIN DESCRIPCION" con el gasto que no asigna a
  # ningun departamento; aparece sobre todo en los anios mas antiguos. No es
  # un departamento, asi que no entra al panel, pero tampoco se puede borrar
  # en silencio: es gasto ejecutado que despues no va a cuadrar contra el
  # total nacional. Se devuelve aparte para que quede en el informe.
  sin_asignar <- d |> filter(cod_mef == "00")
  d <- d |> filter(cod_mef != "00")

  attr(d, "sin_asignar") <- sin_asignar
  d
}

SIN_ASIGNAR <- list()

if (length(nombres_mef) == 0) {
  message("[aviso] No hay archivos de gasto MEF. Se omite el bloque A.")
} else {
  message("Procesando ", length(nombres_mef), " archivos de gasto MEF...")

  procesar_mef <- function(nm) {
    partes <- stringr::str_match(
      nm, "^mef_gasto_(primaria|secundaria|infraestructura)_(\\d{4})$")
    if (any(is.na(partes))) {
      message("  ! Nombre no reconocido, se omite: ", nm)
      return(NULL)
    }
    nivel_i <- partes[2]; anio_i <- as.integer(partes[3])

    d <- leer_gasto_mef(CRUDOS[[nm]][[1]], nm)
    if (is.null(d)) return(NULL)

    sa <- attr(d, "sin_asignar")
    if (!is.null(sa) && nrow(sa) > 0) {
      SIN_ASIGNAR[[nm]] <<- sa |>
        transmute(anio = anio_i, nivel = nivel_i,
                  devengado = devengado, pim = pim)
    }

    d |>
      adjuntar_departamento(dep) |>
      tidyr::pivot_longer(all_of(c("devengado", "pim")),
                          names_to = "concepto", values_to = "valor") |>
      transmute(
        cod_dep, departamento,
        nivel    = nivel_i,
        anio     = anio_i,
        variable = paste0("gasto_", concepto),
        valor    = valor,
        fuente   = if (anio_i < 2009) "MEF-clasif-antiguo" else "MEF-clasif-vigente"
      )
  }

  # El MEF cubre 2000-2025, pero el panel arranca en 2001 porque los
  # productos no llegan mas atras (ver ANIOS en 00_utils.R). El archivo de
  # 2000 se conserva descargado; simplemente no entra al panel.
  gasto_todo <- purrr::map_dfr(nombres_mef, procesar_mef) |>
    filter(anio %in% ANIOS)

  # La partida de infraestructura no esta repartida entre niveles (programa
  # 061 antes de 2009, grupo funcional 0010 despues) y el portal no permite
  # repartirla: se verifico que ninguna dimension disponible bajo esa partida
  # sea el nivel educativo, y que el nombre del proyecto solo identifica el
  # nivel en el 25% del monto (2024). Ver GUIA_DESCARGA.md, seccion A.2.1.
  #
  # Decision (2026-08-02): NO entra como insumo de la frontera. Entra como
  # factor no discrecional en la regresion truncada de la segunda etapa.
  # Ademas de evitar la imputacion, corrige un problema de fondo: es gasto de
  # capital cuyo rendimiento es plurianual, y como insumo de una frontera
  # anual castigaria al departamento que construyo este anio.
  #
  # Al no depender del nivel, se replica en ambos, igual que los demas
  # factores de contexto.
  infra <- gasto_todo |> filter(nivel == "infraestructura")
  if (nrow(infra) > 0) {
    saveRDS(infra, file.path(RUTAS$procesados, "gasto_infraestructura.rds"))

    # Consulta Amigable no lista las filas sin ejecucion, asi que un
    # departamento que no aparece en un anio no es un dato faltante: es un
    # cero. Dejarlo como NA sacaria esa observacion de la regresion de
    # segunda etapa, que es justo donde la variable tiene que estar. Se
    # completa la rejilla con ceros, pero solo para los anios que si se
    # descargaron, para no fabricar ceros donde falta el archivo.
    anios_bajados <- sort(unique(infra$anio))

    infra_dep <- infra |>
      filter(variable == "gasto_devengado") |>
      select(cod_dep, anio, valor)

    PIEZAS$infraestructura <- tidyr::expand_grid(
        cod_dep = DEPARTAMENTOS$cod_dep,
        anio    = anios_bajados,
        nivel   = NIVELES
      ) |>
      left_join(infra_dep, by = c("cod_dep", "anio")) |>
      left_join(DEPARTAMENTOS, by = "cod_dep") |>
      mutate(valor  = tidyr::replace_na(valor, 0),
             fuente = "MEF-infraestructura") |>
      select(cod_dep, departamento, nivel, anio,
             valor, fuente) |>
      mutate(variable = "gasto_infra")

    n_ceros <- sum(PIEZAS$infraestructura$valor == 0)
    message("  Infraestructura sin nivel: ", nrow(infra),
            " filas; entra como factor de contexto (gasto_infra) en ",
            nrow(PIEZAS$infraestructura), " filas, de las cuales ",
            n_ceros, " son ceros por ausencia de ejecucion.")
  }

  PIEZAS$gasto <- gasto_todo |> filter(nivel %in% NIVELES)
  message("  Gasto por nivel: ", nrow(PIEZAS$gasto), " filas.")

  if (length(SIN_ASIGNAR) > 0) {
    sin_asignar <- dplyr::bind_rows(SIN_ASIGNAR)
    saveRDS(sin_asignar, file.path(RUTAS$procesados, "gasto_sin_asignar.rds"))
    resumen_sa <- sin_asignar |>
      filter(nivel %in% NIVELES) |>
      group_by(anio) |>
      summarise(devengado = sum(devengado, na.rm = TRUE), .groups = "drop")
    message("  Gasto sin asignar a departamento en ", nrow(resumen_sa),
            " anios; guardado en gasto_sin_asignar.rds:")
    for (i in seq_len(nrow(resumen_sa))) {
      message("    ", resumen_sa$anio[i], ": S/ ",
              format(round(resumen_sa$devengado[i]), big.mark = ","))
    }
  }
}

# =====================================================================
# B. INDICADORES ESCALE
# =====================================================================
# Un archivo por indicador, serie 2000-2022, formato ancho por anio.
# ---------------------------------------------------------------------

source(here::here("02_datos", "scripts", "leer_escale.R"))

# Indicadores que SI dependen del nivel educativo: el archivo ya viene
# separado por nivel, asi que la clave lleva el sufijo.
ESCALE_POR_NIVEL <- c(
  tna                = "tna",
  tco                = "tco",
  tnm                = "tnm",
  apre               = "apre",
  alum_docente       = "alum_docente",
  doc_titulados      = "doc_titulados",
  internet           = "internet",
  alum_pc            = "alum_pc",
  gasto_alumno_escale = "gasto_alumno_escale"
)

# Indicadores que NO dependen del nivel: se replican en ambos, igual que
# los factores de contexto. Los de locales son por local escolar, y un
# local puede albergar mas de un nivel.
ESCALE_SIN_NIVEL <- c(
  analfabetismo       = "analfabetismo",
  desnutricion        = "desnutricion",
  locales_buen_estado = "locales_buen_estado",
  locales_servicios   = "locales_servicios",
  locales_pizarras    = "locales_pizarras",
  locales_carpetas    = "locales_carpetas"
)

# El error muestral se guarda aparte, no entra al panel. Son los productos
# de la frontera y el DEA es sensible a los extremos, asi que conviene
# tenerlo a mano para el analisis de sensibilidad.
ERRORES <- list()

for (clave in names(ESCALE_POR_NIVEL)) {
  for (nv in NIVELES) {
    d <- leer_indicador_completo(paste0(clave, "_", nv))
    if (is.null(d)) {
      message("[aviso] Falta escale_", clave, "_", nv, ". Se omite.")
      next
    }
    ind <- d |> filter(bloque == "indicador")
    PIEZAS[[paste0("escale_", clave, "_", nv)]] <- ind |>
      transmute(cod_dep, departamento, nivel = nv, anio,
                variable = ESCALE_POR_NIVEL[[clave]], valor,
                fuente = "ESCALE")

    err <- d |> filter(bloque == "error_muestral")
    if (nrow(err) > 0) {
      ERRORES[[paste0(clave, "_", nv)]] <- err |>
        transmute(cod_dep, departamento, nivel = nv, anio,
                  variable = ESCALE_POR_NIVEL[[clave]], error = valor)
    }
    message("Procesado escale_", clave, "_", nv, ": ", nrow(ind), " filas.")
  }
}

for (clave in names(ESCALE_SIN_NIVEL)) {
  d <- leer_indicador_completo(clave)
  if (is.null(d)) {
    message("[aviso] Falta escale_", clave, ". Se omite.")
    next
  }
  ind <- d |> filter(bloque == "indicador")
  PIEZAS[[paste0("escale_", clave)]] <- ind |>
    tidyr::expand_grid(nivel = NIVELES) |>
    transmute(cod_dep, departamento, nivel, anio,
              variable = ESCALE_SIN_NIVEL[[clave]], valor,
              fuente = "ESCALE")
  message("Procesado escale_", clave, ": ", nrow(ind), " filas x 2 niveles.")
}

if (length(ERRORES) > 0) {
  saveRDS(dplyr::bind_rows(ERRORES),
          file.path(RUTAS$procesados, "error_muestral_escale.rds"))
  message("Errores muestrales guardados en error_muestral_escale.rds")
}

# =====================================================================
# C. LOGROS DE APRENDIZAJE, UMC
# =====================================================================
if ("umc_ece" %in% names(CRUDOS)) {
  message("Procesando umc_ece...")
  # [CONFIRMAR] Estructura del export de la UMC: columnas de area
  # (Matematica / Lectura), grado evaluado y anio.
  message("  [CONFIRMAR] Revisar columnas antes de mapear apre_mat y apre_lec.")
} else {
  message("[aviso] Falta umc_ece. Se omite el bloque C.")
}

# =====================================================================
# D. DEFLACTOR BCRP
# =====================================================================
if ("bcrp_ipc" %in% names(CRUDOS)) {
  message("Procesando bcrp_ipc...")
  ipc <- CRUDOS$bcrp_ipc[[1]]
  col_anio <- grep("anio|año|year|periodo|fecha", names(ipc),
                   ignore.case = TRUE, value = TRUE)[1]
  col_val  <- setdiff(names(ipc), col_anio)[1]

  DEFLACTOR <- ipc |>
    transmute(
      anio = suppressWarnings(as.integer(stringr::str_extract(
        as.character(.data[[col_anio]]), "(19|20)\\d{2}"))),
      ipc  = suppressWarnings(as.numeric(.data[[col_val]]))
    ) |>
    filter(!is.na(anio), !is.na(ipc)) |>
    group_by(anio) |>
    summarise(ipc = mean(ipc), .groups = "drop")

  base_ipc <- DEFLACTOR$ipc[DEFLACTOR$anio == 2025]
  if (length(base_ipc) != 1 || is.na(base_ipc)) {
    warning("No se encontro el IPC de 2025; no se puede reindexar.", call. = FALSE)
  } else {
    DEFLACTOR <- DEFLACTOR |> mutate(factor_base = base_ipc / ipc)
    saveRDS(DEFLACTOR, file.path(RUTAS$procesados, "deflactor.rds"))
    message("  Deflactor reindexado a 2025 = 100, ", nrow(DEFLACTOR), " anios.")
  }
} else {
  message("[aviso] Falta bcrp_ipc. El gasto quedara en soles corrientes.")
}

# =====================================================================
# E. CONTEXTO INEI
# =====================================================================
mapa_inei <- c(
  inei_pobreza          = "pobreza",
  inei_desnutricion     = "desnutricion",
  inei_analfabetismo    = "analfabetismo",
  inei_trabajo_infantil = "trabajo_infantil",
  inei_pbi_departamental = "pbi"
)

for (arch in names(mapa_inei)) {
  if (!arch %in% names(CRUDOS)) {
    message("[aviso] Falta ", arch, ". Se omite.")
    next
  }
  message("Procesando ", arch, "...")
  d <- CRUDOS[[arch]][[1]]
  col_dep <- grep("departamento|region", names(d), ignore.case = TRUE, value = TRUE)[1]
  if (is.na(col_dep)) {
    message("  ! No se ubico la columna de departamento.")
    next
  }
  # Los indicadores de contexto no dependen del nivel: se replican.
  PIEZAS[[arch]] <- purrr::map_dfr(NIVELES, function(nv)
    a_formato_largo(d, col_dep, mapa_inei[[arch]], nv, fuente = "INEI"))
}

# ---------------------------------------------------------------------
LIMPIO <- dplyr::bind_rows(PIEZAS)

# Recorte al periodo del panel. Varias fuentes traen anios fuera de rango
# (ESCALE publica el gasto por alumno desde 1999) y sin este filtro la
# cobertura del informe pasa del 100%, que es una senal de que algo sobra.
n_antes <- nrow(LIMPIO)
LIMPIO <- LIMPIO |> filter(anio %in% ANIOS)
if (nrow(LIMPIO) < n_antes) {
  message("Recorte al periodo ", min(ANIOS), "-", max(ANIOS), ": ",
          n_antes - nrow(LIMPIO), " filas fuera de rango.")
}

saveRDS(LIMPIO, file.path(RUTAS$procesados, "limpio_largo.rds"))

message("\nGuardado: 02_datos/procesados/limpio_largo.rds")
message("Filas: ", nrow(LIMPIO), " | Variables distintas: ",
        dplyr::n_distinct(LIMPIO$variable))
