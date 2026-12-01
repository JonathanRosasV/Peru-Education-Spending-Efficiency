# =====================================================================
# 03_construir_panel.R
# Arma el panel final, deflacta el gasto, deriva las variables del modelo
# y corre el informe de validacion.
#
# Salidas:
#   02_datos/procesados/panel_largo.rds   formato tidy
#   02_datos/procesados/panel_dea.rds     formato ancho, listo para DEA
#   03_analisis/tablas/informe_validacion.txt
# =====================================================================

source(here::here("02_datos", "scripts", "00_utils.R"))

ruta_limpio <- file.path(RUTAS$procesados, "limpio_largo.rds")
if (!file.exists(ruta_limpio)) {
  stop("Falta limpio_largo.rds. Corre antes 02_limpiar.R", call. = FALSE)
}
LIMPIO <- readRDS(ruta_limpio)

# ---------------------------------------------------------------------
# 0. Colapso de Lima a una sola unidad.
#    ESCALE reporta Lima Metropolitana y Lima Provincias por separado;
#    el MEF entrega Lima entera y su geografia por meta no baja a
#    provincia. La unidad comun son 25 departamentos. Ver 00_utils.R.
# ---------------------------------------------------------------------
LIMPIO <- colapsar_lima(LIMPIO)

# ---------------------------------------------------------------------
# 1. Consolidacion: si una variable llega por dos rutas, se promedia y
#    se deja constancia, en lugar de que gane la ultima silenciosamente.
# ---------------------------------------------------------------------
colisiones <- LIMPIO |>
  count(cod_dep, nivel, anio, variable) |>
  filter(n > 1)

if (nrow(colisiones) > 0) {
  message("[aviso] ", nrow(colisiones),
          " combinaciones llegan por mas de una fuente; se promedian.")
}

PANEL <- LIMPIO |>
  group_by(cod_dep, departamento, nivel, anio, variable) |>
  summarise(valor = mean(valor, na.rm = TRUE),
            fuente = paste(unique(fuente), collapse = "+"),
            .groups = "drop") |>
  mutate(valor = ifelse(is.nan(valor), NA_real_, valor))

# ---------------------------------------------------------------------
# 2. Deflactado del gasto a soles constantes de 2025
# ---------------------------------------------------------------------
ruta_defl <- file.path(RUTAS$procesados, "deflactor.rds")

if (file.exists(ruta_defl)) {
  DEFLACTOR <- readRDS(ruta_defl)

  gasto_real <- PANEL |>
    filter(variable == "gasto_devengado") |>
    left_join(DEFLACTOR |> select(anio, factor_base), by = "anio") |>
    mutate(valor    = valor * factor_base,
           variable = "gasto_devengado_real") |>
    select(-factor_base)

  sin_factor <- sum(is.na(gasto_real$valor) & !is.na(
    PANEL$valor[PANEL$variable == "gasto_devengado"]))
  if (sin_factor > 0) {
    message("[aviso] ", sin_factor, " observaciones de gasto sin deflactor.")
  }

  PANEL <- bind_rows(PANEL, gasto_real)
  message("Gasto deflactado a soles de 2025.")
} else {
  message("[aviso] Sin deflactor. El gasto queda en soles corrientes.")
}

# ---------------------------------------------------------------------
# 3. Variables derivadas
# ---------------------------------------------------------------------
ancho <- PANEL |>
  select(cod_dep, departamento, nivel, anio, variable, valor) |>
  tidyr::pivot_wider(names_from = variable, values_from = valor)

# Gasto por alumno: numerador publico sobre matricula publica.
if (all(c("gasto_devengado_real", "matricula") %in% names(ancho))) {
  ancho <- ancho |>
    mutate(gasto_alumno = ifelse(!is.na(matricula) & matricula > 0,
                                 gasto_devengado_real / matricula, NA_real_))
  message("Derivada: gasto_alumno.")
} else {
  message("[aviso] No se pudo derivar gasto_alumno; faltan insumos.")
}

# Tasa de ejecucion presupuestal, como variable de contexto.
#
# Regla de sanidad sobre el PIM: el devengado no puede superar al PIM por
# mucho ni el PIM puede ser negativo. Cuando eso pasa, el dato de la
# fuente esta mal y no se puede usar.
#
# El caso conocido es 2005: el export del MEF trae PIA igual a cero para
# todos los departamentos y PIM diminutos frente al devengado, con lo que
# el propio portal reporta avances de hasta -3.840%. El devengado de ese
# anio si es coherente con los vecinos, asi que solo se descarta el PIM.
if (all(c("gasto_devengado", "gasto_pim") %in% names(ancho))) {
  ancho <- ancho |>
    mutate(
      .ejec_bruta = ifelse(!is.na(gasto_pim) & gasto_pim != 0,
                           gasto_devengado / gasto_pim, NA_real_),
      .pim_valido = !is.na(.ejec_bruta) & .ejec_bruta >= 0 & .ejec_bruta <= 1.5,
      gasto_pim   = ifelse(.pim_valido, gasto_pim, NA_real_),
      ejecucion   = ifelse(.pim_valido, 100 * .ejec_bruta, NA_real_)
    )

  descartados <- ancho |> filter(!is.na(.ejec_bruta), !.pim_valido)
  if (nrow(descartados) > 0) {
    por_anio <- descartados |> count(anio)
    message("[aviso] PIM descartado por implausible en ", nrow(descartados),
            " observaciones (devengado/PIM fuera de [0, 1.5]):")
    for (i in seq_len(nrow(por_anio))) {
      message("    ", por_anio$anio[i], ": ", por_anio$n[i], " casos")
    }
  }

  ancho <- ancho |> select(-.ejec_bruta, -.pim_valido)
  message("Derivada: ejecucion.")
}

# Indicadora del subperiodo posterior a la reforma del clasificador.
# Entra en la regresion truncada de la segunda etapa para absorber el
# salto contable de 2009 (ver 02_metodologia.tex, subseccion del empalme).
ancho <- ancho |> mutate(post2009 = as.integer(anio >= 2009))

# Indice sintetico de infraestructura, por componentes principales.
#
# Solo dos componentes, y no por comodidad: son los unicos que ESCALE
# publica de forma continua en 2001-2025. "Locales en buen estado" y
# "locales con los tres servicios basicos" se discontinuaron despues de
# 2015, y "suficientes pizarras" y "suficientes carpetas" se cortan en
# 2021. Armar el indice con componentes distintos segun el subperiodo lo
# haria incomparable en el tiempo, y el Malmquist leeria ese cambio de
# definicion como desplazamiento de la frontera tecnologica.
#
# Consecuencia que hay que declarar: el indice mide conectividad y
# equipamiento informatico, NO estado de la edificacion ni servicios
# basicos. Los componentes discontinuados quedan descargados y sirven
# para un ejercicio de robustez sobre el subperiodo en que existen.
comp_infra <- c("internet", "alum_pc")
disponibles <- intersect(comp_infra, names(ancho))

if (length(disponibles) >= 2) {
  datos_pca <- ancho |> select(all_of(disponibles))
  # alum_pc va con signo invertido: mas alumnos por computadora es peor.
  if ("alum_pc" %in% disponibles) datos_pca$alum_pc <- -datos_pca$alum_pc

  completos <- stats::complete.cases(datos_pca)
  if (sum(completos) >= 30) {
    pca <- stats::prcomp(datos_pca[completos, ], center = TRUE, scale. = TRUE)
    pc1 <- rep(NA_real_, nrow(ancho))
    pc1[completos] <- pca$x[, 1]
    rango <- range(pc1, na.rm = TRUE)
    ancho$infra <- 100 * (pc1 - rango[1]) / (rango[2] - rango[1])

    var_exp <- round(100 * summary(pca)$importance[2, 1], 1)
    message("Derivada: infra (", length(disponibles), " componentes, ",
            var_exp, "% de varianza explicada por el CP1).")
    message("  Cargas del CP1: ",
            paste(names(datos_pca), round(pca$rotation[, 1], 3),
                  sep = "=", collapse = " | "))
    saveRDS(pca, file.path(RUTAS$procesados, "pca_infra.rds"))
  } else {
    message("[aviso] Solo ", sum(completos),
            " filas completas; no se construye infra.")
  }
} else {
  message("[aviso] Solo ", length(disponibles),
          " componentes de infraestructura; se necesitan al menos 2.")
}

# Logro de aprendizaje promedio, para la especificacion de dos productos.
if (all(c("apre_mat", "apre_lec") %in% names(ancho))) {
  ancho <- ancho |> mutate(apre = rowMeans(cbind(apre_mat, apre_lec), na.rm = TRUE),
                           apre = ifelse(is.nan(apre), NA_real_, apre))
}

# ---------------------------------------------------------------------
# 4. Informe de validacion
# ---------------------------------------------------------------------
archivo_informe <- file.path(RUTAS$tablas, "informe_validacion.txt")
con <- file(archivo_informe, open = "wt", encoding = "UTF-8")
sink(con, split = TRUE)

cat("=====================================================\n")
cat(" INFORME DE VALIDACION DEL PANEL\n")
cat(" Generado:", format(Sys.time(), "%Y-%m-%d %H:%M"), "\n")
cat("=====================================================\n\n")

cat("Dimensiones\n")
cat("  Filas del panel ancho :", nrow(ancho), "\n")
cat(sprintf("  Esperado (%d x %d x %d): %d\n",
            nrow(DEPARTAMENTOS), length(NIVELES), length(ANIOS), nrow(REJILLA)))
cat("  Departamentos presentes:", n_distinct(ancho$cod_dep),
    "de", nrow(DEPARTAMENTOS), "\n")
cat("  Anios presentes        :", n_distinct(ancho$anio),
    sprintf("(%d a %d)\n", min(ancho$anio), max(ancho$anio)))

cat("\nDepartamentos ausentes del panel\n")
faltan_dep <- setdiff(DEPARTAMENTOS$departamento, unique(ancho$departamento))
cat(if (length(faltan_dep) == 0) "  ninguno\n" else
  paste0("  ", faltan_dep, "\n", collapse = ""))

cat("\nCeldas de la rejilla sin ninguna observacion\n")
huecos <- REJILLA |>
  anti_join(ancho |> select(cod_dep, nivel, anio), by = c("cod_dep", "nivel", "anio"))
cat("  total:", nrow(huecos), "\n")
if (nrow(huecos) > 0) {
  resumen_huecos <- huecos |> count(anio, nivel) |> arrange(anio)
  print(as.data.frame(resumen_huecos), row.names = FALSE)
}

cat("\nDuplicados en las llaves\n")
cat("  combinaciones con mas de una fuente:", nrow(colisiones), "\n")

cat("\nCobertura por variable\n")
PANEL |> validar_cobertura()

cat("\nRangos\n")
PANEL |> validar_rangos()

cat("\nGasto total nacional por anio (millones de soles de 2025)\n")
if ("gasto_devengado_real" %in% names(ancho)) {
  tot <- ancho |>
    group_by(anio) |>
    summarise(total = sum(gasto_devengado_real, na.rm = TRUE) / 1e6, .groups = "drop")
  print(as.data.frame(tot |> mutate(total = round(total, 1))), row.names = FALSE)
  cat("\n  Contrastar esta columna contra el total publicado por el MEF.\n")
  cat("  Una discrepancia sistematica delata un filtro mal aplicado en\n")
  cat("  Consulta Amigable, tipicamente Pliego en vez de Meta.\n")
} else {
  cat("  no disponible\n")
}

cat("\nSuficiencia para el DEA\n")
# Especificacion decidida el 2026-08-02: dos productos en la frontera.
# Los aprendizajes van a robustez porque empiezan en 2007 en primaria y
# 2015 en secundaria (ver ESPECIFICACION_DATOS.md, seccion 2).
#
# El insumo de gasto es provisional: mientras falte la matricula publica
# 2001-2007 se usa el gasto por alumno que publica ESCALE. Cuando la
# matricula aparezca hay que volver a `gasto_alumno`, construido desde
# el MEF, y reestimar.
insumo_gasto <- ifelse("gasto_alumno" %in% names(ancho),
                       "gasto_alumno", "gasto_alumno_escale")
insumos   <- intersect(c(insumo_gasto, "alum_docente", "infra"), names(ancho))
productos <- intersect(c("tna", "tco"), names(ancho))
cat("  insumo de gasto en uso:", insumo_gasto,
    if (insumo_gasto == "gasto_alumno_escale") "(provisional)" else "", "\n")
cat("  insumos disponibles  :", paste(insumos, collapse = ", "), "\n")
cat("  productos disponibles:", paste(productos, collapse = ", "), "\n")
m <- length(insumos); s <- length(productos)
if (m > 0 && s > 0) {
  requerido <- max(m * s, 3 * (m + s))
  n_unidades <- nrow(DEPARTAMENTOS)
  cat(sprintf("  regla de dimensionalidad: n >= max(%d, %d) = %d; n = %d -> %s\n",
              m * s, 3 * (m + s), requerido, n_unidades,
              if (n_unidades >= requerido) "se cumple" else "NO SE CUMPLE"))

  completos_dea <- ancho |>
    filter(if_all(all_of(c(insumos, productos)), ~ !is.na(.x))) |>
    count(anio, nivel) |>
    filter(n >= requerido)
  cat("  anios-nivel con suficientes unidades completas:", nrow(completos_dea), "\n")
  if (nrow(completos_dea) > 0) {
    cat("  rango de anios estimables:",
        min(completos_dea$anio), "a", max(completos_dea$anio), "\n")
  }
}

cat("\n=====================================================\n")
sink()
close(con)

# ---------------------------------------------------------------------
# 5. Persistencia
# ---------------------------------------------------------------------
saveRDS(PANEL, file.path(RUTAS$procesados, "panel_largo.rds"))
saveRDS(ancho, file.path(RUTAS$procesados, "panel_dea.rds"))
readr::write_csv(ancho, file.path(RUTAS$procesados, "panel_dea.csv"))

message("\nGuardado:")
message("  02_datos/procesados/panel_largo.rds")
message("  02_datos/procesados/panel_dea.rds")
message("  02_datos/procesados/panel_dea.csv")
message("  03_analisis/tablas/informe_validacion.txt")
message("\nRevisa el informe antes de pasar a la estimacion.")
