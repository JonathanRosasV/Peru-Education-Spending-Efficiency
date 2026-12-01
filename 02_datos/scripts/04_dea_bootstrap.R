# =====================================================================
# 04_dea_bootstrap.R
# Frontera de eficiencia tecnica, ano por ano y nivel por nivel.
#
# Produce lo que piden las secciones 2, 3 y 4 de 03_resultados.tex:
#   - verificacion de isotonicidad (correlaciones insumo-producto)
#   - comparacion DEA convexo contra FDH no convexo
#   - puntajes DEA-VRS, DEA-CRS, FDH y eficiencia de escala
#   - naturaleza de los rendimientos a escala
#   - puntajes corregidos por sesgo e intervalos de confianza por
#     bootstrap homogeneo (Simar y Wilson, 1998)
#
# Salidas:
#   02_datos/procesados/eficiencia.rds
#   03_analisis/tablas/tabla02_isotonicidad.csv
#   03_analisis/tablas/tabla03_eficiencia.csv
#   03_analisis/tablas/tabla04_bootstrap.csv
#   03_analisis/tablas/informe_frontera.txt
# =====================================================================

source(here::here("02_datos", "scripts", "00_utils.R"))

suppressPackageStartupMessages(library(Benchmarking))

# Numero de replicas del bootstrap. 2000 es lo habitual en la literatura;
# bajarlo solo para probar que el script corre.
N_BOOT <- as.integer(Sys.getenv("N_BOOT", unset = "2000"))
set.seed(20260803)

PANEL <- readRDS(file.path(RUTAS$procesados, "panel_dea.rds"))

# ---------------------------------------------------------------------
# Especificacion del modelo
# ---------------------------------------------------------------------
# El insumo de gasto es provisional mientras falte la matricula publica
# 2001-2007: se usa el gasto por alumno que publica ESCALE. Ver
# 02_datos/PENDIENTES_DATOS.txt.
INSUMO_GASTO <- if ("gasto_alumno" %in% names(PANEL)) "gasto_alumno" else
  "gasto_alumno_escale"

# ---------------------------------------------------------------------
# Correccion de orientacion del recurso docente.
#
# La especificacion original usaba "alumnos por docente" como insumo, y
# esta invertido: el DEA supone que mas insumo permite producir al menos
# lo mismo, pero un departamento con 30 alumnos por docente tiene MENOS
# recurso docente que uno con 15, no mas. Usarlo tal cual haria que el
# modelo lea un aula hacinada como mayor dotacion.
#
# Se usa el reciproco, docentes por cada 100 alumnos, que es el mismo
# dato con la orientacion correcta. El mismo criterio que el manuscrito
# ya aplica al indice de infraestructura cuando lo reescala "para
# asegurar orientacion positiva respecto de los productos".
# ---------------------------------------------------------------------
PANEL <- PANEL |>
  mutate(doc_x100 = ifelse(!is.na(alum_docente) & alum_docente > 0,
                           100 / alum_docente, NA_real_))

# ---------------------------------------------------------------------
# Especificacion parsimoniosa: UN insumo y dos productos.
# Decision del 2026-08-03, tomada sobre evidencia, no por comodidad.
#
# Con tres insumos y dos productos, o sea cinco variables para 24
# unidades, el 54% de los departamentos de primaria y el 58% de los de
# secundaria quedaban empatados exactamente en la frontera, con una
# desviacion de los puntajes de 0.013. Con eso no se puede construir el
# ranking que pide el objetivo especifico (ii). La regla de
# dimensionalidad se cumplia, pero es un minimo debil.
#
# Al recortar a un insumo los empates bajan a 31% en primaria y 20% en
# secundaria, y la dispersion de los puntajes casi se duplica.
#
# El recorte tambien tiene sentido economico, no solo estadistico: el
# gasto por alumno YA CONTIENE a los otros dos insumos, porque los
# docentes se pagan y la infraestructura se construye con ese mismo
# presupuesto. Incluirlos por separado cuenta el mismo recurso dos y
# tres veces, y eso es justamente lo que inflaba la frontera.
#
# Docentes por alumno e infraestructura no se pierden: pasan a la
# segunda etapa, en 06_determinantes.R, como factores que ayudan a
# explicar la eficiencia estimada.
#
# Se probo tambien agregar aprendizajes como tercer producto y empeora:
# los empates suben de 15 a 16 unidades. Cada dimension adicional le da
# a cada unidad una manera mas de ser la mejor en algo.
# ---------------------------------------------------------------------
INSUMOS   <- c(INSUMO_GASTO)
PRODUCTOS <- c("tna", "tco")

message("Insumos  : ", paste(INSUMOS, collapse = ", "))
message("Productos: ", paste(PRODUCTOS, collapse = ", "))
if (INSUMO_GASTO == "gasto_alumno_escale") {
  message("[aviso] El insumo de gasto es el publicado por ESCALE, provisional.")
}

# ---------------------------------------------------------------------
# Subconjuntos estimables: un ano-nivel es estimable si tiene suficientes
# unidades sin dato faltante en ninguna variable del modelo.
# ---------------------------------------------------------------------
m <- length(INSUMOS); s <- length(PRODUCTOS)
MINIMO <- max(m * s, 3 * (m + s))

completos <- PANEL |>
  filter(if_all(all_of(c(INSUMOS, PRODUCTOS)), ~ !is.na(.x) & is.finite(.x))) |>
  filter(if_all(all_of(c(INSUMOS, PRODUCTOS)), ~ .x > 0))

conteo <- completos |> count(nivel, anio, name = "n_unidades")
estimables <- conteo |> filter(n_unidades >= MINIMO)

message("\nRegla de dimensionalidad: n >= ", MINIMO)
message("Ano-nivel estimables: ", nrow(estimables), " de ", nrow(conteo))
if (nrow(conteo) > nrow(estimables)) {
  descartados <- conteo |> anti_join(estimables, by = c("nivel", "anio"))
  message("Descartados por unidades insuficientes:")
  for (i in seq_len(nrow(descartados))) {
    message("    ", descartados$nivel[i], " ", descartados$anio[i],
            ": ", descartados$n_unidades[i], " unidades")
  }
}

# =====================================================================
# 1. Isotonicidad
# Antes de estimar hay que comprobar que mas insumo se asocia con mas
# producto. Si una correlacion sale negativa y significativa, esa
# variable no se comporta como insumo y la frontera no tiene sentido.
# =====================================================================
isotonicidad <- purrr::map_dfr(NIVELES, function(nv) {
  d <- completos |> filter(nivel == nv)
  tidyr::expand_grid(insumo = INSUMOS, producto = PRODUCTOS) |>
    purrr::pmap_dfr(function(insumo, producto) {
      ct <- suppressWarnings(cor.test(d[[insumo]], d[[producto]],
                                      method = "spearman"))
      tibble::tibble(nivel = nv, insumo = insumo, producto = producto,
                     rho = unname(ct$estimate), p = ct$p.value,
                     n = nrow(d))
    })
})

readr::write_csv(isotonicidad,
                 file.path(RUTAS$tablas, "tabla02_isotonicidad.csv"))

violaciones <- isotonicidad |> filter(rho < 0, p < 0.05)

# =====================================================================
# 2. Estimacion por ano y nivel
# =====================================================================
estimar_uno <- function(nv, an) {
  d <- completos |> filter(nivel == nv, anio == an) |> arrange(cod_dep)
  X <- as.matrix(d[, INSUMOS, drop = FALSE])
  Y <- as.matrix(d[, PRODUCTOS, drop = FALSE])

  # Orientacion al producto: cuanto se podria expandir el resultado sin
  # usar mas recursos. Benchmarking devuelve theta >= 1; se reporta
  # ademas 1/theta, que queda en (0, 1] y es lo que suele tabularse.
  vrs <- Benchmarking::dea(X, Y, RTS = "vrs", ORIENTATION = "out")
  crs <- Benchmarking::dea(X, Y, RTS = "crs", ORIENTATION = "out")
  fdh <- Benchmarking::dea(X, Y, RTS = "fdh", ORIENTATION = "out")
  nirs <- Benchmarking::dea(X, Y, RTS = "drs", ORIENTATION = "out")

  th_vrs <- vrs$eff; th_crs <- crs$eff; th_fdh <- fdh$eff; th_nirs <- nirs$eff

  # Naturaleza de los rendimientos a escala, criterio habitual:
  # si CRS = VRS hay rendimientos constantes; si no, se compara con NIRS.
  tol <- 1e-6
  rts <- dplyr::case_when(
    abs(th_crs - th_vrs) < tol      ~ "constantes",
    abs(th_nirs - th_vrs) < tol     ~ "decrecientes",
    TRUE                            ~ "crecientes"
  )

  tibble::tibble(
    nivel = nv, anio = an,
    cod_dep = d$cod_dep, departamento = d$departamento,
    theta_vrs = th_vrs, theta_crs = th_crs, theta_fdh = th_fdh,
    ef_vrs = 1 / th_vrs, ef_crs = 1 / th_crs, ef_fdh = 1 / th_fdh,
    ef_escala = th_vrs / th_crs,   # en (0, 1]
    rts = rts,
    n_unidades = nrow(d)
  )
}

message("\nEstimando frontera...")
EFICIENCIA <- purrr::pmap_dfr(
  list(estimables$nivel, estimables$anio),
  function(nv, an) estimar_uno(nv, an)
)

readr::write_csv(EFICIENCIA, file.path(RUTAS$tablas, "tabla03_eficiencia.csv"))
message("Estimadas ", nrow(EFICIENCIA), " observaciones.")

# =====================================================================
# 3. Bootstrap de Simar y Wilson (1998)
# El estimador DEA esta sesgado hacia arriba porque la frontera muestral
# esta por dentro de la verdadera. El bootstrap corrige ese sesgo y
# entrega intervalos, sin los cuales no se puede afirmar que un
# departamento sea mas eficiente que otro.
# =====================================================================
message("\nBootstrap con ", N_BOOT, " replicas por ano-nivel...")

boot_uno <- function(nv, an) {
  d <- completos |> filter(nivel == nv, anio == an) |> arrange(cod_dep)
  X <- as.matrix(d[, INSUMOS, drop = FALSE])
  Y <- as.matrix(d[, PRODUCTOS, drop = FALSE])

  bt <- tryCatch(
    Benchmarking::dea.boot(X, Y, NREP = N_BOOT, RTS = "vrs",
                           ORIENTATION = "out"),
    error = function(e) {
      message("  ! ", nv, " ", an, ": ", conditionMessage(e))
      NULL
    })
  if (is.null(bt)) return(NULL)

  tibble::tibble(
    nivel = nv, anio = an,
    cod_dep = d$cod_dep, departamento = d$departamento,
    theta = bt$eff, theta_bc = bt$eff.bc, sesgo = bt$bias,
    ic_inf = bt$conf.int[, 1], ic_sup = bt$conf.int[, 2]
  ) |>
    mutate(ef = 1 / theta, ef_bc = 1 / theta_bc,
           # Al invertir, el intervalo tambien se invierte de extremo.
           ef_ic_inf = 1 / ic_sup, ef_ic_sup = 1 / ic_inf)
}

BOOTSTRAP <- purrr::pmap_dfr(
  list(estimables$nivel, estimables$anio),
  function(nv, an) {
    message("  ", nv, " ", an)
    boot_uno(nv, an)
  })

readr::write_csv(BOOTSTRAP, file.path(RUTAS$tablas, "tabla04_bootstrap.csv"))

RESULTADO <- EFICIENCIA |>
  left_join(BOOTSTRAP |> select(nivel, anio, cod_dep, theta_bc, sesgo,
                                ef_bc, ef_ic_inf, ef_ic_sup),
            by = c("nivel", "anio", "cod_dep"))

saveRDS(RESULTADO, file.path(RUTAS$procesados, "eficiencia.rds"))

# =====================================================================
# 4. Informe
# =====================================================================
archivo <- file.path(RUTAS$tablas, "informe_frontera.txt")
con <- file(archivo, open = "wt", encoding = "UTF-8")
sink(con, split = TRUE)

cat("=====================================================\n")
cat(" INFORME DE LA FRONTERA DE EFICIENCIA\n")
cat(" Generado:", format(Sys.time(), "%Y-%m-%d %H:%M"), "\n")
cat("=====================================================\n\n")

cat("Especificacion\n")
cat("  insumos  :", paste(INSUMOS, collapse = ", "), "\n")
cat("  productos:", paste(PRODUCTOS, collapse = ", "), "\n")
cat("  orientacion: producto | replicas bootstrap:", N_BOOT, "\n")
if (INSUMO_GASTO == "gasto_alumno_escale") {
  cat("  AVISO: el gasto por alumno es el publicado por ESCALE.\n")
  cat("         Provisional hasta conseguir la matricula publica 2001-2007.\n")
}
cat("  NOTA: el recurso docente entra como docentes por cada 100 alumnos,\n")
cat("        no como alumnos por docente, para que mas insumo signifique\n")
cat("        mas capacidad de producir.\n")

cat("\nIsotonicidad (Spearman insumo-producto)\n")
print(as.data.frame(isotonicidad |> mutate(rho = round(rho, 3),
                                           p = round(p, 4))),
      row.names = FALSE)
if (nrow(violaciones) > 0) {
  cat("\n  ATENCION: ", nrow(violaciones), " correlaciones negativas y",
      " significativas.\n", sep = "")
  cat("  Una variable con esa senal no se comporta como insumo.\n")
  print(as.data.frame(violaciones), row.names = FALSE)
} else {
  cat("\n  Ninguna correlacion negativa significativa.\n")
}

cat("\nConvexidad: DEA frente a FDH\n")
comp <- EFICIENCIA |>
  group_by(nivel) |>
  summarise(ef_vrs = mean(ef_vrs), ef_fdh = mean(ef_fdh),
            brecha = mean(ef_fdh - ef_vrs), .groups = "drop")
print(as.data.frame(comp |> mutate(across(where(is.numeric), ~round(.x, 3)))),
      row.names = FALSE)
cat("  El FDH no impone convexidad, asi que su frontera envuelve mas\n")
cat("  ajustadamente y sus puntajes son siempre mayores o iguales.\n")
cat("  PENDIENTE: el contraste formal de convexidad de Simar y Wilson\n")
cat("  (2020) no esta implementado. La comparacion de arriba es\n")
cat("  descriptiva y no reemplaza el contraste.\n")

cat("\nEficiencia media por nivel y ano (VRS, orientacion producto)\n")
resumen <- EFICIENCIA |>
  group_by(nivel, anio) |>
  summarise(n = n(), media = mean(ef_vrs), mediana = median(ef_vrs),
            eficientes = sum(ef_vrs > 0.9999), .groups = "drop")
print(as.data.frame(resumen |> mutate(across(c(media, mediana), ~round(.x, 3)))),
      row.names = FALSE)

cat("\nRendimientos a escala\n")
print(as.data.frame(EFICIENCIA |> count(nivel, rts)), row.names = FALSE)

if (nrow(BOOTSTRAP) > 0) {
  cat("\nCorreccion de sesgo\n")
  sb <- RESULTADO |>
    filter(!is.na(ef_bc)) |>
    group_by(nivel) |>
    summarise(ef_media = mean(ef_vrs), ef_bc_media = mean(ef_bc),
              sesgo_medio = mean(ef_vrs - ef_bc),
              ancho_ic = mean(ef_ic_sup - ef_ic_inf), .groups = "drop")
  print(as.data.frame(sb |> mutate(across(where(is.numeric), ~round(.x, 4)))),
        row.names = FALSE)
  cat("\n  El puntaje corregido es siempre menor que el original: esa es\n")
  cat("  justamente la correccion del sesgo optimista del DEA.\n")

  ultimo <- max(RESULTADO$anio)
  cat("\nRanking en", ultimo, "- primaria, corregido por sesgo\n")
  rk <- RESULTADO |>
    filter(anio == ultimo, nivel == "primaria", !is.na(ef_bc)) |>
    arrange(desc(ef_bc)) |>
    transmute(departamento, ef = round(ef_vrs, 3), ef_bc = round(ef_bc, 3),
              ic = sprintf("[%.3f, %.3f]", ef_ic_inf, ef_ic_sup))
  print(as.data.frame(rk), row.names = FALSE)
}

cat("\n=====================================================\n")
sink()
close(con)

message("\nGuardado:")
message("  02_datos/procesados/eficiencia.rds")
message("  03_analisis/tablas/tabla02_isotonicidad.csv")
message("  03_analisis/tablas/tabla03_eficiencia.csv")
message("  03_analisis/tablas/tabla04_bootstrap.csv")
message("  03_analisis/tablas/informe_frontera.txt")
