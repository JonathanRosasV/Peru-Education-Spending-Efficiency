# =====================================================================
# 08_mapas.R
# Figuras de contexto para la seccion de planteamiento del problema.
#
# La idea de las tres figuras es contar una sola cosa: el gasto por
# alumno se multiplicó y se volvió mas parejo entre departamentos, los
# resultados tambien mejoraron, pero la relacion entre uno y otro es
# debil. Ese hueco entre recursos y resultados es la pregunta de la
# investigacion, y es lo que el DEA va a medir con precision.
#
# Salidas en 03_analisis/figuras/:
#   fig01_mapa_gasto.png        gasto por alumno, 2001 y 2025
#   fig02_dispersion.png        gasto vs conclusion, 2025
#   fig03_convergencia.png      evolucion de la brecha entre departamentos
# =====================================================================

source(here::here("02_datos", "scripts", "00_utils.R"))

suppressPackageStartupMessages({
  library(ggplot2)
  library(sf)
})

dir.create(RUTAS$figuras, recursive = TRUE, showWarnings = FALSE)

# Cada figura se guarda dos veces:
#   03_analisis/figuras/   version completa, con titulo y fuente, para
#                          mirarla suelta y para presentaciones.
#   05_entregables/figuras/ version limpia, sin titulo, sin subtitulo y
#                          sin fuente, para insertar en el manuscrito.
#                          Ahi el titulo y la fuente los pone el
#                          \caption de LaTeX, y repetirlos dentro de la
#                          imagen queda redundante y descuadrado.
RUTA_ENTREGABLES <- here("05_entregables", "figuras")
dir.create(RUTA_ENTREGABLES, recursive = TRUE, showWarnings = FALSE)

guardar <- function(fig, nombre, ancho, alto) {
  ggsave(file.path(RUTAS$figuras, paste0(nombre, ".png")), fig,
         width = ancho, height = alto, dpi = 300, bg = "white")

  limpia <- fig + labs(title = NULL, subtitle = NULL, caption = NULL)
  ggsave(file.path(RUTA_ENTREGABLES, paste0(nombre, ".png")), limpia,
         width = ancho, height = alto * 0.86, dpi = 300, bg = "white")

  # PDF vectorial para el manuscrito: no pixela al ampliar y pesa menos.
  ggsave(file.path(RUTA_ENTREGABLES, paste0(nombre, ".pdf")), limpia,
         width = ancho, height = alto * 0.86, device = cairo_pdf)

  invisible(fig)
}

PANEL <- readRDS(file.path(RUTAS$procesados, "panel_dea.rds"))

# ---------------------------------------------------------------------
# Paleta. Se evita el rojo-verde por daltonismo; el naranja y el teal
# se distinguen en las tres formas de daltonismo mas comunes.
# ---------------------------------------------------------------------
NARANJA <- "#D4562F"
TEAL    <- "#0093A0"
GRIS    <- "#6B7280"

tema_base <- theme_minimal(base_size = 11) +
  theme(
    plot.title       = element_text(face = "bold", size = 13),
    plot.subtitle    = element_text(color = GRIS, size = 10),
    plot.caption     = element_text(color = GRIS, size = 8, hjust = 0),
    panel.grid.minor = element_blank(),
    strip.text       = element_text(face = "bold")
  )

FUENTE <- paste("Fuente: elaboracion propia con datos de ESCALE-MINEDU y del",
                "Ministerio de Economia y Finanzas.")

# ---------------------------------------------------------------------
# Datos: primaria, gasto por alumno publicado por ESCALE y tasa de
# conclusion. Se usa el gasto de ESCALE y no el construido desde el MEF
# porque a esta altura falta la matricula publica 2001-2007, que es el
# denominador. Ver 02_datos/PENDIENTES_DATOS.txt.
# ---------------------------------------------------------------------
datos <- PANEL |>
  filter(nivel == "primaria") |>
  select(cod_dep, departamento, anio, gasto = gasto_alumno_escale,
         tco, tna) |>
  filter(!is.na(gasto) | !is.na(tco))

geo <- sf::st_read(file.path(RUTAS$crudos, "..", "geo",
                             "peru_departamental_simple.geojson"),
                   quiet = TRUE) |>
  select(cod_dep = FIRST_IDDP, geometry)

# =====================================================================
# Figura 1. Mapa del gasto por alumno, 2001 frente a 2025
# =====================================================================
mapa_datos <- datos |>
  filter(anio %in% c(2001, 2025), !is.na(gasto)) |>
  mutate(anio = factor(anio, levels = c(2001, 2025),
                       labels = c("2001", "2025")))

mapa <- geo |> inner_join(mapa_datos, by = "cod_dep")

fig1 <- ggplot(mapa) +
  geom_sf(aes(fill = gasto), color = "white", linewidth = 0.15) +
  facet_wrap(~anio) +
  # Escala logaritmica: con escala lineal el mapa de 2001 sale plano,
  # porque los valores de 2025 son un orden de magnitud mayores y se
  # comen todo el rango de color. En log se ve la variacion dentro de
  # cada anio sin perder la comparacion entre anios.
  scale_fill_gradient(low = "#F7EDE0", high = NARANJA,
                      trans = "log10",
                      name = "Soles corrientes\npor alumno\n(escala log)",
                      labels = scales::comma) +
  labs(
    title = "El gasto por alumno se multiplicó en todos los departamentos",
    subtitle = paste("Educación primaria pública, soles corrientes por alumno.",
                     "Escala logarítmica común a ambos mapas."),
    caption = FUENTE
  ) +
  tema_base +
  theme(axis.text = element_blank(), panel.grid = element_blank())

guardar(fig1, "fig01_mapa_gasto", ancho = 9, alto = 5.5)

# =====================================================================
# Figura 2. Gasto frente a resultado en el ultimo anio
# El punto de la figura: la nube es plana. Departamentos que gastan lo
# mismo obtienen resultados distintos, y los que mas gastan no son los
# que mejor resultado obtienen.
# =====================================================================
ultimo <- datos |>
  filter(anio == max(anio[!is.na(gasto) & !is.na(tco)])) |>
  filter(!is.na(gasto), !is.na(tco))

anio_ultimo <- unique(ultimo$anio)

destacar <- ultimo |>
  filter(departamento %in% c("Lima", "Loreto", "Huancavelica",
                             "Moquegua", "Ucayali", "Amazonas"))

# Correlacion, para citarla en el texto sin inventar el numero
ajuste <- cor.test(ultimo$gasto, ultimo$tco)
r2 <- unname(ajuste$estimate)^2

# El titulo no dice "mas gasto no mejora resultados", porque la pendiente
# SI es positiva. Lo que el dato sostiene es algo mas preciso y mas
# interesante: el gasto explica poco, y la dispersion vertical a igual
# gasto es grande. Eso es lo que el DEA va a medir.
fig2 <- ggplot(ultimo, aes(gasto, tco)) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE,
              color = TEAL, fill = TEAL, alpha = 0.12, linewidth = 0.6) +
  geom_point(color = NARANJA, size = 2.6, alpha = 0.85) +
  ggrepel::geom_text_repel(data = destacar, aes(label = departamento),
                           size = 3.1, color = GRIS, seed = 1,
                           min.segment.length = 0) +
  scale_x_continuous(labels = scales::comma) +
  labs(
    title = "El gasto por alumno explica poco de las diferencias entre departamentos",
    subtitle = sprintf(paste0("Educación primaria, %d. Cada punto es un departamento. ",
                              "La relación es positiva pero débil:\nr = %.2f, R² = %.2f, ",
                              "p = %.3f. A igual nivel de gasto, los resultados difieren."),
                       anio_ultimo, ajuste$estimate, r2, ajuste$p.value),
    x = "Gasto público por alumno (soles corrientes)",
    y = "Tasa de conclusión (%)",
    caption = FUENTE
  ) +
  tema_base

guardar(fig2, "fig02_dispersion", ancho = 8, alto = 5.5)

# =====================================================================
# Figura 3. Que tan lejos estan entre si los departamentos
# Se grafica la brecha entre el mejor y el peor departamento, y el
# rango intercuartil, anio por anio.
# =====================================================================
brechas <- datos |>
  filter(!is.na(tco)) |>
  group_by(anio) |>
  summarise(
    minimo = min(tco), maximo = max(tco),
    q1 = quantile(tco, 0.25), q3 = quantile(tco, 0.75),
    mediana = median(tco), .groups = "drop"
  )

fig3 <- ggplot(brechas, aes(anio)) +
  geom_ribbon(aes(ymin = minimo, ymax = maximo), fill = NARANJA, alpha = 0.15) +
  geom_ribbon(aes(ymin = q1, ymax = q3), fill = NARANJA, alpha = 0.30) +
  geom_line(aes(y = mediana), color = NARANJA, linewidth = 0.9) +
  labs(
    title = "La brecha entre departamentos se redujo, pero no desapareció",
    subtitle = paste("Tasa de conclusión en primaria. La banda clara va del",
                     "mínimo al máximo departamental;\nla oscura es el rango",
                     "intercuartil y la línea es la mediana."),
    x = NULL, y = "Tasa de conclusión (%)",
    caption = FUENTE
  ) +
  tema_base

guardar(fig3, "fig03_convergencia", ancho = 8, alto = 5)

# =====================================================================
# Figura 4. La figura que cierra el argumento del estudio
#
# Se grafica, anio por anio, cuantas veces el departamento con el valor
# mas alto supera al mas bajo, para el resultado y para el gasto.
# Si el resultado converge a 1 mientras el gasto se mantiene arriba, la
# pregunta de politica deja de ser quien logra mas y pasa a ser a que
# costo, que es exactamente lo que mide la eficiencia tecnica.
# =====================================================================
# Se usa la razon entre el percentil 90 y el 10, y no entre el maximo y
# el minimo, porque la serie publicada tiene valores sueltos claramente
# erroneos que se llevarian la figura entera. El caso mas visible es
# Tumbes en 2002, con 202 soles por alumno entre 703 en 2001 y 1353 en
# 2003: una caida al 29% seguida de un salto de 6,7 veces no es un
# movimiento economico. Con maximo y minimo ese solo dato empuja la
# razon de 2002 a 5,9x y aplasta el resto de la serie.
razon <- datos |>
  tidyr::pivot_longer(c(gasto, tco), names_to = "serie", values_to = "v") |>
  filter(!is.na(v), v > 0) |>
  group_by(serie, anio) |>
  summarise(razon = quantile(v, 0.90) / quantile(v, 0.10), .groups = "drop") |>
  mutate(serie = factor(serie, levels = c("tco", "gasto"),
                        labels = c("Tasa de conclusión",
                                   "Gasto por alumno")))

fig4 <- ggplot(razon, aes(anio, razon, color = serie)) +
  geom_hline(yintercept = 1, color = GRIS, linetype = "dashed",
             linewidth = 0.4) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.6) +
  scale_color_manual(values = c("Tasa de conclusión" = TEAL,
                                "Gasto por alumno" = NARANJA),
                     name = NULL) +
  scale_y_continuous(labels = function(x) paste0(x, "x")) +
  labs(
    title = "Los resultados se emparejaron; el gasto no",
    subtitle = paste("Razón entre el percentil 90 y el percentil 10 de los",
                     "departamentos, educación primaria.\nLa línea punteada",
                     "en 1x sería la igualdad total."),
    x = NULL, y = "Razón entre el percentil 90 y el 10",
    caption = FUENTE
  ) +
  tema_base +
  theme(legend.position = "top")

guardar(fig4, "fig04_razon_max_min", ancho = 8, alto = 5)

# ---------------------------------------------------------------------
# Cifras que el texto puede citar
# ---------------------------------------------------------------------
cat("\n===== Cifras para el manuscrito =====\n")

g <- datos |> filter(!is.na(gasto)) |> group_by(anio) |>
  summarise(mediana = median(gasto), .groups = "drop")
cat(sprintf("Gasto por alumno, mediana: %.0f soles en %d -> %.0f en %d (x%.1f)\n",
            g$mediana[1], g$anio[1], g$mediana[nrow(g)], g$anio[nrow(g)],
            g$mediana[nrow(g)] / g$mediana[1]))

cat(sprintf("Correlacion gasto-conclusion en %d: r = %.3f (p = %.3f)\n",
            anio_ultimo, ajuste$estimate, ajuste$p.value))

cat(sprintf("Brecha en la tasa de conclusion: %.1f puntos en %d -> %.1f en %d\n",
            brechas$maximo[1] - brechas$minimo[1], brechas$anio[1],
            brechas$maximo[nrow(brechas)] - brechas$minimo[nrow(brechas)],
            brechas$anio[nrow(brechas)]))

extremos <- ultimo |> arrange(desc(gasto))
cat(sprintf("En %d, el que mas gasta es %s (%.0f soles, conclusion %.1f%%)\n",
            anio_ultimo, extremos$departamento[1], extremos$gasto[1],
            extremos$tco[1]))
cat(sprintf("            y el que menos, %s (%.0f soles, conclusion %.1f%%)\n",
            extremos$departamento[nrow(extremos)],
            extremos$gasto[nrow(extremos)], extremos$tco[nrow(extremos)]))
cat(sprintf("            o sea %.1f veces mas gasto para %.1f puntos de diferencia\n",
            extremos$gasto[1] / extremos$gasto[nrow(extremos)],
            extremos$tco[1] - extremos$tco[nrow(extremos)]))

r_fin <- razon |> filter(anio == max(anio))
r_ini <- razon |> filter(anio == min(anio))
for (s in levels(razon$serie)) {
  cat(sprintf("Razon max/min de %-20s: %.1fx en %d -> %.1fx en %d\n", s,
              r_ini$razon[r_ini$serie == s], min(razon$anio),
              r_fin$razon[r_fin$serie == s], max(razon$anio)))
}

message("\nFiguras en 03_analisis/figuras/")
