# Límites geográficos

Capas para los mapas del manuscrito. **No se editan**, igual que los datos crudos.

| Archivo | Unidades | Campo clave | Uso |
|---|---|---|---|
| `peru_departamental_simple.geojson` | 25 | `FIRST_IDDP` (ubigeo 2 dígitos) | Mapas del panel |
| `peru_provincial_simple.geojson` | 197 | `FIRST_IDPR` (ubigeo 4 dígitos) | Contexto y detalle |

## Procedencia

Descargado el 2026-08-03 de `github.com/juaneladio/peru-geojson`, que redigitaliza la
cartografía censal del INEI y la simplifica para uso web. La versión simplificada basta
para mapas de manuscrito; si se necesita precisión cartográfica, la fuente primaria es
el **IGN** o la cartografía censal del **INEI**.

## Por qué 25 departamentos y no 26

La capa departamental trae Lima como una sola unidad, que es exactamente la desagregación
del panel. Coincide con lo que entrega el MEF y evita tener que disolver polígonos.
Ver `02_datos/ESPECIFICACION_DATOS.md`, sección 1.

El campo `FIRST_IDDP` es el ubigeo de dos dígitos, así que cruza directo contra `cod_dep`
de `00_utils.R` sin pasar por nombres, que es lo que conviene: los nombres traen tildes
inconsistentes (`Áncash` y `Ancash` conviven entre fuentes).

## Nota sobre la proyección

Los archivos vienen en coordenadas geográficas (EPSG:4326). Para mapas del Perú conviene
reproyectar a una proyección de área equivalente antes de calcular superficies. Para un
mapa de coropletas, que es el uso acá, no hace falta.
