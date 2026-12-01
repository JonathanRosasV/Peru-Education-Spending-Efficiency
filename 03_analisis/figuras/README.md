# Figuras de contexto

Las genera `02_datos/scripts/08_mapas.R`. Se regeneran corriendo ese script; no se
editan a mano.

Las cuatro cuentan una sola historia, pensada para la sección de planteamiento del
problema: el gasto por alumno se multiplicó y se volvió **más** desigual entre
departamentos, mientras los resultados se emparejaron. La pregunta de política dejó de
ser quién logra más y pasó a ser a qué costo, que es exactamente lo que mide la
eficiencia técnica.

| Figura | Qué muestra |
|---|---|
| `fig01_mapa_gasto.png` | Gasto por alumno en 2001 y 2025, escala logarítmica común |
| `fig02_dispersion.png` | Gasto frente a tasa de conclusión en 2025 |
| `fig03_convergencia.png` | Recorrido de la tasa de conclusión, mínimo, cuartiles y mediana |
| `fig04_razon_max_min.png` | Razón p90/p10 del gasto y del resultado, año por año |

## Cifras para citar en el texto

Todas salen del propio script, que las imprime al terminar. No transcribir a mano.

- Gasto por alumno, mediana departamental: **S/ 524 en 2001 a S/ 5 107 en 2025**, o sea
  9,7 veces en soles corrientes. Sin deflactar: falta el IPC del BCRP.
- Brecha en la tasa de conclusión: **44,8 puntos en 2001 a 7,4 puntos en 2025**.
- Razón p90/p10, tasa de conclusión: **1,5x a 1,1x**. Del gasto: **1,5x a 2,2x**.
- Correlación entre gasto y conclusión en 2025: **r = 0,38, R² = 0,14, p = 0,061**.
  Positiva, débil y no significativa al 5%.
- El caso que resume todo: **Moquegua gasta 2,9 veces lo que Callao** (S/ 9 310 contra
  S/ 3 228) para una tasa de conclusión 2,7 puntos mayor (99,4% contra 96,8%).

## Dos advertencias sobre estas figuras

**El gasto es el que publica ESCALE, no el construido desde el MEF.** Se usa ese porque
falta la matrícula pública 2001-2007, que es el denominador del nuestro. Ver
`02_datos/PENDIENTES_DATOS.txt`. Cuando esa pieza aparezca, conviene rehacer las figuras
con el gasto propio y contrastar.

**Está en soles corrientes.** El crecimiento de 9,7 veces mezcla aumento real con
inflación. En cuanto esté el IPC del BCRP hay que deflactar, porque tal como está la
cifra sobreestima el esfuerzo fiscal real.

## Lima aparece en blanco en el mapa de 2001

No es un error de la figura. ESCALE no publica gasto por alumno para **Lima Provincias**
entre 2001 y 2006, y `colapsar_lima()` devuelve `NA` cuando falta una de las dos mitades
en vez de sumar solo la que existe, porque eso subestimaría a Lima justo en los años
iniciales de la serie. Son 6 de 25 años, solo para esa variable y solo en Lima.

Cuando se construya el gasto por alumno desde el MEF, con la matrícula propia, este hueco
desaparece: el MEF sí entrega Lima entera desde el inicio.

## Anomalía detectada en la fuente

La serie de gasto por alumno de ESCALE tiene al menos un valor claramente erróneo:
**Tumbes en 2002 registra S/ 202 por alumno**, entre S/ 703 en 2001 y S/ 1 353 en 2003.
Una caída al 29% seguida de un salto de 6,7 veces no es un movimiento económico.

Por eso `fig04` usa la razón entre el percentil 90 y el 10 y no entre el máximo y el
mínimo: con máximo y mínimo ese único dato empuja la razón de 2002 a 5,9x y aplasta
visualmente el resto de la serie.

Conviene barrer la serie completa buscando saltos interanuales de esta magnitud antes de
usarla en la estimación.
