# Especificación de datos

Qué se necesita para ejecutar la metodología de `04_manuscrito/overleaf/secciones/02_metodologia.tex`.

---

## 1. Estructura del panel

Unidad de observación: **departamento × nivel educativo × año**.

- **25 departamentos.** Los 24 departamentos más la Provincia Constitucional del Callao,
  con **Lima entera**, sin separar Lima Metropolitana de Lima Provincias.

  El motivo es del lado del gasto y está verificado en el portal (2026-08-02): Consulta
  Amigable entrega el devengado por Departamento (Meta) en 25 unidades, con "15: LIMA"
  completa, y su geografía por meta **no baja a provincia**. ESCALE sí separa las dos
  mitades de Lima, pero si el numerador del gasto por alumno no se puede partir, la unidad
  común son 25.

  Se descartó repartir el gasto de Lima según la participación de matrícula: eso igualaría
  por construcción el gasto por alumno de las dos mitades, que es justamente la variación
  que el modelo debería medir. Imputar sobre el insumo principal es peor que agregar los
  productos.

  El colapso lo hace `colapsar_lima()` en `02_datos/scripts/00_utils.R`, con la regla que
  corresponde a cada tipo de variable: los conteos se suman, las tasas se ponderan por
  matrícula pública, y las razones tipo alumnos por docente **no** se promedian sino que se
  reconstruyen desde sus componentes, porque la agregación correcta de M1/D1 y M2/D2 es
  (M1+M2)/(D1+D2) y no un promedio.

  La regla de dimensionalidad del DEA se cumple igual: con 3 insumos y 3 productos exige
  max(9, 18) = 18 unidades, y hay 25.
- **2 niveles:** primaria y secundaria. Se analizan por separado, no agregados.
- **Años:** ver la advertencia de la sección 5 antes de fijar el periodo.

Formato de destino: **una sola tabla larga (tidy)**, no una hoja por variable. Es decir:

| ubigeo_dep | departamento | nivel | anio | variable | valor | fuente |
|---|---|---|---|---|---|---|
| 16 | Loreto | primaria | 2015 | gasto_alumno | 3214.5 | MEF-SIAF |
| 16 | Loreto | primaria | 2015 | tna | 92.1 | ESCALE |

Con una tabla así, pasar a formato ancho para el DEA es una línea de código, y evitas los
catorce `pivot_longer` y los cuatro `merge` encadenados de la versión anterior.

Guardar cada descarga cruda **sin tocar** en `02_datos/crudos/`, con el nombre original y
la fecha de descarga. Todo lo procesado va a `02_datos/procesados/`.

---

## 2. Variables producto (2 en la frontera, 1 en robustez)

> **Actualizado el 2026-08-02 tras medir la cobertura real de ESCALE.** La frontera usa
> **`tna` y `tco`**, que cubren 2001-2025 completos. Los aprendizajes **no** entran como
> tercer producto: la serie departamental arranca en 2007 en primaria y en 2015 en
> secundaria, así que exigirla habría partido el panel y obligado a estimar cada nivel
> sobre periodos distintos, con lo que los puntajes dejarían de ser comparables entre
> niveles. Entran como ejercicio de robustez. Ver `crudos/FUENTES.md`, sección B.1.


Salen todas de ESCALE, `https://escale.minedu.gob.pe/` → *Magnitudes* o *Indicadores*.

| Variable | Definición | Unidad | Desagregación necesaria |
|---|---|---|---|
| `tna` | Tasa neta de asistencia. Población del grupo etario normativo que asiste al nivel, sobre población total del grupo | % | departamento, nivel, año |
| `tco` | Tasa de conclusión oportuna. Población que culmina el nivel en la edad normativa, sobre población del grupo etario | % | departamento, nivel, año |
| `apre_mat`, `apre_lec` | % de estudiantes en nivel satisfactorio en Matemática y en Lectura | % | departamento, grado evaluado, año |

Complemento opcional: `tnm`, tasa neta de matrícula, como alternativa a `tna` en el ejercicio
de robustez. Si la descargas, que sea del mismo módulo y en la misma pasada.

Los resultados de aprendizaje vienen de la Unidad de Medición de la Calidad Educativa,
`http://umc.minedu.gob.pe/`, sección de evaluaciones y bases de datos. Descargar de ahí y
no de reportes agregados en PDF.

---

## 3. Variables insumo (1 en la frontera, 2 en la segunda etapa)

> **Actualizado el 2026-08-03 tras estimar.** La frontera usa **solo `gasto_alumno`**.
> `alum_docente` e `infra` pasan a la segunda etapa.
>
> Con tres insumos y dos productos, el 54% de los departamentos de primaria y el 58% de
> los de secundaria quedaban empatados exactamente en la frontera, con una desviación de
> los puntajes de 0,013. Así el objetivo (ii), determinar si las diferencias son
> significativas, no tiene contenido. Con un insumo los empates bajan a 31% y 20%.
>
> Además hay una razón conceptual: **el gasto por alumno ya contiene a los otros dos**,
> porque los docentes se pagan y la infraestructura se construye con ese presupuesto.
> Incluirlos aparte cuenta el mismo recurso dos y tres veces.
>
> Ojo con la orientación: `alum_docente` entra como **docentes por cada 100 alumnos**.
> Usado al derecho estaría invertido, porque más alumnos por docente es menos recurso,
> y el DEA supone que más insumo permite producir al menos lo mismo.


| Variable | Definición | Unidad | Fuente |
|---|---|---|---|
| `gasto_alumno` | Gasto devengado en el nivel, por alumno matriculado, en soles constantes de 2021 | S/ | MEF (numerador) + ESCALE (denominador) |
| `alum_docente` | Promedio de alumnos por docente en el nivel | ratio | ESCALE |
| `infra` | Índice sintético de infraestructura y servicios (ver abajo) | 0 a 100 | ESCALE |

### 3.1 Gasto: cómo extraerlo

Portal: **Consulta Amigable del MEF**, `https://apps5.mineco.gob.pe/transparencia/`
→ *Consulta de Ejecución del Gasto*.

Filtros a aplicar, en este orden:

1. **Año** (uno por consulta).
2. **Departamento (Meta)**, no "Departamento (Pliego)". Esta distinción importa: el pliego
   indica quién ejecuta, la meta indica dónde se ejecuta. Para eficiencia territorial
   necesitas la segunda.
3. **Función 22: Educación**.
4. **División funcional 047: Educación básica**.
5. **Grupo funcional**: `0105 Educación primaria` y `0106 Educación secundaria`, por separado.

Campos a guardar: **PIA, PIM, Devengado y Girado**. Se usa el **Devengado** como insumo, pero
PIM y Devengado juntos dan la tasa de ejecución presupuestal, que es una variable de contexto
útil y que ya usabas en la figura de ejecución.

Nota sobre los tres niveles de gobierno: al filtrar por función y grupo funcional sin
restringir el nivel de gobierno, la consulta ya agrega Gobierno Nacional, Regional y Local.
Verifica que el total nacional cuadre antes de desagregar.

### 3.2 Denominador de matrícula

Matrícula total por departamento, nivel y año, desde ESCALE, módulo *Magnitudes* →
*Matrícula*. Importante: usar **matrícula en gestión pública**, no la total, porque el gasto
del numerador es exclusivamente público. Mezclarlas subestima el gasto por alumno de forma
sistemática en los departamentos con más oferta privada, es decir Lima y Callao, que son
justamente los que suelen salir eficientes.

### 3.3 Deflactor

Índice de precios al consumidor, de BCRPData, `https://estadisticas.bcrp.gob.pe/`.
Descargar la serie anual y reindexar a base 2021 = 100. Guardar la serie en
`02_datos/crudos/` como archivo aparte, para que el deflactado sea reproducible y auditable.

### 3.4 Componentes del índice `infra`

Los cuatro se descargan de ESCALE, por departamento y año:

- % de locales escolares públicos en buen estado
- % de locales escolares públicos con los tres servicios básicos (agua, desagüe, electricidad)
- % de instituciones educativas con acceso a internet
- número de alumnos por computadora para uso pedagógico

Se combinan por componentes principales, se retiene el primer componente y se reescala a
`[0, 100]`. El cuarto entra con signo invertido, porque más alumnos por computadora es peor.

---

## 4. Factores no discrecionales (8)

No entran a la frontera. Entran a la regresión truncada de la segunda etapa. Todos a nivel
**departamental y anual**, sin desagregar por nivel educativo.

| Variable | Fuente | Dónde |
|---|---|---|
| `pobreza` | INEI, Informe Técnico de Pobreza Monetaria (anual) | `https://www.inei.gob.pe/` → Biblioteca virtual |
| `ruralidad` | ESCALE, % de IIEE públicas en área rural | Padrón / Censo Educativo |
| `doc_titulados` | ESCALE, % de docentes con título pedagógico | Magnitudes → Docentes |
| `desnutricion` | INEI, ENDES. Desnutrición crónica en menores de 5 años, patrón OMS | Informe principal ENDES |
| `trabajo_infantil` | INEI, ENAHO. % de 5 a 17 años que trabaja | Microdatos ENAHO |
| `analfabetismo` | INEI, ENAHO. Tasa en población de 15 años a más | Sistema de información regional |
| `pbi_pc` | INEI, PBI departamental real per cápita | Cuentas Nacionales, PBI por departamentos |
| `gasto_infra` | MEF, gasto devengado en infraestructura educativa | Ya descargado; ver abajo |

### 4.1 Por qué la infraestructura es un factor de contexto y no un insumo

El gasto en infraestructura educativa (programa 061 antes de 2009, grupo funcional 0010
desde 2009) pertenece a educación básica pero el MEF no lo reparte entre niveles, y se
verificó en el portal que **no existe ninguna dimensión que permita repartirlo**. Lo único
que insinúa el nivel es el nombre del proyecto, y sobre los 1 477 proyectos de 2024 solo
identifica sin ambigüedad el **25,2%** del monto; el 15,2% corresponde a locales integrados
que atienden varios niveles a la vez, de modo que la ambigüedad es del objeto y no de la
redacción. El detalle está en `crudos/GUIA_DESCARGA.md`, sección A.2.1.

Decisión (2026-08-02): **no entra como insumo de la frontera, entra como regresor en la
regresión truncada de la segunda etapa.** Además de evitar imputar el 75% del monto, esto
corrige un problema independiente de los datos: es gasto de capital cuyo rendimiento es
plurianual, y como insumo de una frontera anual penalizaría al departamento que construyó
ese año frente al que construyó cinco años antes y ya solo cosecha el resultado.

Nota operativa: Consulta Amigable no lista los departamentos sin ejecución, así que la
ausencia de una fila significa cero y no dato faltante. `02_limpiar.R` completa la rejilla
con ceros, pero solo en los años efectivamente descargados.

Para `trabajo_infantil` y `analfabetismo`, si no quieres procesar microdatos de ENAHO, el
Sistema de Información Regional para la Toma de Decisiones del INEI publica ambos ya
agregados por departamento y año.

---

## 5. Advertencias que condicionan el periodo

Estas tres cosas conviene resolverlas **antes** de empezar a descargar, porque determinan
cuántos años tiene el panel.

**5.1 El clasificador presupuestal cambió en 2009.** El Clasificador Económico del Gasto se
modificó con la reforma del Sistema Nacional de Presupuesto, de modo que las series de gasto
anteriores y posteriores no son directamente comparables. Además, la desagregación por
departamento en Consulta Amigable es sólida desde 2007 en adelante y más frágil antes. Un
panel 2000-2025 obliga a empalmes que el jurado puede cuestionar.

**5.2 Los resultados de aprendizaje tienen huecos.** La Evaluación Censal de Estudiantes no
se aplicó todos los años, cambió de grados evaluados a lo largo del periodo y se interrumpió
durante la pandemia. Verifica en el portal de la UMC exactamente qué años y qué grados hay
disponibles antes de fijar el periodo, porque esta es la variable que más restringe el panel.

**5.3 La cola del panel no está pareja.** El periodo llega a 2025, pero las fuentes no
terminan todas en el mismo año. El gasto del MEF sí cubre 2025, porque es un ejercicio
presupuestal cerrado. Los indicadores del INEI se publican con rezago y varios pueden
detenerse en 2024. Los aprendizajes son el caso más incierto de los tres. **Anota el último
año real de cada fuente en `FUENTES.md` conforme descargues**, y deja que el informe de
validación reporte los huecos; no rellenes nada a mano ni recortes el periodo por
adelantado. Si al final resulta que la frontera solo es estimable hasta 2024, esa es una
conclusión del informe, no un supuesto de partida.

**5.4 Decisión tomada.** El periodo es **2000-2025** y el empalme se declara
como limitación. La metodología ya está ajustada en consecuencia
(`02_metodologia.tex`, subsección "Tratamiento del cambio de clasificador presupuestal"
y sección de limitaciones). El tratamiento acordado es:

1. Reagrupar las partidas anteriores a 2009 hacia las categorías del clasificador vigente,
   con una **tabla de correspondencia documentada** que va al anexo. Hay que construirla
   explícitamente, no improvisarla al vuelo en el script.
2. Incluir una **indicadora de subperiodo** post-2009 en la regresión truncada, para que el
   salto contable quede absorbido ahí y no en los factores de contexto.
3. Estimar el **Malmquist dos veces**: sobre 2000-2025 y sobre el subperiodo homogéneo
   2009-2025. Solo se interpreta como cambio tecnológico lo que conserva signo y
   significancia en ambas.

Consecuencia práctica para la descarga: el gasto 2000-2008 y el gasto 2009-2025 son dos
extracciones distintas, con clasificadores distintos, y hay que guardarlas en archivos
separados en `crudos/`. No mezclarlas en un solo archivo.

---

## 6. Conjunto mínimo para empezar

Si quieres tener algo corriendo pronto, con esto ya se estima la frontera completa:

1. Gasto devengado por departamento, nivel y año.
2. Matrícula pública por departamento, nivel y año.
3. `tna` y `tco`.
4. `alum_docente`.
5. Serie de IPC para deflactar.

Con eso son 2 insumos y 2 productos, que con 25 unidades cumple holgadamente el requisito de
dimensionalidad. Los aprendizajes, el índice de infraestructura y los siete factores no
discrecionales se agregan después, sin rehacer nada.

---

## 7. Convención de archivos

```
02_datos/
├── crudos/                          intocable, tal como se descargó
│   ├── mef_gasto_2009.csv
│   ├── ...
│   ├── escale_matricula_publica.xlsx
│   ├── escale_indicadores.xlsx
│   ├── umc_ece.xlsx
│   ├── bcrp_ipc.csv
│   └── inei_contexto.xlsx
├── procesados/
│   ├── panel_largo.rds             la tabla tidy de la sección 1
│   └── panel_dea.rds               formato ancho, listo para el DEA
└── scripts/
    ├── 01_importar.R
    ├── 02_limpiar.R
    ├── 03_construir_panel.R
    ├── 04_dea_bootstrap.R
    ├── 05_malmquist.R
    ├── 06_determinantes.R
    └── 07_figuras_tablas.R
```

Un archivo crudo por fuente y por descarga. Nombres en minúsculas, sin espacios ni tildes,
con la fuente como prefijo. Registrar en un `crudos/FUENTES.md` la URL exacta y la fecha de
cada descarga, porque los portales del MEF y del INEI revisan cifras hacia atrás y sin esa
bitácora los resultados dejan de ser replicables.
