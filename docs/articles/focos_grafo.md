# Focos de transmisión con el grafo de enlaces espacio-temporales

[English version](https://fdzul.github.io/densnv/articles/graph_foci.md)

## Introducción

Dos casos de dengue están enlazados cuando están lo bastante cerca en el
espacio y en el tiempo para que uno haya infectado al otro a través del
mosquito: a 400 m o menos, el rango de vuelo de *Aedes aegypti*, y con
21 días o menos entre sus inicios de síntomas, los periodos de
incubación intrínseco y extrínseco. Es la misma regla de la prueba de
Knox.

Si el caso A está enlazado con B, y B con C, los tres pertenecen a la
misma **cadena de transmisión**, aunque A y C estén a más de 400 m o 21
días.
[`mp_graph_foci()`](https://fdzul.github.io/densnv/reference/mp_graph_foci.md)
construye un grafo con los casos como vértices y los enlaces como
aristas, y toma cada componente conexa del grafo como una cadena. Una
cadena con al menos `min_cases` casos es un **foco de transmisión**. Con
la ventana de transmisión activa (los últimos 28 días hasta la fecha de
referencia), cada foco recibe un estado:

| estado | significado | color |
|:---|:---|:---|
| Foco activo | Todos sus casos iniciaron en la ventana: es un foco nuevo | Rojo |
| Foco persistente | Tiene casos en la ventana, pero empezó antes | Naranja |
| Foco inactivo | No tiene casos en la ventana | Gris |

### En qué se distingue de las otras funciones espacio-temporales

| función | pregunta | método |
|:---|:---|:---|
| denhotspots::transmission_chains_map() | ¿Hay interacción espacio-temporal y dónde están los enlaces? | Prueba de Knox global; dibuja cada par enlazado |
| densnv::mp_graph_foci() | ¿Qué cadenas forman los casos enlazados y cuáles siguen activas? | Componentes conexas del grafo de enlaces (enlace simple) |
| densnv::mp_active_foci() | ¿Dónde están hoy los focos activos y qué manzanas hay que tratar? | DBSCAN o ST-DBSCAN (densidad), Knox por foco, Rt y escenario |

El enlace es transitivo, así que las cadenas pueden crecer: con un año
completo de casos en una localidad endémica, muchas cadenas se unen en
un solo foco grande.
[`mp_graph_foci()`](https://fdzul.github.io/densnv/reference/mp_graph_foci.md)
muestra la historia de cada foco (cuándo empezó, cuánto duró y si sigue
activo). Para separar los focos del momento y decidir dónde actuar, usa
[`mp_active_foci()`](https://fdzul.github.io/densnv/reference/mp_active_foci.md).

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`densnv`](https://github.com/fdzul/densnv)`)`

## Datos

El ejemplo usa `sim_dengue`, una base simulada del paquete
**denhotspots** con la estructura de la base geocodificada del SINAVE
(zona metropolitana de Guadalajara, 2019–2024). Solo se usan los casos
de 2024. Las columnas necesarias son:

| columna | uso |
|:---|:---|
| long, lat | Coordenadas del domicilio (EPSG:4326) |
| ESTATUS_CASO | Estatus del caso: 1 probable, 2 confirmado, 3 descartado |
| FEC_INI_SIGNOS_SINT | Fecha de inicio de síntomas |

\
`x`` ``<-`` `[`subset`](https://rdrr.io/r/base/subset.html)`(``denhotspots``::`[`sim_dengue`](https://fdzul.github.io/denhotspots/reference/sim_dengue.html)`, ``ANO`` ``==`` ``2024``)`\
[`nrow`](https://rdrr.io/r/base/nrow.html)`(``x``)`\
`#> [1] 1680`\
[`table`](https://rdrr.io/r/base/table.html)`(``x``$``ESTATUS_CASO``)`\
`#> `\
`#>    1    2 `\
`#> 1039  641`

## Argumentos

| argumento | por defecto | significado |
|:---|:---|:---|
| cve_edo, locality | NULL, NULL | Estado y localidad cuyos casos se usan (NULL: todos los casos) |
| case_status | c(1, 2) | Casos probables (1) y confirmados (2) |
| spatial_scale | 400 | Distancia máxima entre casos enlazados (m) |
| temporal_scale | 21 | Tiempo máximo entre los inicios de casos enlazados (días) |
| active_transmission_days | 28 | Ventana de transmisión activa hasta ref_date (días) |
| min_cases | 3 | Casos mínimos de una cadena para ser foco |
| buffer_m | 200 | Área de control alrededor de los casos de cada foco (m) |
| ref_date | NULL | Fecha de referencia (NULL: última fecha de inicio) |
| map_engine | “mapgl” | “mapgl”, “leaflet” o “mapview” |

Con datos del SINAVE, `cve_edo` y `locality` seleccionan los casos de un
estado o de una localidad (por ejemplo `cve_edo = "14"` y
`locality = c("Guadalajara", "Zapopan", "Tlaquepaque", "Tonala")`). La
base simulada ya corresponde a una sola área, por eso aquí
`cve_edo = NULL`.

## Focos de 2024

\
`res`` ``<-`` `[`mp_graph_foci`](https://fdzul.github.io/densnv/reference/mp_graph_foci.md)`(``geocoded_dataset ``=`` ``x``,`\
`                     cve_edo ``=`` ``NULL``,`\
`                     case_status ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``1``, ``2``)``,`\
`                     spatial_scale ``=`` ``400``,`\
`                     temporal_scale ``=`` ``21``,`\
`                     active_transmission_days ``=`` ``28``,`\
`                     min_cases ``=`` ``3``,`\
`                     buffer_m ``=`` ``200``,`\
`                     map_engine ``=`` ``"mapgl"``,`\
`                     print_map ``=`` ``FALSE``)`

El resumen da la fecha de referencia, el número de casos, enlaces,
cadenas y focos, y los focos por estado:

\
`res``$``summary`\
`#>     ref_date spatial_scale temporal_scale active_transmission_days case_status`\
`#> 1 2024-12-30           400             21                       28         1,2`\
`#>   cases links chains foci active persistent inactive cases_in_foci`\
`#> 1  1680  4272    514   89      3          9       77          1112`

De los 1680 casos, 1112 (66%) pertenecen a alguno de los 89 focos. Al
30/12/2024 hay 3 focos activos (nuevos), 9 persistentes y 77 inactivos.

`foci_table` describe cada foco. Los más grandes:

\
`ft`` ``<-`` ``res``$``foci_table`\
[`head`](https://rdrr.io/r/utils/head.html)`(``ft``[`[`order`](https://rdrr.io/r/base/order.html)`(``-``ft``$``n_cases``)``, ``]``, ``10``)`\
`#>    focus n_cases first_onset last_onset duration_days cases_in_window`\
`#> 5      5     237  2024-06-04 2024-12-23           203            TRUE`\
`#> 12    12     158  2024-07-03 2024-12-24           175            TRUE`\
`#> 14    14     145  2024-07-08 2024-12-21           167            TRUE`\
`#> 22    22     129  2024-07-25 2024-12-10           139            TRUE`\
`#> 23    23      84  2024-07-29 2024-12-13           138            TRUE`\
`#> 33    33      32  2024-08-14 2024-11-14            93           FALSE`\
`#> 7      7      11  2024-06-18 2024-08-01            45           FALSE`\
`#> 61    61       9  2024-09-29 2024-11-18            51           FALSE`\
`#> 2      2       8  2024-04-15 2024-05-22            38           FALSE`\
`#> 18    18       8  2024-07-17 2024-10-08            84           FALSE`\
`#>    started_in_window     focus_status`\
`#> 5              FALSE Foco persistente`\
`#> 12             FALSE Foco persistente`\
`#> 14             FALSE Foco persistente`\
`#> 22             FALSE Foco persistente`\
`#> 23             FALSE Foco persistente`\
`#> 33             FALSE    Foco inactivo`\
`#> 7              FALSE    Foco inactivo`\
`#> 61             FALSE    Foco inactivo`\
`#> 2              FALSE    Foco inactivo`\
`#> 18             FALSE    Foco inactivo`

`duration_days` cuenta los días de calendario del primer al último
inicio de síntomas, ambos incluidos. La duración de los focos por
estado:

\
[`aggregate`](https://rdrr.io/r/stats/aggregate.html)`(``duration_days`` ``~`` ``focus_status``, data ``=`` ``ft``,`\
`          FUN ``=`` ``function``(``d``)`` `[`c`](https://rdrr.io/r/base/c.html)`(``foci ``=`` `[`length`](https://rdrr.io/r/base/length.html)`(``d``)``, median ``=`` `[`median`](https://rdrr.io/r/stats/median.html)`(``d``)``, max ``=`` `[`max`](https://rdrr.io/r/base/Extremes.html)`(``d``)``)``)`\
`#>       focus_status duration_days.foci duration_days.median duration_days.max`\
`#> 1      Foco activo                  3                   14                26`\
`#> 2    Foco inactivo                 77                   19                93`\
`#> 3 Foco persistente                  9                  138               203`

## Mapa

El mapa muestra solo los focos, sus enlaces y sus casos, coloreados por
el estado del foco. Los casos fuera de focos no se dibujan, así el mapa
sigue siendo ligero con muchos casos. La imagen muestra el mapa como se
abre. En R el mapa es interactivo: cada capa se puede encender y apagar,
su leyenda va con ella, y cada caso y cada foco tienen una ventana
emergente.

\
`res``$``map`

![plot of chunk mapa](figures/grafo-mapa-1.png)

plot of chunk mapa

## Cómo leer el resultado

1.  **Foco activo (rojo).** Todos sus casos iniciaron en los últimos 28
    días. Es un foco nuevo, y ahí el control tiene más que ganar.
2.  **Foco persistente (naranja).** Todavía tiene casos en la ventana,
    pero empezó antes. La transmisión lleva semanas; conviene revisar
    qué control se hizo y por qué no la detuvo.
3.  **Foco inactivo (gris).** Ningún caso en los últimos 28 días. Es
    historia: sirve para ver dónde hubo transmisión, no para planear el
    control de hoy.

Un solo foco persistente que cubre casi toda la ciudad significa que las
cadenas del año se unieron. En ese caso, corre
[`mp_active_foci()`](https://fdzul.github.io/densnv/reference/mp_active_foci.md)
para separar los focos de los últimos 28 días.

## Otros motores de mapa

\
`res_leaflet`` ``<-`` `[`mp_graph_foci`](https://fdzul.github.io/densnv/reference/mp_graph_foci.md)`(``x``, cve_edo ``=`` ``NULL``, map_engine ``=`` ``"leaflet"``)`\
`res_mapview`` ``<-`` `[`mp_graph_foci`](https://fdzul.github.io/densnv/reference/mp_graph_foci.md)`(``x``, cve_edo ``=`` ``NULL``, map_engine ``=`` ``"mapview"``)`
