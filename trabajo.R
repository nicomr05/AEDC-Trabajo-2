#' ---
#' title: \textbf{Trabajo Datos Faltantes}
#' subtitle: Tema 1, MITECO
#' author: [S. E. Elizabet, M. R. Nicolás]
#' date: \today
#' fontsize: 10pt
#' fig_width: 0.65\textwidth
#' fig_height: 6
#' fig_caption: true
#' highlight: tango
#' header-includes:
#' - \usepackage{fvextra}
#' - \DefineVerbatimEnvironment{Highlighting}{Verbatim}{breaklines,commandchars=\\\{\}}
#' - \RecustomVerbatimEnvironment{verbatim}{Verbatim}{breaklines}
#' output:
#'   pdf_document:
#'     latex_engine: pdflatex
#'     number_sections: yes
#'     toc: yes
#'     toc_depth: 2
#'     df_print: tibble  # print.data.frame(default)/kable/tibble
#' ---
#'
#' ```{r setup, include=FALSE}
#' knitr::opts_chunk$set(
#'    echo=FALSE,
#'    message = FALSE,
#'    warning = FALSE,
#'    width = 120,
#'    fig.width = 6,
#'    fig.height = 4.5,
#'    out.width = "75%",
#'    fig.align = "center",
#'    comment = NA,
#'    tidy = TRUE,
#'    tidy.opts = list(width.cutoff=75),
#'    knit=FALSE
#' )
#' knitr::spin(
#'    "trabajo.R",
#'    format = "Rmd",
#'    knit = FALSE
#' )
#' ```
#'
#' ````{r}
#' library(mice, warn.conflicts = FALSE)
#' library(naniar, warn.conflicts = FALSE)
#' library(tibble, warn.conflicts = FALSE)
#'
#' source("miteco.R")
#' ````
#'
#'
#' \newpage
#'
#' # Introducción y objetivo
#'
#' Los mecanismos de identificación del tipo de datos faltantes son herramientas
#' que resultan muy útiles en muchos trabajos reales en los que se aplica la
#' estadística.
#' El objetivo de este trabajo es hacer tanto una exploración de los datos como
#' un análisis de datos faltantes, indicando si el mecanismo de ausencia es MCAR,
#' MAR o MNAR.
#'
#'
#' # Datos
#'
#' Los datos que utilizaremos en este trabajo contienen información sobre mediciones
#' para evaluar la calidad del aire en diferentes puntos de muestreo. En nuestro
#' caso, utilizaremos únicamente las mediciones de arsénico (As) del 2022 y 2023.
#' Estos datos son públicos y se pueden obtener en la sección
#' [**Datos de Calidad del Aire**](https://www.miteco.gob.es/es/calidad-y-evaluacion-ambiental/temas/atmosfera-y-calidad-del-aire/evaluacion-y-datos-de-calidad-del-aire/datos.html)
#' en la página web del MITECO.
#'
#' El proceso de descarga, importación y preparación de los datos se encuentra
#' documentado en el archivo `miteco.R`, que genera el conjunto `diario_as`
#' utilizado en este análisis.
#'
#' Al cargar los datos por primera vez pudimos observar que los datos contenían
#' 38 variables de tipo `chr` para identificar cada una de las mediciones, de las
#' cuales las 31 variables llamadas `DXX` corresponden a cada uno de los días del
#' mes.
#' Debido a esto, la variable `D31` tendrá un nulo en los meses que tengan 30 días.
#' De manera similar, en febrero habrá nulos en los días 30 y 31, además de el 29
#' en años bisiestos.
#' Es decir, que todas las ausencias son reales, pero estas últimas que tratamos
#' son sistemáticas, por la forma de guardar los datos. El resto de ausencias son
#' intrínsecas a los datos.
#' Dado que la falta de estos valores se da únicamente por la forma de guardar los
#' datos, decidimos convertir las 31 variables en una columna `valor` (de tipo
#' `numeric`) y crear a su vez una columna `fecha` (de tipo `Date`) a partir de
#' los valores de `ANNO`, `MES` y `DXX`, de manera que se eliminan los días
#' que no existen.
#'
#' Además, hemos incorporado la metainformación oficial de las estaciones proporcionada
#' por el MITECO para cada año, relacionándola con las mediciones mediante el código
#' de estación.
#' De esta forma, disponemos de los nombres de las estaciones, comunidades
#' autónomas, provincias y municipios, así como su tipo de estación,
#' tipo de área y zona.
#' También hemos conservado las fechas de alta y baja de las estaciones para comprobar
#' más adelante si algunas ausencias pueden estar relacionadas con sus períodos de actividad.
#' De hecho, 17 de las filas de la tabla contenían filas con `valor` a nulo, en
#' las que se cumplía que `fecha` > `fecha_fin`, por lo que las eliminamos también.
#'
#' Haciendo `colMeans()` podemos identificar que, las ausencias no aparecen únicamente en
#' `valor`, sino también en `fecha_fin`, que indica la fecha de baja
#' de las estaciones cuando consta.
#' Como las ausencias en `fecha_fin` se deben principalmente a estaciones
#' que aún no han sido dadas de baja, conocemos su causa y no las
#' incluiremos en el análisis de patrones de ausencia.
#' Sin embargo, conservamos estas fechas en `diario_as`, ya que pueden
#' ayudar a explicar algunas ausencias de mediciones.
#' Para el análisis creamos `diario_as_final`, excluyendo las fechas
#' administrativas.
#'
#' ````{r}
#' colMeans(is.na(diario_as))[c("valor", "fecha_fin")]
#' # Excluimos las fechas administrativas para el análisis de patrones
#' diario_as_final <- diario_as[1:13]
#' ````
#'
#' Además, convertimos las variables `provincia`, `municipio`, `estacion`,
#' `punto_muestreo` `tipo_estacion`, `tipo_area` y `zona` a `factor`.
#'
#'
#' ## Diccionario de variables
#' A continuación se muestra una tabla de guía para las variables del *tibble*
#' `diario_as`.
#'
#' | **Variable** | **Descripción** |
#' |:---|:---|
#' | `provincia` | Código INE de la provincia (2 dígitos, p. ej. 15 = A Coruña, 28 = Madrid). |
#' | `municipio` | Código INE del municipio dentro de la provincia (3 dígitos). Para identificarlo del todo hay que combinarlo con `provincia`. |
#' | `estacion` | Número de la estación de medición dentro del municipio. Una estación es una caseta con varios equipos. |
#' | `punto_muestreo` | Identificador del equipo concreto. Suele tener la forma `códigoEstación_magnitud_técnica`: provincia + municipio + estación, el contaminante y un código del método de análisis. Una estación puede tener varios puntos. |
#' | `fecha` | Fecha en la que se realizó la observación. |
#' | `valor` | Concentración media diaria del arsénico. Se mide en $ng / m^3$. |
#' | `nombre_estacion` | Nombre oficial de la estación de medición. |
#' | `nombre_ccaa` | Comunidad autónoma donde se encuentra la estación. |
#' | `nombre_prov` | Nombre de la provincia. |
#' | `nombre_mun` | Nombre del municipio. |
#' | `tipo_estacion` | Tipo de estación según la fuente predominante: tráfico, industrial o fondo. |
#' | `tipo_area` | Clasificación del entorno: urbano, suburbano o rural. |
#' | `zona` | Caracterización del entorno de la estación. |
#' | `fecha_inicio` | Fecha de alta de la estación. |
#' | `fecha_fin` | Fecha de baja de la estación, cuando consta. |
#'
#'
#'
#' # Distribución de los valores y nulos
#'
#' Comenzaremos mostrando las estadísticas generales del valor medio de la
#' concentración diaria de arsénico:
#'
#' ````{r}
#' summary(diario_as_final$valor)
#' glimpse(diario_as_final)
#' ````
#'
#' La variable de estudio `valor` tiene, por tanto, un rango de valores entre 0
#' y 33, con media 0.5571 y mediana 0.33.
#' Además, cuenta con 61233 nulos.
#'
#' Si mostramos la distribución de los valores de la misma, observamos que
#' efectivamente, la mayoría de valores se encuentran entorno al 0.
#'
#' ````{r}
#' hist(diario_as_final$valor,
#'   breaks = "FD", col = "black", main = "Arsénico observado",
#'   xlab = "Concentración de arsénico", ylab = "Frecuencia", freq = TRUE
#' )
#' ````
#'
#'
#' # Conclusiones
#'
#' En este trabajo hemos analizado las ausencias en las mediciones
#' diarias de arsénico publicadas por el MITECO para 2022 y 2023.
#' De las 84090 observaciones estudiadas, 61233 presentan valores
#' ausentes, lo que representa aproximadamente el 72.82 %.
#'
#' La exploración muestra que las ausencias no se distribuyen
#' de manera uniforme. Existen diferencias importantes entre
#' provincias, municipios y puntos de muestreo, así como según
#' el tipo de estación y su entorno. Por ejemplo, las estaciones
#' de fondo presentan un 75 % de ausencias, frente al 66.8 %
#' de las estaciones de tráfico.
#'
#' En cambio, los porcentajes mensuales y anuales son relativamente
#' similares, sin que se observe una tendencia temporal clara.
#' También encontramos que los intervalos más frecuentes entre
#' mediciones consecutivas son de 1, 2 y 6 días, lo que sugiere
#' la posible existencia de distintas periodicidades de muestreo.
#'
#' Respecto al mecanismo de ausencia, el test de Little aplicado
#' con un índice temporal obtuvo un $p$-valor de 0.359, por lo que
#' no se rechazó MCAR en ese contraste. Sin embargo, el test no
#' incorporaba las características de las estaciones y presenta
#' limitaciones por los supuestos estadísticos de los datos.
#'
#' Por otro lado, las regresiones logísticas encontraron asociaciones
#' significativas entre la ausencia y variables observadas, como
#' el mes, la provincia, el tipo de estación y la zona.
#' El modelo que incorpora el punto de muestreo concreto presentó
#' un AIC considerablemente menor que el modelo general, indicando
#' un mejor ajuste penalizado.
#' Estos resultados aportan evidencia contraria al supuesto MCAR
#' y sugieren que la disponibilidad de mediciones está especialmente
#' relacionada con el lugar y punto donde se realizan.
#'
#' Para interpretar estas ausencias, también consultamos la
#' documentación oficial del MITECO. Según el documento
#' *Fichero intercambio CSV: Formato y estructura*, un valor vacío
#' puede deberse a que el dato no sea válido o a que no se haya
#' realizado una medición durante ese período.
#'
#' Además, el *Informe metodológico estandarizado* indica que
#' la recogida de datos puede tener periodicidad horaria, diaria,
#' semanal o mensual, y describe procedimientos de validación
#' y control de las mediciones.
#'
#' Por tanto, parte de las ausencias podría estar relacionada
#' con calendarios de muestreo diferentes entre estaciones,
#' mientras que otras podrían proceder de mediciones no válidas.
#' Esta explicación es coherente con las diferencias entre puntos
#' y los intervalos observados en nuestro análisis.
#'
#' Sin embargo, los archivos no permiten distinguir qué valores
#' vacíos corresponden a mediciones no programadas y cuáles a
#' datos invalidados o perdidos.
#'
#' En conclusión, encontramos evidencia de que la ausencia de
#' mediciones no es completamente aleatoria respecto a las
#' variables observadas. Un mecanismo MAR resulta plausible
#' si las ausencias pueden explicarse por características
#' conocidas de las estaciones y sus calendarios de muestreo.
#' No obstante, no podemos confirmar MAR ni descartar MNAR,
#' puesto que desconocemos si la ausencia también depende
#' de las concentraciones de arsénico no observadas.
#'
#'
#' # Referencias
#'
#' - MITECO. [Datos oficiales de calidad del aire, 2022](https://www.miteco.gob.es/es/calidad-y-evaluacion-ambiental/temas/atmosfera-y-calidad-del-aire/evaluacion-y-datos-de-calidad-del-aire/datos/datos-oficiales-2022.html)
#'   y [2023](https://www.miteco.gob.es/es/calidad-y-evaluacion-ambiental/temas/atmosfera-y-calidad-del-aire/evaluacion-y-datos-de-calidad-del-aire/datos/datos-oficiales-2023.html).
#'
#' - MITECO. [*Fichero intercambio CSV: formato y estructura*](https://www.miteco.gob.es/content/dam/miteco/es/calidad-y-evaluacion-ambiental/temas/atmosfera-y-calidad-del-aire/formatodatoscsvmiteco_web_tcm30-501420.pdf).
#'
#' - MITECO. [*Estadística de calidad del aire: informe metodológico estandarizado*](https://www.miteco.gob.es/content/dam/miteco/es/calidad-y-evaluacion-ambiental/temas/atmosfera-y-calidad-del-aire/ims_7104_ca_v1_tcm30-502328.pdf), apartados 11 y 18.
#'
#' - Little, R. J. A. (1988). [A Test of Missing Completely at Random for Multivariate Data with Missing Values](https://doi.org/10.1080/01621459.1988.10478722). *JASA*, 83(404), 1198–1202.
#'
#' - Tierney, N. y Cook, D. (2023). [Expanding Tidy Data Principles to Facilitate Missing Data Exploration](https://doi.org/10.18637/jss.v105.i07). *Journal of Statistical Software*, 105(7), 1–31. Paquete `naniar`.
#'
#' - van Buuren, S. y Groothuis-Oudshoorn, K. (2011). [mice: Multivariate Imputation by Chained Equations in R](https://doi.org/10.18637/jss.v045.i03). *Journal of Statistical Software*, 45(3), 1–67. Paquete `mice`.
#'
#' - R Core Team. *R: A Language and Environment for Statistical Computing*. R Foundation for Statistical Computing (`stats::glm`, `drop1`, `AIC`).
