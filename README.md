# Trabajo 2, ADF: Análisis de datos funcionales (Temas 4 y 5)

Trabajo de *Análisis Estadístico de Datos Complejos* (UDC, curso 2026–2027), realizado con el paquete `fda.usc` de R.

Este repositorio recoge el código y la documentación de los datos del estudio. El conjunto de datos procede del repositorio UCI Machine Learning y se cita abajo.

## Datos: Bike Sharing (UCI)

- **Contenido**: número de bicicletas alquiladas por hora en el sistema Capital Bikeshare, junto con información meteorológica y estacional, durante 2011 y 2012.
- **Fichero usado**: `hour.csv` (un registro por hora).
- **Filas**: 17 379 presentes frente a las 17 544 esperadas (731 días × 24 h). Faltan 165 horas, que no aparecen como `NA`: directamente no hay fila.
- **Valores faltantes**: UCI indica que no hay ninguno en las variables.
- **Licencia**: CC BY 4.0.
- **Ficha**: https://archive.ics.uci.edu/dataset/275/bike+sharing+dataset

| Variable | Descripción |
|---|---|
| `dteday` | Fecha |
| `season` | Estación (1 invierno, 2 primavera, 3 verano, 4 otoño) |
| `yr` | Año (0 = 2011, 1 = 2012) |
| `mnth` | Mes (1–12) |
| `hr` | Hora (0–23) |
| `holiday` | Festivo (0/1) |
| `weekday` | Día de la semana (0 = domingo, deducido de los datos) |
| `workingday` | Laborable (0/1) |
| `weathersit` | Situación meteorológica (1 despejado … 4 lluvia fuerte) |
| `temp`, `atemp` | Temperatura y sensación térmica, normalizadas |
| `hum` | Humedad, normalizada (dividida entre 100) |
| `windspeed` | Velocidad del viento, normalizada (dividida entre 67) |
| `casual`, `registered`, `cnt` | Alquileres de usuarios casuales, registrados y total |

## Tratamiento de los datos

1. `dteday` se convierte a `Date`.
2. Las variables categóricas se convierten a factores con etiquetas.
3. `temp`, `atemp`, `hum` y `windspeed` se pasan a sus unidades originales deshaciendo la normalización que documenta UCI:
   - `temp`: `temp * (39 - (-8)) + (-8)` (°C)
   - `atemp`: `atemp * (50 - (-16)) + (-16)` (°C)
   - `hum`: `hum * 100` (%)
   - `windspeed`: `windspeed * 67`

## Limitaciones

- Las 165 horas ausentes no se ven como `NA`. Según un análisis de terceros, corresponden a horas sin alquileres, aunque esto debe contrastarse con los datos antes de rellenar con ceros. Afecta a la construcción de las curvas.

## Reproducibilidad

- Los análisis se hacen en R con `fda.usc`. El informe final se genera desde un `.Rmd`, con semillas fijadas y `sessionInfo()` al final.
- Nota: `fda.usc` carga `MASS`, que enmascara `dplyr::select()`. En el código se usa `dplyr::select()` de forma explícita.

## Referencias

- Fanaee-T, H. (2013). *Bike Sharing* [Dataset]. UCI Machine Learning Repository. https://doi.org/10.24432/C5W894
- Fanaee-T, H. y Gama, J. (2013). Event labeling combining ensemble detectors and background knowledge. *Progress in Artificial Intelligence*.
- Febrero-Bande, M. y Oviedo de la Fuente, M. (2012). Statistical Computing in Functional Data Analysis: The R Package fda.usc. *Journal of Statistical Software*, 51(4), 1–28. https://doi.org/10.18637/jss.v051.i04