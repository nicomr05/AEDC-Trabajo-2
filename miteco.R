library(fda.usc)
library(readr)
library(purrr)
library(stringr)
library(tidyr)
library(readxl)
library(dplyr, warn.conflicts = FALSE) # el último, para que sus funciones (select...) ganen conflictos

# ---------------------------------------------------------------------------
# Parámetros
# ---------------------------------------------------------------------------
anios <- 2001:2023                                      # 2025 excluido
patron <- "^PM10_(DD_\\d{4}|\\d{4}_DD)\\.(csv|xlsx)$"   # PM10_DD_2022.csv, PM10_2013_DD.csv, PM10_DD_2005.xlsx  # PM10_DD_2022.csv y PM10_2013_DD.csv
borrar_zip <- TRUE                                      # TRUE: borra cada ZIP tras extraer su CSV de PM10 (ahorra espacio)
cod_provincia <- 8L                                     # Barcelona
cod_municipio <- 19L                                    # Barcelona (capital)
unidad <- "µg/m³"

data_dir <- "datos"
dir_zip  <- file.path(data_dir, "miteco_zip")
dir_csv  <- file.path(data_dir, "miteco_csv")
dir_meta <- file.path(data_dir, "miteco_meta")
walk(c(dir_zip, dir_csv, dir_meta), dir.create, showWarnings = FALSE, recursive = TRUE)

base <- "https://www.miteco.gob.es/es/calidad-y-evaluacion-ambiental/temas/atmosfera-y-calidad-del-aire/evaluacion-y-datos-de-calidad-del-aire/datos/"
url_historicos <- paste0(base, "datos-historicos.html") # enlaces directos a ZIP de 2001-2015

# Página de cada año: 2022+ con guion, 2016-2021 con guion bajo.
# 2001-2015 no tienen página propia (están en url_historicos).
url_anio <- function(a) {
  if (a >= 2022) sprintf("%sdatos-oficiales-%d.html", base, a)
  else if (a >= 2016) sprintf("%sdatos_oficiales_%d.html", base, a)
  else NA_character_
}
u <- map_chr(anios, url_anio)
paginas <- c(url_historicos, u[!is.na(u)])

# ---------------------------------------------------------------------------
# 1. Descarga (solo lo que falte)
# ---------------------------------------------------------------------------
get_links <- function(url, ext) {
  page <- tryCatch(xml2::read_html(url), error = function(e) NULL)
  if (is.null(page)) {
    message("No se pudo leer (se ignora): ", url)
    return(character())
  }
  hrefs <- rvest::html_nodes(page, "a") %>% rvest::html_attr("href")
  hrefs <- hrefs[!is.na(hrefs) & grepl(paste0("\\.", ext, "(\\?.*)?$"), hrefs, ignore.case = TRUE)]
  hrefs <- ifelse(grepl("^http", hrefs), hrefs, paste0("https://www.miteco.gob.es", hrefs))
  unique(hrefs)
}

# ZIP de una página: si alguno dice "diarios", solo esos; si no, todos menos los horarios
zips_de_pagina <- function(url) {
  z <- get_links(url, "zip")
  if (length(z) == 0) return(character())
  dec <- URLdecode(z)
  diarios <- str_detect(dec, regex("diarios", ignore_case = TRUE))
  z <- if (any(diarios)) z[diarios] else z[!str_detect(dec, regex("horari", ignore_case = TRUE))]
  message(url, "\n  ZIP: ", paste(basename(URLdecode(z)), collapse = ", "))
  z
}

# ¿el nombre menciona algún año pedido? (si no menciona ninguno, se conserva)
año_en_nombre <- function(x) {
  y <- str_extract_all(x, "(?<!\\d)(19|20)\\d{2}(?!\\d)")
  map_lgl(y, ~ length(.x) == 0 || any(as.integer(.x) %in% anios))
}

descargar <- function(links, destino, intentos = 4) {
  options(timeout = max(3600, getOption("timeout")))  # ZIP grandes: sin límite de 60 s
  for (z in links) {
    fname <- file.path(destino, URLdecode(basename(z)))
    if (file.exists(fname)) next
    url <- URLencode(URLdecode(z))
    tmp <- paste0(fname, ".part")
    ok <- FALSE
    for (i in seq_len(intentos)) {
      cat("Descargando", fname, "(intento", i, ")\n")
      if (file.exists(tmp)) file.remove(tmp)
      res <- tryCatch({
        if (i %% 2 == 1 && nzchar(Sys.which("curl"))) {
          # curl del sistema forzando HTTP/1.1 (evita el error de HTTP/2)
          download.file(url, tmp, mode = "wb", quiet = TRUE,
                        method = "curl", extra = "--http1.1 --retry 3")
        } else {
          download.file(url, tmp, mode = "wb", quiet = TRUE)
        }
      }, error = function(e) 1L, warning = function(w) 1L)
      ok <- identical(as.integer(res), 0L) && file.exists(tmp)
      if (ok && grepl("\\.zip$", fname, ignore.case = TRUE)) {
        ok <- !inherits(try(unzip(tmp, list = TRUE), silent = TRUE), "try-error")
      }
      if (ok) break
    }
    if (ok) {
      file.rename(tmp, fname)
    } else {
      message("No se pudo descargar: ", z)
      if (file.exists(tmp)) file.remove(tmp)
    }
  }
}

csv_locales <- dir(dir_csv, pattern = patron, ignore.case = TRUE, recursive = TRUE)
faltan_zip <- !map_lgl(anios, ~ any(str_detect(csv_locales, as.character(.x))))

if (any(faltan_zip)) {
  all_zips <- unique(unlist(map(paginas, zips_de_pagina)))
  all_zips <- all_zips[año_en_nombre(URLdecode(all_zips))]
  descargar(all_zips, dir_zip)
}

# Metainformación (opcional): solo se usa para describir estaciones
meta_locales <- dir(dir_meta, pattern = "\\.xlsx$", ignore.case = TRUE)
if (!all(map_lgl(anios, ~ any(str_detect(meta_locales, as.character(.x)))))) {
  all_meta <- unique(unlist(map(paginas, get_links, ext = "xlsx")))
  dec <- URLdecode(all_meta)
  all_meta <- all_meta[str_detect(dec, regex("metainformaci", ignore_case = TRUE)) & año_en_nombre(dec)]
  descargar(all_meta, dir_meta)
}

# ---------------------------------------------------------------------------
# 2. Extraer solo el CSV diario de PM10 de cada ZIP (sin Horarios ni Irregulares)
# ---------------------------------------------------------------------------
walk(dir(dir_zip, pattern = "\\.zip$", full.names = TRUE, ignore.case = TRUE), function(z) {
  contenido <- tryCatch(unzip(z, list = TRUE)$Name, error = function(e) {
    warning("ZIP ilegible: ", z); character()
  })
  buscados <- contenido[
    str_detect(basename(contenido), regex(patron, ignore_case = TRUE)) &
      !str_detect(contenido, regex("horari|irregular", ignore_case = TRUE))
  ]
  if (length(buscados) == 0) {
    message("Sin CSV de PM10 diario en: ", basename(z))
    return(invisible())
  }
  pendientes <- buscados[!(basename(buscados) %in% dir(dir_csv))]
  if (length(pendientes) > 0) unzip(z, files = pendientes, exdir = dir_csv, junkpaths = TRUE)
  if (borrar_zip) file.remove(z)
})

# ---------------------------------------------------------------------------
# 3. Leer y pasar a formato largo
# ---------------------------------------------------------------------------
csv_files <- dir(dir_csv, pattern = patron, ignore.case = TRUE,
                 full.names = TRUE, recursive = TRUE)
anio_f <- str_extract(basename(csv_files), "\\d{4}")
es_csv <- str_detect(csv_files, regex("\\.csv$", ignore_case = TRUE))
csv_files <- csv_files[es_csv | !(anio_f %in% anio_f[es_csv])]

stopifnot("No hay CSV de PM10 diario: revisa descarga y extracción" = length(csv_files) > 0)
cat("CSV de PM10 encontrados:", length(csv_files), "\n")

cols_necesarias <- c("PROVINCIA", "MUNICIPIO", "ESTACION", "PUNTO_MUESTREO", "ANNO", "MES")

leer <- function(f) {
  d <- if (str_detect(f, regex("\\.xlsx$", ignore_case = TRUE))) {
    read_excel(f, col_types = "text")  # primera hoja, todo como texto
  } else {
    read_delim(f,
               delim = ";", locale = locale(encoding = "ISO-8859-1"),
               col_types = cols(.default = "c"), show_col_types = FALSE
    )
  }
  names(d) <- toupper(trimws(names(d)))
  faltan <- setdiff(cols_necesarias, names(d))
  if (length(faltan) > 0) {
    stop(basename(f), ": faltan columnas ", paste(faltan, collapse = ", "),
         ". Columnas encontradas: ", paste(head(names(d), 12), collapse = ", "))
  }
  d
}

raw_chr <- map_dfr(csv_files, leer)
stopifnot("Faltan columnas esperadas en algún CSV (formato distinto en algún año)" =
            all(cols_necesarias %in% names(raw_chr)))

diario <- raw_chr %>%
  pivot_longer(matches("^D\\d{2}$"), names_to = "dia", values_to = "valor") %>%
  transmute(
    provincia = as.integer(PROVINCIA),
    municipio = as.integer(MUNICIPIO),
    estacion = as.integer(ESTACION),
    punto_muestreo = PUNTO_MUESTREO,
    fecha = as.Date(sprintf("%s-%02d-%s", ANNO, as.integer(MES), str_sub(dia, 2)),
                    format = "%Y-%m-%d"
    ),
    valor = parse_double(str_trim(valor), locale = locale(decimal_mark = "."))
  ) %>%
  filter(!is.na(fecha))

rm(raw_chr)

cat("\nAños con datos:", paste(sort(unique(format(diario$fecha, "%Y"))), collapse = " "), "\n")

# ---------------------------------------------------------------------------
# 4. Ranking de municipios por nº de valores no nulos
# ---------------------------------------------------------------------------
ranking <- diario %>%
  filter(!is.na(valor)) %>%
  count(provincia, municipio, name = "n_no_nulos", sort = TRUE)

cat("\nTop 10 municipios por nº de valores no nulos:\n")
print(head(ranking, 10))

if (!(ranking$provincia[1] == cod_provincia && ranking$municipio[1] == cod_municipio)) {
  warning("Barcelona (", cod_provincia, "/", cod_municipio,
          ") no es el municipio con más valores no nulos; revisa el ranking.")
}

diario_bcn <- diario %>%
  filter(provincia == cod_provincia, municipio == cod_municipio) %>%
  mutate(
    anio = as.integer(format(fecha, "%Y")),
    cod_local = sprintf("%02d%03d%03d", provincia, municipio, estacion)
  )
rm(diario)

cat("\nEstaciones de Barcelona por año (con algún dato):\n")
print(diario_bcn %>% filter(!is.na(valor)) %>%
        distinct(anio, estacion) %>% count(anio, name = "n_estaciones"), n = Inf)

# ---------------------------------------------------------------------------
# 5. Metadatos de estaciones (opcional; si falla algún año, se sigue sin él)
# ---------------------------------------------------------------------------
convertir_fecha <- function(x) {
  x <- trimws(as.character(x))
  x[x == ""] <- NA_character_
  fecha <- as.Date(x, format = "%d/%m/%Y")
  i <- is.na(fecha) & !is.na(x)
  fecha[i] <- as.Date(substr(x[i], 1, 10), format = "%Y-%m-%d")
  i <- is.na(fecha) & grepl("^[0-9]{4,5}$", x)
  fecha[i] <- as.Date(as.numeric(x[i]), origin = "1899-12-30")
  fecha
}

leer_estaciones <- function(anio) {
  f <- dir(dir_meta, pattern = as.character(anio), full.names = TRUE, ignore.case = TRUE)
  f <- f[str_detect(f, regex("\\.xlsx$", ignore_case = TRUE))]
  if (length(f) == 0) return(NULL)
  tryCatch({
    hoja <- grep("^Estaciones", excel_sheets(f[1]), value = TRUE, ignore.case = TRUE)[1]
    meta <- read_excel(f[1], sheet = hoja, col_types = "text")
    names(meta) <- toupper(trimws(names(meta)))
    stopifnot("COD_LOCAL" %in% names(meta))
    meta %>%
      filter(!is.na(COD_LOCAL)) %>%
      transmute(
        anio = as.integer(anio),
        cod_local = sprintf("%08d", as.integer(COD_LOCAL)),
        nombre_estacion = NOMBRE,
        tipo_estacion = TIPO_ESTACION,
        tipo_area = TIPO_AREA,
        zona = ZONA,
        fecha_fin = convertir_fecha(FECHA_FIN)
      ) %>%
      distinct(anio, cod_local, .keep_all = TRUE)
  }, error = function(e) {
    message("Metadatos no utilizables para ", anio, ": ", conditionMessage(e))
    NULL
  })
}

meta_estaciones <- map_dfr(anios, leer_estaciones)

if (nrow(meta_estaciones) > 0) {
  n_original <- nrow(diario_bcn)
  diario_bcn <- diario_bcn %>%
    left_join(meta_estaciones, by = c("anio", "cod_local"), relationship = "many-to-one")
  stopifnot(nrow(diario_bcn) == n_original)
  
  # Quitar fechas posteriores al cierre de la estación (solo si fecha_fin es coherente)
  diario_bcn <- diario_bcn %>%
    filter(
      is.na(fecha_fin) | fecha <= fecha_fin |
        fecha_fin < as.Date(sprintf("%d-01-01", min(anios))) |
        fecha_fin > as.Date(sprintf("%d-12-31", max(anios)))
    )
}

# ---------------------------------------------------------------------------
# 6. Dataset largo final: fecha + valor, sin columnas auxiliares (anio, cod_local)
# ---------------------------------------------------------------------------
diario_pm10 <- diario_bcn %>%
  dplyr::select(-anio, -cod_local) %>%
  mutate(across(
    c(provincia, municipio, estacion, punto_muestreo,
      any_of(c("tipo_estacion", "tipo_area", "zona"))),
    factor
  ))

diario_pm10 <- diario_pm10 %>%
  arrange(estacion, punto_muestreo, fecha, is.na(valor)) %>%
  distinct(estacion, punto_muestreo, fecha, .keep_all = TRUE)

print(diario_pm10)

# ---------------------------------------------------------------------------
# 7. Objeto fdata: una curva por (estación, punto de muestreo, año)
#    Eje común 1..366 con calendario bisiesto (alinea meses/días entre años)
# ---------------------------------------------------------------------------
curvas <- diario_pm10 %>%
  transmute(
    anio = as.integer(format(fecha, "%Y")),
    estacion = as.character(estacion),
    punto_muestreo = as.character(punto_muestreo),
    id_curva = paste(estacion, punto_muestreo, anio, sep = "_"),
    doy = as.integer(format(as.Date(paste0("2000-", format(fecha, "%m-%d"))), "%j")),
    valor
  )

stopifnot(!anyDuplicated(curvas[c("id_curva", "doy")]))

ids <- sort(unique(curvas$id_curva))
argvals <- 1:366
mat <- matrix(NA_real_,
              nrow = length(ids), ncol = length(argvals),
              dimnames = list(ids, argvals)
)
mat[cbind(match(curvas$id_curva, ids), curvas$doy)] <- curvas$valor

# Quitar curvas sin ningún dato
mat <- mat[rowSums(!is.na(mat)) > 0, , drop = FALSE]

cat("\nCurvas:", nrow(mat), "| NA totales:", sum(is.na(mat)),
    sprintf("(%.1f%%)\n", 100 * mean(is.na(mat))))

fd <- fdata(mat,
            argvals = argvals,
            names = list(main = "PM10 diario, Barcelona", xlab = "Día del año", ylab = unidad)
)

# Información de cada curva (para agrupar luego por año, estación, etc.)
info_curvas <- curvas %>%
  distinct(id_curva, anio, estacion, punto_muestreo) %>%
  slice(match(rownames(mat), id_curva))

# Huecos por curva, para decidir qué curvas descartar
resumen_na <- info_curvas %>%
  mutate(pct_na = 100 * rowMeans(is.na(mat))) %>%
  arrange(desc(pct_na))
print(head(resumen_na, 10))

saveRDS(list(fdata = fd, matriz = mat, info = info_curvas, largo = diario_pm10),
        file.path(data_dir, "barcelona_pm10_fda.rds"))