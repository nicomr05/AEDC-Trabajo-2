# Carga de datos
bikes <- read.csv("datos/hour.csv")

str(bikes)
summary(bikes)
colMeans(is.na(bikes))

# Fecha
bikes$dteday <- as.Date(bikes$dteday)

# Variables categóricas -> factores con etiquetas
bikes$season     <- factor(bikes$season, levels = 1:4,
                           labels = c("invierno", "primavera", "verano", "otoño"))
bikes$yr         <- factor(bikes$yr, levels = 0:1, labels = c("2011", "2012"))
bikes$mnth       <- factor(bikes$mnth, levels = 1:12, labels = month.abb)
bikes$weekday    <- factor(bikes$weekday, levels = 0:6,
                           labels = c("dom", "lun", "mar", "mié", "jue", "vie", "sáb"))
bikes$holiday    <- factor(bikes$holiday, levels = 0:1, labels = c("no", "sí"))
bikes$workingday <- factor(bikes$workingday, levels = 0:1, labels = c("no", "sí"))
bikes$weathersit <- factor(bikes$weathersit, levels = 1:4,
                           labels = c("despejado", "nublado", "lluvia/nieve ligera", "lluvia fuerte"))

# Variables normalizadas -> unidades originales (según la documentación de UCI)
bikes$temp      <- bikes$temp * (39 - (-8)) + (-8)      # °C
bikes$atemp     <- bikes$atemp * (50 - (-16)) + (-16)   # °C (sensación térmica)
bikes$hum       <- bikes$hum * 100                      # %
bikes$windspeed <- bikes$windspeed * 67                 # velocidad del viento

# Eliminamos instant, ya que es únicamente una variable identificadora
mean(bikes$instant == 1:dim(bikes)[1])  # comprobación
bikes$instant <- NULL

# Rejilla completa día x hora: las horas ausentes aparecen como NA
dias    <- seq(min(bikes$dteday), max(bikes$dteday), by = "day")
rejilla <- expand.grid(dteday = dias, hr = 0:23)
full    <- merge(rejilla, bikes, by = c("dteday", "hr"), all.x = TRUE)
full    <- full[order(full$dteday, full$hr), ]

length(dias)                # 731
sum(is.na(full$casual))     # 165

# Matriz días x 24 horas para una variable
a_matriz <- function(var) {
  m <- matrix(full[[var]], nrow = length(dias), ncol = 24, byrow = TRUE)
  rownames(m) <- as.character(dias)
  m
}

sab  <- format(dias, "%u") == "6"
vars <- c("casual", "temp", "atemp", "hum", "windspeed")
mats <- lapply(setNames(vars, vars), a_matriz)
mats <- lapply(mats, function(m) m[sab, ])

ok <- Reduce(`&`, lapply(mats, complete.cases))
sum(ok)  # esperable: ~102

sum(mats$casual[ok, ] == 0)  # ¿hay ceros?
logNBCR <- log(mats$casual[ok, ])

saveRDS(bikes, file = "datos/bikes.rds")
