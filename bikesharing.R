# Carga de datos
bikes <- read.csv("../bikesharing/hour.csv")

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

str(bikes)
summary(bikes)

saveRDS(bikes, file = "datos/bikes.rds")
