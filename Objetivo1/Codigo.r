# 0. Librerías
library(dplyr)

# 1. Directorio de trabajo
setwd("~/Descargas/Telegram Desktop")

# 2. Cargar archivos
datosA <- read.csv("ServidorA.csv")
datosB <- read.csv("ServidorB.csv")

# 3. Etiqueta de servidor
datosA$Servidor <- "A"
datosB$Servidor <- "B"

# 4. Unir en un solo dataframe
datos <- rbind(datosA, datosB)

# 5. Resumen completo por servidor (Objetivo 1)
resumen <- datos %>%
  group_by(Servidor) %>%
  summarise(
    # Puntos por partida
    Media_Puntos   = mean(Puntos,     na.rm = TRUE),
    Mediana_Puntos = median(Puntos,   na.rm = TRUE),
    SD_Puntos      = sd(Puntos,       na.rm = TRUE),
    
    # Tasa de victorias
    Victorias      = sum(ResultadoP,  na.rm = TRUE),
    Total_Partidas = n(),
    Tasa_Victoria  = mean(ResultadoP, na.rm = TRUE) * 100,  # en porcentaje
    
    # Costo de la victoria
    Media_Partidas_Ganar   = mean(NumP_Ganar,   na.rm = TRUE),
    Mediana_Partidas_Ganar = median(NumP_Ganar, na.rm = TRUE),
    SD_Partidas_Ganar      = sd(NumP_Ganar,     na.rm = TRUE)
  )

print(resumen)

# 6. Prueba t de Welch: ¿Servidor A genera más puntos que B?
t.test(datosA$Puntos, datosB$Puntos,
       alternative = "greater",
       var.equal   = FALSE)
