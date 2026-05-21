library(ggplot2)
library(lmtest)

datosA <- read.csv(file.choose())
datosB <- read.csv(file.choose())

#Regresión lineal servidor A-------------------------------------------------------
modeloA <- lm(Puntos ~ Duracion, data = datosA)
print(summary(modeloA))

#Pruebas de normalidad de residuos (Shapiro-Wilk)
print(shapiro.test(residuals(modeloA)))

#Prueba de homocedasticidad (Breusch-Pagan)
print(bptest(modeloA))

#Regresión lineal servidor B-------------------------------------------------------
modeloB <- lm(Puntos ~ Duracion, data = datosB)
print(summary(modeloB))

#Pruebas de normalidad de residuos (Shapiro-Wilk)
print(shapiro.test(residuals(modeloB)))

#Prueba de homocedasticidad (Breusch-Pagan)
print(bptest(modeloB))

#Gráfica de regresión lineal simple comparando ambos servidores----------------------------------------------------

datosA$Servidor <- "Servidor A"
datosB$Servidor <- "Servidor B"

# Mantener solo las columnas que nos importan para evitar conflictos de nombres
columnas_validas <- c("Duracion", "Puntos", "Servidor")
datos_combinados <- rbind(datosA[, columnas_validas], datosB[, columnas_validas])

dev.new()#abre una ventana gráfica nueva en blanco, lista para dibujar en ella con el siguiente código

ggplot(datos_combinados, aes(x = Duracion, y = Puntos, color = Servidor)) +
  geom_point(size = 3, alpha = 0.8) +
  geom_smooth(method = "lm", se = FALSE, size = 1.2) +
  labs(
    title = "Regresión lineal simple de cada servidor",
    x = "Duración de partida [minutos]",
    y = "Puntos por partida"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 11),
    legend.position = "bottom"
  )

#Gráficas Q-Q Residuals, y Residuals vs Fitting------------------------------------------------
plot(modeloA)
plot(modeloB)


#Mejor recta de ajuste-------------------------------------------------------------------------
ggplot(datosA, aes(x = Duracion, y = Puntos)) +
  geom_point(size = 3, color = "blue") +
  geom_smooth(method = "lm", se = FALSE, color = "red", linewidth = 1.2) +
  labs(
    title = "Servidor A. Recta de mejor ajuste.",
    x = "Duración de partida (minutos)",
    y = "Puntos por partida"
  ) +
  theme_minimal()


ggplot(datosB, aes(x = Duracion, y = Puntos)) +
  geom_point(size = 3, color = "darkgreen") +
  geom_smooth(method = "lm", se = FALSE, color = "orange", linewidth = 1.2) +
  labs(
    title = "Servidor B. Recta de mejor ajuste.",
    x = "Duración de partida (minutos)",
    y = "Puntos por partida"
  ) +
  theme_minimal()

#Intervalo de confianza------------------------------------------------------------------------
confint(modeloA)
confint(modeloB)