paquetes <- c("httr", "readxl", "ggplot2", "dplyr", "tidyr", "broom", "lmtest")
nuevos <- paquetes[!(paquetes %in% installed.packages()[, "Package"])]
if (length(nuevos)) install.packages(nuevos)

library(httr)
library(readxl)
library(ggplot2)
library(dplyr)
library(tidyr)
library(lmtest)


url <- "https://raw.githubusercontent.com/kbeltranl-lgtm/kbeltranl-lgtm/main/datos.xlsx"
archivo_temp <- tempfile(fileext = ".xlsx")
GET(url, write_disk(archivo_temp, overwrite = TRUE))
datos <- read_excel(archivo_temp)

#  Modelos Lineales 
mod_lin_peso    <- lm(Perdida_Peso ~ Quitosano + Temperatura + Tiempo, data = datos)
mod_lin_firmeza <- lm(Firmeza ~ Quitosano + Temperatura + Tiempo, data = datos)
mod_lin_sst     <- lm(SST ~ Quitosano + Temperatura + Tiempo, data = datos)

summary(mod_lin_peso)
summary(mod_lin_firmeza)
summary(mod_lin_sst)

#  Modelos Cuadráticos Completos 
mod_cuad_peso <- lm(Perdida_Peso ~ Quitosano + Temperatura + Tiempo +
                      Quitosano:Temperatura + Quitosano:Tiempo + Temperatura:Tiempo +
                      I(Quitosano^2) + I(Temperatura^2) + I(Tiempo^2), data = datos)

mod_cuad_firmeza <- lm(Firmeza ~ Quitosano + Temperatura + Tiempo +
                         Quitosano:Temperatura + Quitosano:Tiempo + Temperatura:Tiempo +
                         I(Quitosano^2) + I(Temperatura^2) + I(Tiempo^2), data = datos)

mod_cuad_sst <- lm(SST ~ Quitosano + Temperatura + Tiempo +
                     Quitosano:Temperatura + Quitosano:Tiempo + Temperatura:Tiempo +
                     I(Quitosano^2) + I(Temperatura^2) + I(Tiempo^2), data = datos)

# Resultados y tablas ANOVA de cada modelo
summary(mod_cuad_peso)
anova(mod_cuad_peso)

summary(mod_cuad_firmeza)
anova(mod_cuad_firmeza)

summary(mod_cuad_sst)
anova(mod_cuad_sst)

#4. SUPUESTOS 
shapiro.test(residuals(mod_cuad_peso))
shapiro.test(residuals(mod_cuad_firmeza))
shapiro.test(residuals(mod_cuad_sst))


#  Valores Observados vs. Valores Predichos por los modelos
par(mfrow = c(1, 3))

plot(fitted(mod_cuad_peso), datos$Perdida_Peso,
     main = "Pérdida de Peso: Obs vs Pred",
     xlab = "Valores Predichos", ylab = "Valores Observados", pch = 19, col = "blue")
abline(0, 1, col = "red", lty = 2)

plot(fitted(mod_cuad_firmeza), datos$Firmeza,
     main = "Firmeza: Obs vs Pred",
     xlab = "Valores Predichos", ylab = "Valores Observados", pch = 19, col = "darkgreen")
abline(0, 1, col = "red", lty = 2)

plot(fitted(mod_cuad_sst), datos$SST,
     main = "SST: Obs vs Pred",
     xlab = "Valores Predichos", ylab = "Valores Observados", pch = 19, col = "purple")
abline(0, 1, col = "red", lty = 2)

# Gráficos de interacción de los factores
par(mfrow = c(1, 2))
interaction.plot(datos$Temperatura, datos$Quitosano, datos$Perdida_Peso,
                 main = "Interacción Temp x Quitosano",
                 xlab = "Temperatura (°C)", ylab = "Media Pérdida de Peso (%)",
                 trace.label = "Quitosano", col = c("red", "blue", "darkgreen"), lwd = 2)

interaction.plot(datos$Tiempo, datos$Quitosano, datos$Firmeza,
                 main = "Interacción Tiempo x Quitosano",
                 xlab = "Tiempo (días)", ylab = "Media Firmeza (N)",
                 trace.label = "Quitosano", col = c("red", "blue", "darkgreen"), lwd = 2)

# Gráfico tiempo fijado en 6 días
par(mfrow = c(1, 1))
grid_quit <- seq(0.5, 1.5, length.out = 30)
grid_temp <- seq(4, 20, length.out = 30)
malla <- expand.grid(Quitosano = grid_quit, Temperatura = grid_temp, Tiempo = 6)
z_peso <- matrix(predict(mod_cuad_peso, newdata = malla), nrow = 30, ncol = 30)

contour(grid_quit, grid_temp, z_peso,
        main = "Contorno Pérdida de Peso (%) - Tiempo = 6 días",
        xlab = "Quitosano (%)", ylab = "Temperatura (°C)", col = "darkblue", lwd = 1.5)

# Diagnóstico de residuos del modelo de Pérdida de Peso
par(mfrow = c(2, 2))
plot(mod_cuad_peso)
par(mfrow = c(1, 1))
