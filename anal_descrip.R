
library(httr)
library(readxl)

url <- "https://raw.githubusercontent.com/kbeltranl-lgtm/kbeltranl-lgtm/main/datos.xlsx"
archivo_temp <- tempfile(fileext = ".xlsx")
GET(url, write_disk(archivo_temp, overwrite = TRUE))
datos <- read_excel(archivo_temp)


dim(datos)
str(datos)
head(datos)

# Verificar datos faltantes (NA)
colSums(is.na(datos))
summary(datos)

#  Medidas descriptivas 
# Pérdida de Peso
mean(datos$Perdida_Peso)
sd(datos$Perdida_Peso)
median(datos$Perdida_Peso)
IQR(datos$Perdida_Peso)
(sd(datos$Perdida_Peso) / mean(datos$Perdida_Peso)) * 100  # Coeficiente de variación (%)

# Firmeza
mean(datos$Firmeza)
sd(datos$Firmeza)
median(datos$Firmeza)
IQR(datos$Firmeza)
(sd(datos$Firmeza) / mean(datos$Firmeza)) * 100  # Coeficiente de variación (%)

# Sólidos Solubles Totales (SST)
mean(datos$SST)
sd(datos$SST)
median(datos$SST)
IQR(datos$SST)
(sd(datos$SST) / mean(datos$SST)) * 100  # Coeficiente de variación (%)

#  Comparación de medias según la concentración de Quitosano
aggregate(cbind(Perdida_Peso, Firmeza, SST) ~ Quitosano, data = datos, FUN = mean)
aggregate(cbind(Perdida_Peso, Firmeza, SST) ~ Quitosano, data = datos, FUN = sd)

#  Matriz de correlación 
matriz_cor <- cor(datos[, -1])
round(matriz_cor, 3)

# Histogramas de las tres variables respuesta
par(mfrow = c(1, 3))
hist(datos$Perdida_Peso, main = "Pérdida de Peso", xlab = "Pérdida de Peso (%)", col = "lightblue")
hist(datos$Firmeza, main = "Firmeza", xlab = "Firmeza (N)", col = "lightgreen")
hist(datos$SST, main = "SST", xlab = "SST (°Brix)", col = "lightyellow")

# Boxplots por concentración de Quitosano
par(mfrow = c(1, 3))
boxplot(Perdida_Peso ~ Quitosano, data = datos, main = "Pérdida de Peso vs Quitosano",
        xlab = "Quitosano (%)", ylab = "Pérdida de Peso (%)", col = "lightblue")
boxplot(Firmeza ~ Quitosano, data = datos, main = "Firmeza vs Quitosano",
        xlab = "Quitosano (%)", ylab = "Firmeza (N)", col = "lightgreen")
boxplot(SST ~ Quitosano, data = datos, main = "SST vs Quitosano",
        xlab = "Quitosano (%)", ylab = "SST (°Brix)", col = "lightyellow")

# Matriz de dispersión entre variables
par(mfrow = c(1, 1))
pairs(datos[, -1], main = "Matriz de Dispersión de las Variables", pch = 19, col = "darkblue")
