
if (!require("httr")) 
  install.packages("httr")
if (!require("readxl")) 
  install.packages("readxl")

library(httr)
library(readxl)

# URL pública de GitHub
url_excel <- "https://github.com/kbeltranl-lgtm/Articulo_regresion/raw/refs/heads/main/datos.xlsx"

# Descargar el archivo a una ubicación temporal de R
temp_file <- tempfile(fileext = ".xlsx")
GET(url_excel, write_disk(temp_file, overwrite = TRUE))

# Cargar la base de datos 'datos'
datos <- read_excel(temp_file)

head(datos)
cat("\n--- Resumen estadístico ---\n")
summary(datos)
