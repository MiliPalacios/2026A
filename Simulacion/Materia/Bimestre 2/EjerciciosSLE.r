## Sistemas de línea y espera

# Tiempos de arribo y atencion
library(readr)
library(hms)

setwd("C:/Users/math.epn.edu.ec/Desktop/Milena/Simulacion/Materia/Bimestre 2")
tiempos <- read_csv("registros_ventanilla_banco.csv")
tiempos$tiempo_interarribo <- as.numeric(diff(c(as_hms("08:30:00"),as_hms(tiempos$hora_llegada))),units = "mins")

hist(tiempos$tiempo_interarribo, breaks = 20)
hist(tiempos$tiempo_atencion_min, breaks = 20)








