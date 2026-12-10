#################################################
# Linea de espera con 2 SERVIDORES EN PARARLELO # 
#################################################
Tllegada <- function(){
  return(rexp(1, rate = 1/5))
}

# Funcion de tiempos de salida
Tservicio1 <- function(){
  return(rexp(1, rate = 1/5))
}
Tservicio2 <- function(){
  return(rexp(1, rate = 1/5))
}
Tservicio3 <- function(){
  return(rexp(1, rate = 1/5))
}

## Sistemas de línea y espera

# Tiempos de arribo y atencion
library(readr)
library(hms)
library(ggplot2)
library(tidyverse)
library(fitdistrplus)

setwd("C:/Users/math.epn.edu.ec/Desktop/Milena/Simulacion/Materia/Bimestre 2")
tiempos <- read_csv("registros_ventanilla_banco.csv")
tiempos$tiempo_interarribo <- as.numeric(diff(c(as_hms("08:30:00"),as_hms(tiempos$hora_llegada))),units = "mins")

hist(tiempos$tiempo_interarribo, breaks = 20)
hist(tiempos$tiempo_atencion_min, breaks = 20)

ls("package:fitdistrplus")

# Promedio de tiempos de atencion
media <- mean(tiempos$tiempo_atencion_min)
# Asumimos que la distribucion es Gamma con parametros: shape 2.1004717 y rate  0.4697754
val_teo <- rgamma(247, shape = 2.1004717, rate = 0.4697754)
# Funciones de distribucion empíricas
df <- data.frame(
  distribucion = c( rep(0, 247), rep(1, 247)),
  valores = c(tiempos$tiempo_atencion_min, val_teo)
)
obs <- ecdf(df |> dplyr::filter(distribucion == 0) %>% pull(valores))
teo <- ecdf(df |> dplyr::filter(distribucion == 1) %>% pull(valores))
grid_var <- unique(df %>% pull(valores))
prob_acumulada_ecdf_obs <- obs(v = grid_var)
prob_acumulada_ecdf_teo <- teo(v = grid_var)

df_ecdf <- data.frame(var = grid_var, obs = prob_acumulada_ecdf_obs, teo = prob_acumulada_ecdf_teo) %>%
    pivot_longer(cols = c(obs, teo), names_to = "Marca", values_to = "ecdf")

grafico_ecdf <- ggplot(data = df_ecdf, aes(x = var, y = ecdf, color = Marca)) + 
    geom_line(size = 1) +
    scale_color_manual(values = c("gray60", "orangered1")) +
    labs(color  ="Marca", y = "Probabilidad acumulada", x = "Tiempo de atención") +
    theme_bw() +
    theme(legend.position = "bottom", plot.title = element_text(size = 12))

grafico_ecdf

abs_dif  <- abs(prob_acumulada_ecdf_obs - prob_acumulada_ecdf_teo)
distancia_ks <- max(abs_dif)
paste("Distancia Kolmogorov -  Smirnov:", distancia_ks)
indice_ks <- which.max(abs_dif)
grafico_ecdf + 
  geom_segment(aes( x = grid_var[indice_ks], xend = grid_var[indice_ks],
                    y =  prob_acumulada_ecdf_obs[indice_ks], yend = prob_acumulada_ecdf_teo[indice_ks]),
                    arrow = arrow(ends = "both", length = unit(0.2, "cm")), color = "black")

# Test de Kolmogorov - Smirnov
ks.test(tiempos$tiempo_atencion_min, val_teo)
# Conclusión: los datos no provienen de una distribución exponencial

# Posibles distribuciones a evaluar
# Exponencial
fit_exp <- fitdist(tiempos$tiempo_atencion_min, "exp")
# Gamma
fit_gam <- fitdist(tiempos$tiempo_atencion_min, "gamma")
# Normal
fit_nor <- fitdist(tiempos$tiempo_atencion_min, "norm")
# Comparativa
gofstat(list(fit_exp, fit_gam, fit_nor), fitnames = c("Exponencial", "Gamma", "Normal"))
# Los timpos de atencion provienen de una Gamma con parametros: shape 2.1004717 y rate  0.4697754


# Exponencial
fit_exp <- fitdist(tiempos$tiempo_interarribo, "exp")
# Gamma
fit_gam <- fitdist(tiempos$tiempo_interarribo, "gamma")
# Normal
fit_nor <- fitdist(tiempos$tiempo_interarribo, "norm")
# Comparativa
gofstat(list(fit_exp, fit_gam, fit_nor), fitnames = c("Exponencial", "Gamma", "Normal"))
# Los timpos de interarribo provienen de una Gamma con parametros
# shape 2.63206179
# rate  0.4697754

# Funcion de tiempos de llegada
Tllegada <- function(){
  return(rgamma(1, shape = 2.63206179, rate = 0.4697754))
}
# Funcion de tiempos de servicio S1
Tservicio1 <- function(){
  return(rgamma(1, shape = 2.1004717, rate = 0.4697754))
}
# Funcion de tiempos de servicio S2
Tservicio2 <- function(){
  return(rgamma(1, shape = 2.1004717, rate = 0.4697754))
}

sle2p <- function(TT){
t <- NNA <- C1 <- C2 <- 0
ES <- c(0)
A <- D <- S <- Tiempos <- c()
TA <- Tllegada()
T1 <- T2 <- Inf
while(TA < TT || ES[1] > 0){
# Caso 1
  if(TA  == min(TA, T1, T2)){
    t <- TA
    NNA <- NNA + 1
    TA <- t + Tllegada()
    A[NNA] <- t
    if(ES[1] == 0){
      ES <- c(1, NNA, 0)
      TS1 <- Tservicio1()
      T1 <- t + TS1
      Tiempos[NNA] <- TS1
    } else if (ES[1] == 1 & ES[2] != 0){
      ES[1] <- 2
      ES[3] <- NNA
      TS2 <- Tservicio2()
      T2 <- t + TS2
      Tiempos[NNA] <- TS2
    } else if (ES[1] == 1 & ES[3] != 0){
      ES[1] <- 2
      ES[2] <- NNA
      TS1 <- Tservicio1()
      T1 <- t + TS1
      Tiempos[NNA] <- TS1
    } else {
      ES[1] <- ES[1] + 1
      ES <- c(ES, NNA)
    }     
    if(TA > TT){
      TA <- Inf
    }
  }

  # Caso 2
  if(T1  == min(TA, T1, T2)){
    t <- T1
    C1 <- C1 + 1
    D[ES[2]] <- t
    S[ES[2]] <- 1
    if(ES[1] == 1){
      ES <- c(0)
      T1 <- Inf
    } else if(ES[1] == 2){
      ES[1] <- 1
      ES[2] <- 0
      T1 <- Inf
    } else {
      ES[1] <- ES[1] - 1
      ES[2] <- ES[4]
      ES <- ES[-4] # Eliminamos la cuarta posicion
      TS1 <- Tservicio1()
      T1 <- t + TS1
      Tiempos[ES[2]] <- TS1
    }
  }

  # Caso 3
  if(T2  == min(TA, T1, T2)){
    t <- T2
    C2 <- C2 + 1
    D[ES[3]] <- t # Registra la salida del servidor 2
    S[ES[3]] <- 2
    if(ES[1] == 1){
      ES <- c(0)
      T2 <- Inf
    } else if(ES[1] == 2){
      ES[1] <- 1
      ES[3] <- 0
      T2 <- Inf
    } else {
      ES[1] <- ES[1] - 1
      ES[3] <- ES[4]
      ES <- ES[-4] # Eliminamos la cuarta posicion
      TS2 <- Tservicio2()
      T2 <- t + TS2
      Tiempos[ES[3]] <- TS2
    }
  }
}
  return(list(TArribo = A, TSalidas = D, Servidor = S, Duracion = Tiempos))
}

sle2p(TT = 8.5*60)
