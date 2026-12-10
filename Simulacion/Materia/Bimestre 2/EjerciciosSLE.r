## Sistemas de línea de espera

# Tiempo de arribo y atención
setwd("c:/Users/math.epn.edu.ec/Desktop/Milena/Simulacion/Materia/Bimestre 2/")
tiempos <- read_csv("registros_ventanilla_banco.csv")
tiempos$tiempo_interarribo <- as.numeric(hms(diff(c(hms::as.hms("08:30:00"), 
                                                    tiempos$hora_llegada))), unit = "mins")
hist(tiempos$tiempo_interarribo, breaks = 20)
hist(tiempos$tiempo_atencion_min, breaks = 20)

library(fitdistrplus)
ls("package:fitdistrplus")

# Promedio de tiempos de atención
mean(tiempos$tiempo_atencion_min)
# Asumimos que la distribución es Exponencial, por tanto, el parámetro rate = 1/media
val_teo <- rexp(247, rate = 1/4.47131)
# Test de Kolmogorov - Smirnov
ks.test(tiempos$tiempo_atencion_min, val_teo)
# Conclusión: los datos no provienen de una distribución exponencial

# Asumimos que la distribución es Gamma, por tanto, los parámetros son: shape = 2.1004717 y rate = 0.4697754
val_teo2 <- rgamma(247, shape = 2.1004717, rate = 0.4697754)
# Test de Kolmogorov - Smirnov
ks.test(tiempos$tiempo_atencion_min, val_teo2)
# Conclusión: los datos no provienen de una distribución exponencial

library(tidyverse)
# Funciones de distribución empíricas
df <- data.frame(
      distribucion = c(rep(0, 247), rep(1, 247)),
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
      labs(color = "Marca", y = "Probabilidad acumulada", x = "Tiempos de atención") +
      theme_bw() +
      theme(legend.position = "bottom", plot.title = element_text(size = 12))

grafico_ecdf

abs_dif <-  abs(prob_acumulada_ecdf_obs - prob_acumulada_ecdf_teo)
distancia_ks <- max(abs_dif)
paste("Distancia Kolmogorov–Smirnov:", distancia_ks)
indice_ks <- which.max(abs_dif)
grafico_ecdf + 
      geom_segment(aes(x = grid_var[indice_ks], xend = grid_var[indice_ks],
                       y = prob_acumulada_ecdf_obs[indice_ks], yend = prob_acumulada_ecdf_teo[indice_ks]),
                   arrow = arrow(ends = "both", length = unit(0.2,"cm")), color = "black")


# Posibles distribuciones a evaluar para tiempos de atención
# Exponencial
fit_exp <- fitdist(tiempos$tiempo_atencion_min, "exp")
# Gamma
fit_gam <- fitdist(tiempos$tiempo_atencion_min, "gamma")
# Normal
fit_nor <- fitdist(tiempos$tiempo_atencion_min, "norm")
# Comparativa
gofstat(list(fit_exp, fit_gam, fit_nor), fitnames = c("Exponencial", "Gamma", "Normal"))
# Los tiempos de atención provienen de una Gamma con parámetros:
# shape = 2.1004717
# rate = 0.4697754

# Posibles distribuciones a evaluar para tiempos de llegada
# Exponencial
fit_exp <- fitdist(tiempos$tiempo_interarribo, "exp")
# Gamma
fit_gam <- fitdist(tiempos$tiempo_interarribo, "gamma")
# Normal
fit_nor <- fitdist(tiempos$tiempo_interarribo, "norm")
# Comparativa
gofstat(list(fit_exp, fit_gam, fit_nor), fitnames = c("Exponencial", "Gamma", "Normal"))
# Los tiempos de llegada provienen de una Gamma con parámetros:
# shape = 2.631521
# rate = 1.280327


# Ejercicio 1:
# Una agencia bancaria opera de lunes a viernes (5 días) con un horario de atención en ventanilla de 8.5 horas diarias
# Actualmente cuenta con 2 cajeros en paralelo que comparten una única fila (disciplina FIFO). Los clientes que llegan 
# antes del cierre son atendidos, pero los cajeros deben permanecer trabajando después de la hora de cierre si aún quedan 
# clientes en cola o en atención.

# La entidad ha recopilado la información de los tiempos de llegada, tipo de trámite y tiempo de atención para el ajuste
# de las distribuciones de los tiempos.

# Se pide:
# 1. Identifique la distribución de los tiempos entre llegadas y los tiempos de atención por tipo de trámite que ofrecen
# un mejor ajuste a los datos.
# 2. Justifique estadísticamente su elección mediante gráficos diagnósticos (QQ-plot, densidad empírica vs. teórica), 
# pruebas de bondad de ajuste (Kolmogorov-Smirnov / Anderson-Darling) y criterios de información (AIC/BIC).
# 3. Programe una simulación para 5 días operativos con 2 servidores en paralelo.

# Función de tiempos de llegada
Tllegada <- function(){
      return(rgamma(1, shape = 2.631521, rate = 1.280327))
}
# Función de tiempos de servicio S1
Tservicio1 <- function(){
      return(rgamma(1, shape = 2.1004717, rate = 0.4697754))
}
# Función de tiempos de servicio S2
Tservicio2 <- function(){
      return(rgamma(1, shape = 2.1004717, rate = 0.4697754))
}

# Sistema con 2 servidores
sle2p <- function(TT){
      t <- NNA <- C1 <- C2 <- 0
      ES <- c(0)
      A <- D <- S <- Tiempos <- c()
      TA <- Tllegada()
      T1 <- T2 <- Inf
      while (ES[1] > 0 | TA < TT){
            # Caso 1
            if(TA == min(TA, T1, T2)){
                  t <- TA
                  NNA <- NNA + 1
                  TA <- t + Tllegada()
                  A[NNA] <- t
                  if(ES[1] == 0){
                        ES <- c(1, NNA, 0)
                        TS1 <- Tservicio1()
                        T1 <- t + TS1
                        Tiempos[NNA] <- TS1
                  } else if(ES[1] == 1 & ES[2] != 0){
                        ES[1] <- 2
                        ES[3] <- NNA
                        TS2 <- Tservicio2()
                        T2 <- t + TS2
                        Tiempos[NNA] <- TS2
                  } else if(ES[1] == 1 & ES[3] != 0){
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
            if(T1 == min(TA, T1, T2)){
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
                        ES <- ES[-4]
                        TS1 <- Tservicio1()
                        T1 <- t + TS1
                        Tiempos[ES[2]] <- TS1
                  }
            }
            # Caso 3
            if(T2 == min(TA, T1, T2)){
                  t <- T2
                  C2 <- C2 + 1
                  D[ES[3]] <- t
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
                        ES <- ES[-4]
                        TS2 <- Tservicio2()
                        T2 <- t + TS2
                        Tiempos[ES[3]] <- TS2
                  }
            }
      }
      return(list(TArribo = A, TSalida = D, Servidor = S, Duracion = Tiempos))
}

sle2p(TT = 8.5*60) # Ejecucio de 1 dia

# 4. Estime para la semana: tiempo promedio de espera en cola, longitud promedio de cola, porcentaje de utilización de 
# cada cajero, probabilidad de espera y minutos de tiempo extra diario promedio.

# Tiempo de espera = Tiempo de salida - tiempo de arribo - tiempo de duracion
n_dias <- 5 
t_sim <- 8.5 * 60
tiempo_espera <- longitud_cola <- uso_cajero <- minutos_extra <- c()
for (d in 1:n_dias) {
  sim <- sle2p(TT = t_sim)
  espera <- sim$TSalidas - sim$TArribo - sim$Duracion
  longitud_cola <- c(longitud_cola, length(espera[espera !=0]))
  tiempo_espera <- c(tiempo_espera, espera)
  uso_cajero <- c(uso_cajero, sim$Servidor)
  mins <- sim$TSalida[sim$TSalida > t_sim] - t_sim
  minutos_extra <- c(minutos_extra, mins)
}
paste("Tiempo promedio de espera en la cola: ", mean(tiempo_espera[tiempo_espera!=0]))
paste("Longitud promedio de la cola: ", mean(longitud_cola))
paste("Procentaje de utilizacion del cajero 1: ", sum(uso_cajero == 1) / length(uso_cajero) *100, " %")
paste("Procentaje de utilizacion del cajero 2: ", sum(uso_cajero == 2) / length(uso_cajero) *100, " %")
paste("Probilidad de espera: ", sum(tiempo_espera !=0) /length(tiempo_espera))
paste("Tiempo Extra de promedio diario: ", mean(minutos_extra))

# 5. Calcule cuántos clientes quedarían sin atender si se cerrara la puerta y se detuviera el servicio exactamente a las
# 17:00, frente al tiempo extra real requerido para evacuar la fila.
length(minutos_extra) # Necesito por dia


# 6. Evalúe abrir una tercera ventanilla únicamente durante las horas pico o durante toda la jornada. Compare el costo 
# adicional de la tercera ventanilla frente a la reducción en el tiempo promedio de espera y en horas extra.



