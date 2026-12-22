# Ejemplo 7a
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
# Función de tiempos de servicio S3
Tservicio3 <- function(){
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

# Suponemos que el sistema diariamente opera en un periodo de 8 horas
# Inicia operaciones a las 9:00 y cierra el servucui a las 17:00
# Buscamos estimar la hora en que el último cliente sale del sistema
# Nivel de confianza: 95%
# Buscamos que nuestra respuesta estimada no difiera del valor real en más 15 segundos (0.25 minutos)
ejecuciones <- 1
desviacion <- 0
resultados <- c()       
condicion <- TRUE
system.time(while(condicion){
  resultados <- c(resultados, max(sle2p(TT = 8*60)$TSalida))
  if(ejecuciones >= 30){
    desviacion <- sd(resultados)
    if(qnorm(0.975)*desviacion/sqrt(ejecuciones) < 0.25){
      condicion <- FALSE
    }
  }
  ejecuciones <- ejecuciones + 1
})
length(resultados)
sd(resultados)
qnorm(0.975)*desviacion/sqrt(ejecuciones)

# Proceso que actualiza la media y desviación con el dato nuevo obtenido en la última iteración
while(condicion){
  resultados <- c(resultados, max(sle2p(TT = 8*60)$TSalida))
  if(ejecuciones == 30){
    media_ini <- mean(resultados)
    sd_ini <- sd(resultados)
  }
  if(ejecuciones > 30){
    media_new <- media_ini + (resultados[ejecuciones + 1] - media_ini) /(ejecuciones + 1)
    sd_new <- sqrt((1 -1/resultados)*sd_ini^2 + (ejecuciones + 1)*(media_new - media_ini)^2)
    if(qnorm(0.975)*desviacion/sqrt(ejecuciones) < 0.25){
      condicion <- FALSE
    }
    media_ini <- media_new
    sd_ini <- sd_new
  }
  ejecuciones <- ejecuciones + 1
}

# Variables aleatorias Bernoulli
# Si un cliente está en el sistema a las 17:30, su tiempo de salida debe ser superior a 510
# Estamos interesados en estimar la probabilidad de que haya un cliente a las 17:30
d <- 0.002
condicion <- TRUE
va <- c()
ejecuciones <- 0

while(condicion){
  va <- c(va, any(sle2p(TT = 8*60)$TSalida > 510)*1)
  if(ejecuciones >=30){
    pk <- mean(va)
    if(sqrt(pk*(1-pk)/ejecuciones) < d){
      condicion <- FALSE
    }
  }
  ejecuciones <- ejecuciones + 1
}
pk # Probabilidad buscada
ejecuciones

# Intervalo de confianza al 95% para el tiempo medio de espera de los clientes
# en el sisitema que no sea superior a 20 segundos
# Nivel de confianza: 95%
# l: 20 segundos (1/3 minutos)
condicion <- TRUE
tiempos_espera <- c()
iteraciones <- 0
error <- 1/3
while(condicion){
      res <- sle2p(TT = 8*60)
      tiempos_espera <- c(tiempos_espera, mean(res$TSalida - res$TArribo - res$Duracion))
      if(iteraciones >= 30){
            tiempo_medio <- mean(tiempos_espera)
            tiempo_sd <- sd(tiempos_espera)
            if(2*qnorm(0.975)*tiempo_sd /sqrt(iteraciones) < error){
                  condicion <- FALSE
            }
      }
      if(!condicion){
            cat("El intervalo de confianza al 95% para el tiempo medio de espera es: ")
            cat("[", tiempo_medio - qnorm(0.975)*tiempo_sd/sqrt(iteraciones), " ; ", tiempo_medio + qnorm(0.975)*tiempo_sd/sqrt(iteraciones), "]")
      }
      iteraciones <- iteraciones + 1
}

# Intervalos de confianza al 95% para los tiempos de trabajo de los 2 servidores
# Error: 20 segundos (1/3 minutos)
condicion <- TRUE
iteraciones <- 0
tiempos_S1 <- c()
tiempos_S2 <- c()
while(condicion){
      res <- sle2p(TT = 8*60)
      tiempos_S1 <- c(tiempos_S1, mean(res$Duracion[res$Servidor == 1]))
      tiempos_S2 <- c(tiempos_S2, mean(res$Duracion[res$Servidor == 2]))
      if(iteraciones >= 30){
            media_tiempo_S1 <- mean(tiempos_S1)
            media_tiempo_S2 <- mean(tiempos_S2)
            sd_tiempo_S1 <- sd(tiempos_S1)
            sd_tiempo_S2 <- sd(tiempos_S2)
            if(2*qnorm(0.975)*sd_tiempo_S1 /sqrt(iteraciones) < error & 2*qnorm(0.975)*sd_tiempo_S2 /sqrt(iteraciones) < error){
                  condicion <- FALSE
            }
      }
      if(!condicion){
            cat("El intervalo de confianza al 95% para el tiempo de atención del Servidor 1: ")
            cat("[", media_tiempo_S1 - qnorm(0.975)*sd_tiempo_S1/sqrt(iteraciones), " ; ", media_tiempo_S1 + qnorm(0.975)*sd_tiempo_S1/sqrt(iteraciones), "]")
            cat("\nEl intervalo de confianza al 95% para el tiempo de atención del Servidor 2: ")
            cat("[", media_tiempo_S2 - qnorm(0.975)*sd_tiempo_S2/sqrt(iteraciones), " ; ", media_tiempo_S2 + qnorm(0.975)*sd_tiempo_S2/sqrt(iteraciones), "]")
      }
      iteraciones <- iteraciones + 1
}

