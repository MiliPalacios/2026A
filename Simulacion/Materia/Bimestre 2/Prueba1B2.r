# Milena Palacios
# Prueba 1 B2 Simulación

###############
# Ejercicio 1 #
###############

Tllegada <- function(){
  return(rexp(1, rate = 0.25))
}
# Función de tiempos de servicio S1
Tservicio1 <- function(){
  valor <- rnorm(1, mean = 5.5, sd = 1.2)
  if(valor < 1 )
  {
    return(1)
  } else {
    return(valor)
  }
}
# Función de tiempos de servicio S2
Tservicio2 <- function(){
  return(rgamma(1, shape = 4, rate = 1/8))
}
# Tiempo de espera_cliente
Tespera <- function(){
  return(runif(1, min = 5, max = 20))
}

sle2p <- function(TT){
  t <- NNA <- C1 <- C2 <- 0
  ES <- c(0)
  A <- D <- S <- Tiempos <- c()
  Espera <- c()
  Abandono <- c()
  Limite <- c()
  TA <- Tllegada()
  T1 <- T2 <- TE <- Inf
  Esp <- TE
  
  while(TA < TT || ES[1] > 0){
    # Programar el próximo abandono
    if(length(ES) > 3){
      Cola <- ES[4:length(ES)]
      TE <- min(Limite[Cola])
      idA <- Cola[which.min(Limite[Cola])]
      Esp <- TE - A[idA]
    } else {
      TE <- Inf
    }
    
    # Caso 0: abandono
    if(TE == min(TA, T1, T2, TE)){
      t <- TE
      Cola <- ES[4:length(ES)]
      idA <- Cola[which.min(Limite[Cola])]
      Abandono <- c(Abandono, t)
      Espera[idA] <- Esp
      D[idA] <- t
      ES[1] <- ES[1] - 1
      pos <- match(idA, ES[4:length(ES)]) + 3
      ES <- ES[-pos]
    }
    
    # Caso 1: llegada
    else if(TA == min(TA, T1, T2, TE)){
      t <- TA
      NNA <- NNA + 1
      TA <- t + Tllegada()
      A[NNA] <- t
      if(ES[1] == 0){
        ES <- c(1, NNA, 0)
        TS1 <- Tservicio1()
        T1 <- t + TS1
        Tiempos[NNA] <- TS1
        Espera[NNA] <- 0
        S[NNA] <- 1
        
      } else if(ES[1] == 1 & ES[2] != 0){
        ES[1] <- 2
        ES[3] <- NNA
        TS2 <- Tservicio2()
        T2 <- t + TS2
        Tiempos[NNA] <- TS2
        Espera[NNA] <- 0
        S[NNA] <- 2
        
      } else if(ES[1] == 1 & ES[3] != 0){
        ES[1] <- 2
        ES[2] <- NNA
        TS1 <- Tservicio1()
        T1 <- t + TS1
        Tiempos[NNA] <- TS1
        Espera[NNA] <- 0
        S[NNA] <- 1
        
      } else {
        ES[1] <- ES[1] + 1
        ES <- c(ES, NNA)
        Limite[NNA] <- t + Tespera()
      }
      
      if(TA > TT){
        TA <- Inf
      }
    }
    
    # Caso 2: salida del cajero 1
    else if(T1 == min(TA, T1, T2, TE)){
      t <- T1
      C1 <- C1 + 1
      D[ES[2]] <- t
      
      if(ES[1] == 1){
        ES <- c(0)
        T1 <- Inf
        
      } else if(ES[1] == 2){
        ES[1] <- 1
        ES[2] <- 0
        T1 <- Inf
        
      } else {
        id <- ES[4]
        Espera[id] <- t - A[id]
        
        ES[1] <- ES[1] - 1
        ES[2] <- id
        ES <- ES[-4]
        
        TS1 <- Tservicio1()
        T1 <- t + TS1
        Tiempos[id] <- TS1
        S[id] <- 1
      }
    }
    
    # Caso 3: salida del cajero 2
    else if(T2 == min(TA, T1, T2, TE)){
      t <- T2
      C2 <- C2 + 1
      D[ES[3]] <- t
      
      if(ES[1] == 1){
        ES <- c(0)
        T2 <- Inf
        
      } else if(ES[1] == 2){
        ES[1] <- 1
        ES[3] <- 0
        T2 <- Inf
        
      } else {
        id <- ES[4]
        Espera[id] <- t - A[id]
        
        ES[1] <- ES[1] - 1
        ES[3] <- id
        ES <- ES[-4]
        
        TS2 <- Tservicio2()
        T2 <- t + TS2
        Tiempos[id] <- TS2
        S[id] <- 2
      }
    }
  }
  
  return(list(
    TArribo = A,
    TSalidas = D,
    Servidor = S,
    Duracion = Tiempos,
    Espera = Espera,
    Abandono = Abandono
  ))
}

res <- sle2p(TT = 480)
# a)
masc1 <- res$Servidor == 1 & !is.na(res$Servidor)
masc2 <- res$Servidor == 2 & !is.na(res$Servidor)
cat("Tiempo medio de espera en Servidor 1:", mean(res$TSalida[masc1]- res$TArribo[masc1] - res$Duracion[masc1]))
cat("Tiempo medio de espera en Servidor 2:", mean(res$TSalida[masc2]- res$TArribo[masc2] - res$Duracion[masc2]))

# b)
cat("Tasa media de abandono: ", length(res$Abandono) /length(res$TArribo)* 100, " %")
masc <- !is.na(res$Servidor)
cat("Tiempo medio de permanencia en el sistema:", mean(res$TSalida[masc]- res$TArribo[masc]))

# c)
Prob <- numeric(1000)

for(i in 1:1000){
  res <- sle2p(TT = 480)
  N1 <- sum(res$Servidor == 1& !is.na(res$Servidor))
  N2 <- sum(res$Servidor == 2& !is.na(res$Servidor))
  Prob[i] <- (N1 / (N1 + N2)) > 0.60
}
cat("P(Cajero 1 > 60%) = ", mean(Prob))

# d)
cat("Porcentaje de utilizacion Cajero 1:", sum(res$Duracion[masc1])/480)
cat("Porcentaje de utilizacion Cajero 2:", sum(res$Duracion[masc2])/480)


###############
# Ejercicio 2 #
###############

# Función de tiempos entre llegadas
Tllegada <- function(t){
  if(t >= 180){
    return(Inf)
  } else if(t < 60){
    lambda <- 1/2.5
    limite <- 60
  } else if(t < 120){
    lambda <- 1/1.2
    limite <- 120
  } else {
    lambda <- 1/2
    limite <- 180
  }
  
  x <- rexp(1, rate = lambda)
  
  if(x <= limite - t){
    return(x)
  } else {
    return((limite - t) + Tllegada(limite))
  }
}

# Tiempos de servicio del cajero 1
Tservicio1 <- function(){
  return(rlnorm(1, meanlog = 1.0, sdlog = 0.35))
}

# Tiempos de servicio del cajero 2
Tservicio2 <- function(){
  valor <- rnorm(1, mean = 5, sd = 1.5)
  if(valor < 1){
    return(1)
  } else {
    return(valor)
  }
}

# Tiempos de servicio del cajero 3
Tservicio3 <- function(){
  valor <- rnorm(1, mean = 5.5, sd = 1.8)
  if(valor < 1){
    return(1)
  } else {
    return(valor)
  }
}

# Tiempo de espera
Tespera <- function(){
  return(rexp(1, rate = 1/10))
}


sle3p <- function(TT){
  t <- NNA <- C1 <- C2 <- C3 <- 0
  ES <- c(0)
  A <- D <- S <- Tiempos <- Espera <- c()
  Abandono <- c()
  Limite <- c()
  TA <- Tllegada(0)
  TE <- Tespera()
  Esp <- TE
  if(TA >= TT) TA <- Inf
  T1 <- T2 <- T3 <- Inf
  while(TA < Inf || ES[1] > 0){
   
    # Programar el próximo abandono
    if(length(ES) > 4){
      Cola <- ES[5:length(ES)]
      idA <- Cola[which.min(Limite[Cola])]
      TE <- Limite[idA]
    } else {
      TE <- Inf
    }
    # Caso 0: abandono
    if(TE <= min(TA, T1, T2, T3)){
      t <- TE
      Cola <- ES[5:length(ES)]
      idA <- Cola[which.min(Limite[Cola])]
      Abandono <- c(Abandono, idA)
      pos <- match(idA, ES[5:length(ES)]) + 4
      ES <- ES[-pos]
      ES[1] <- ES[1] - 1
    }
    
    # Caso 1: llegada
    else if(TA == min(TA, T1, T2, T3, TE)){
      t <- TA
      NNA <- NNA + 1
      A[NNA] <- t
      
      TA <- t + Tllegada(t)
      if(TA >= TT) TA <- Inf
      
      if(ES[1] == 0){
        ES <- c(1, NNA, 0, 0)
        TS1 <- Tservicio1()
        T1 <- t + TS1
        Tiempos[NNA] <- TS1
        Espera[NNA] <- 0
        S[NNA] <- 1
        
      } else if(ES[2] == 0){
        ES[1] <- ES[1] + 1
        ES[2] <- NNA
        TS1 <- Tservicio1()
        T1 <- t + TS1
        Tiempos[NNA] <- TS1
        Espera[NNA] <- 0
        S[NNA] <- 1
        
      } else if(ES[3] == 0){
        ES[1] <- ES[1] + 1
        ES[3] <- NNA
        TS2 <- Tservicio2()
        T2 <- t + TS2
        Tiempos[NNA] <- TS2
        Espera[NNA] <- 0
        S[NNA] <- 2
        
      } else if(ES[4] == 0){
        ES[1] <- ES[1] + 1
        ES[4] <- NNA
        TS3 <- Tservicio3()
        T3 <- t + TS3
        Tiempos[NNA] <- TS3
        Espera[NNA] <- 0
        S[NNA] <- 3
        
      } else {
        ES[1] <- ES[1] + 1
        ES <- c(ES, NNA)
        Limite[NNA] <- t + Tespera()
      }
    }
    
    # Caso 2: salida del cajero 1
    else if(T1 == min(TA, T1, T2, T3, TE)){
      t <- T1
      C1 <- C1 + 1
      D[ES[2]] <- t
      
      if(length(ES) > 4){
        id <- ES[5]
        Espera[id] <- t - A[id]
        
        ES[2] <- id
        ES <- ES[-5]
        
        TS1 <- Tservicio1()
        T1 <- t + TS1
        Tiempos[id] <- TS1
        S[id] <- 1
        
      } else {
        ES[1] <- ES[1] - 1
        ES[2] <- 0
        T1 <- Inf
        
        if(ES[1] == 0) ES <- c(0)
      }
    }
    
    # Caso 3: salida del cajero 2
    else if(T2 == min(TA, T1, T2, T3, TE)){
      t <- T2
      C2 <- C2 + 1
      D[ES[3]] <- t
      
      if(length(ES) > 4){
        id <- ES[5]
        Espera[id] <- t - A[id]
        
        ES[3] <- id
        ES <- ES[-5]
        
        TS2 <- Tservicio2()
        T2 <- t + TS2
        Tiempos[id] <- TS2
        S[id] <- 2
        
      } else {
        ES[1] <- ES[1] - 1
        ES[3] <- 0
        T2 <- Inf
        
        if(ES[1] == 0) ES <- c(0)
      }
    }
    
    # Caso 4: salida del cajero 3
    else if(T3 == min(TA, T1, T2, T3, TE)) {
      t <- T3
      C3 <- C3 + 1
      D[ES[4]] <- t
      
      if(length(ES) > 4){
        id <- ES[5]
        Espera[id] <- t - A[id]
        
        ES[4] <- id
        ES <- ES[-5]
        
        TS3 <- Tservicio3()
        T3 <- t + TS3
        Tiempos[id] <- TS3
        S[id] <- 3
        
      } else {
        ES[1] <- ES[1] - 1
        ES[4] <- 0
        T3 <- Inf
        
        if(ES[1] == 0) ES <- c(0)
      }
    }
  }
  
  return(list(
    TArribo = A,
    TSalida = D,
    Servidor = S,
    Duracion = Tiempos,
    Espera = Espera,
    Abandono = Abandono
  ))
}

N1 <- N2 <- N3 <- numeric(1000)
W1 <- W2 <- W3 <- 0
n1 <- n2 <- n3 <- 0
AbandonosPico <- 0
LlegadasPico <- 0
for(i in 1:1000){
  res <- sle3p(TT = 180)
  N1[i] <- sum(res$Servidor == 1 & !is.na(res$Servidor))
  N2[i] <- sum(res$Servidor == 2 & !is.na(res$Servidor))
  N3[i] <- sum(res$Servidor == 3 & !is.na(res$Servidor))
  
  # Identificar clientes atendidos por cada cajero
  id1 <- which(!is.na(res$Servidor) & res$Servidor == 1)
  id2 <- which(!is.na(res$Servidor) & res$Servidor == 2)
  id3 <- which(!is.na(res$Servidor) & res$Servidor == 3)
  
  W1 <- W1 + sum(res$TSalida[id1]- res$TArribo[id1] - res$Duracion[id1])
  W2 <- W2 + sum(res$TSalida[id2]- res$TArribo[id2] - res$Duracion[id2])
  W3 <- W3 + sum((res$TSalida[id3] - res$TArribo[id3] - res$Duracion[id3])[
    (res$TSalida[id3] - res$TArribo[id3] - res$Duracion[id3]) > 0
  ])
  
  n1 <- n1 + length(id1)
  n2 <- n2 + length(id2)
  n3 <- n3 + length(id3)
  idsPico <- which(res$TArribo >= 60 & res$TArribo < 120)
  LlegadasPico <- LlegadasPico + length(idsPico)
  AbandonosPico <- AbandonosPico +
    sum(res$Abandono %in% idsPico)
}

# a)
cat("Promedio de clientes atendidos:\n")
cat("Cajero 1:", mean(N1), "\n")
cat("Cajero 2:", mean(N2), "\n")
cat("Cajero 3:", mean(N3), "\n")

cat("\nTiempo medio de espera:\n")
cat("Cajero 1:", W1/n1, "\n")
cat("Cajero 2:", W2/n2, "\n")
cat("Cajero 3:", W3/n3, "\n")

# b) 
cat("P(N1 >= 2*N2) =", mean(N1 >= 2*N2))
cat("P(N1 >= 2*N2 y N1 >= 2*N3) =", mean(N1 >= 2*N2 & N1 >= 2*N3))

# c)
cat("Porcentaje medio de abandono en el tramo de mayor afluencia:", AbandonosPico / LlegadasPico * 100, "%")