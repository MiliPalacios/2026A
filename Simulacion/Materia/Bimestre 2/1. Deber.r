# Milena Palacios
# Simulacion de 3 sistemas en paralelo
sle3p <- function(TT){
t <- NNA <- C1 <- C2 <- C3 <- 0
ES <- c(0)
A <- D <- S <- Tiempos <- c()
TA <- Tllegada()
T1 <- T2 <- T3 <- Inf
while(TA < TT || ES[1] > 0){
# Caso 1
  if(TA  == min(TA, T1, T2, T3)){
    t <- TA
    NNA <- NNA + 1
    TA <- t + Tllegada()
    A[NNA] <- t
    if(ES[1] == 0){
      ES <- c(1, NNA, 0, 0)
      TS1 <- Tservicio1()
      T1 <- t + TS1
      Tiempos[NNA] <- TS1
    } else if (ES[1] == 1 & ES[2] != 0){
      ES[1] <- 2
      ES[3] <- NNA
      TS2 <- Tservicio2()
      T2 <- t + TS2
      Tiempos[NNA] <- TS2
    } else if(ES[1] == 1 & ES[3] != 0){
      ES[1] <- 2
      ES[4] <- NNA
      TS3 <- Tservicio2()
      T3 <- t + TS3
      Tiempos[NNA] <- T3
    } else if(ES[1] == 1 & ES[4] != 0){
        ES[1] <- 2
        ES[2] <- NNA
        TS1 <- Tservicio1()
        T1 <- t + TS1
        Tiempos[NNA] <- TS1
    } else if(ES[1] == 2 & ES[2] != 0 & ES[3] != 0){
        ES[1] <- 3
        ES[4] <- NNA
        TS3 <- Tservicio2()
        T3 <- t + TS3
        Tiempos[NNA] <- TS3
    } else if(ES[1] == 2 & ES[2] != 0 & ES[4] != 0){
        ES[1] <- 3
        ES[3] <- NNA
        TS2 <- Tservicio2()
        T2 <- t + TS2
        Tiempos[NNA] <- TS2
    } else if(ES[1] == 2 & ES[3] != 0 & ES[4] != 0){
        ES[1] <- 3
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
  if(T1  == min(TA, T1, T2, T3)){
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
    } else if(ES[1] == 3){
      ES[1] <- 2
      ES[2] <- 0
      T1 <- Inf
    } else {
      ES[1] <- ES[1] - 1
      ES[2] <- ES[5]
      ES <- ES[-5] # Eliminamos la quinta posicion
      TS1 <- Tservicio1()
      T1 <- t + TS1
      Tiempos[ES[2]] <- TS1
    }
  }

  # Caso 3
  if(T2  == min(TA, T1, T2, T3)){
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
    } else if(ES[1] == 3){
      ES[1] <- 2
      ES[3] <- 0
      T2 <- Inf
    } else {
      ES[1] <- ES[1] - 1
      ES[3] <- ES[5]
      ES <- ES[-5] # Eliminamos la quinta posicion
      TS2 <- Tservicio2()
      T2 <- t + TS2
      Tiempos[ES[3]] <- TS2
    }
  }

  # Caso 4
  if(T3  == min(TA, T1, T2, T3)){
    t <- T3
    C3 <- C3 + 1
    D[ES[4]] <- t # Registra la salida del servidor 2
    S[ES[4]] <- 3
    if(ES[1] == 1){
      ES <- c(0)
      T3 <- Inf
    } else if(ES[1] == 2){
      ES[1] <- 1
      ES[4] <- 0
      T3 <- Inf
    } else if(ES[1] == 3){
      ES[1] <- 2
      ES[4] <- 0
      T3 <- Inf
    } else {
      ES[1] <- ES[1] - 1
      ES[4] <- ES[5]
      ES <- ES[-5] # Eliminamos la quinta posicion
      TS3 <- Tservicio3()
      T3 <- t + TS3
      Tiempos[ES[4]] <- TS3
    }
  }
}
  return(list(TArribo = A, TSalida = D, Servidor = S, Duracion = Tiempos))
}