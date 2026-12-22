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
Tservicio3 <- function(){
      return(rgamma(1, shape = 2.1004717, rate = 0.4697754))
}

#######################
# 1 servidor en serie #
#######################
sle1s <- function(TT){
  t <- NNA <- NND <- 0
  ES <- 0
  Hist_ES <- c() # Historial de ES
  Hist_t <- c() # Historial de t
  A <- D <- c()
  # Generamos el primer tiempo de llegada
  T0 <- Tllegada()
  TA <- T0
  TD <- Inf
  while(t < TT || ES > 0){ # La simulacion para si se sobrepasa el tiempo o no hay individuos
    # Caso 1
    if(TA <= TD  & TA <= TT){
      t <- TA
      NNA <- NNA + 1
      ES <- ES + 1
      TA <- t + Tllegada()
      if(ES == 1){
        TD <- t + Tservicio()
      }
      A[NNA] <- t
      Hist_ES <- c(Hist_ES,ES)
      Hist_t <- c(Hist_t,t)
    }
    # Caso 2
    if(TD < TA &  TD <= TT){
      t <- TD
      ES <- ES - 1
      NND <- NND + 1
      if(ES == 0){
        TD <- Inf
      } else {
        TD <- t + Tservicio()
      }
      D[NND] <- t
      Hist_ES <- c(Hist_ES,ES)
      Hist_t <- c(Hist_t,t)
    }
    # Caso 3
    if(min(TA, TD)> TT & ES > 0){
      t <- TD
      ES <- ES - 1
      NND <- NND + 1
      if(ES > 0){
        TD <- t + Tllegada()
      }
      D[NND] <- t
      Hist_ES <- c(Hist_ES,ES)
      Hist_t <- c(Hist_t,t)
    }
    # Caso 4
    if(min(TA, TD) > TT & ES == 0){
      Tp <- max(t-TT, 0)   # Tiempo Extra: tiempo en atender a los individuos luego de haber cerrado
    }
  }
  return(list(TiemposArribo = A, TiemposSalida = D, TiempoExtra = Tp, Sistema  = Hist_ES, Eventos_tiempo = Hist_t))
}

#########################
# 2 servidores en serie #
#########################
sle2s <- function(TT){
  t <- NNA <- NND <- 0
  A1 <- A2 <- D <- c()
  ES <- c(0,0)
  TA <- Tllegada()
  T1 <- T2 <- Inf
  while(TA <= TT || max(ES)>0){
    if(TA == min(TA, T1, T2)){ # Hay un arribo pero los nodos estan ocupados
      t <- TA
      NNA <- NNA + 1
      ES[1] <- ES[1] + 1
      TA <- t + Tllegada()
      if(TA > TT){
        TA <- Inf
      }
      if(ES[1] == 1){
        T1 <- t + Tservicio()
      }
      A1[NNA] <- t
    }
    if(T1 == min(TA, T1, T2)){ # Se desocupa el servidor 1 antes del arribo
      t <- T1
      ES[1] <- ES[1] - 1
      ES[2] <- ES[2] + 1
      if(ES[1] == 0){
        T1 <- Inf
      } else {
        T1 <- t  + Tservicio()
      }
      if(ES[2] == 1){
        T2 <- t  + Tservicio()
      }
      A2[NNA - ES[1]] <- t 
    }
    if(T2 == min(TA, T1, T2)){ # Se desocupa el servidor 2 antes del arribo
      t <- T2
      NND <- NND + 1
      ES[2] <- ES[2] - 1
      if(ES[2] == 0){
        T2 <- Inf
      } else {
        T2 <- t + Tservicio()
      }
      D[NND] <- t
    }
  }
  return(list(ArriboS1 = A1, ArriboS2 = A2, Salidas = D))
}

############################
# 2 servidores en paralelo #
############################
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

############################
# 3 servidores en paralelo #
############################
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
        Tiempos[NNA] <- TS3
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
        Tiempos[NNA] <- T3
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