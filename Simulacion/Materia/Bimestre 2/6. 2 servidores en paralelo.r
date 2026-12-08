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

sle2p <- function(TT){
t <- NNA <- C1 <- C2 <- 0
ES <- c(0)
A <- D <- c()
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
      T1 <- t +  Tservicio1()
    } else if (ES[1] == 1 & ES[2] != 0){
      ES[1] <- 2
      ES[3] <- NNA
      T2 <- t + Tservicio2()
    } else if (ES[1] == 1 & ES[3] != 0){
      ES[1] <- 2
      ES[2] <- NNA
      T1 <- t + Tservicio1()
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
      T1 <- t + Tservicio1()
    }
  }

  # Caso 3
  if(T2  == min(TA, T1, T2)){
    t <- T2
    C2 <- C2 + 1
    D[ES[3]] <- t # Registra la salida del servidor 2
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
      T2 <- t + Tservicio2()
    }
  }
}
  return(list(TArribo = A, TSalidas = D))
}

sle2p(TT = 50)

sle3p <- function(TT){
t <- NNA <- C1 <- C2 <- C3 <- 0
ES <- c(0)
A <- D <- c()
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
      T1 <- t +  Tservicio1()
    } else if (ES[1] == 1 & ES[2] != 0){
      ES[1] <- 2
      ES[3] <- NNA
      T2 <- t + Tservicio2()
    } else if(ES[1] == 1 & ES[3] != 0){
        ES[1] <- 2
        ES[2] <- NNA
        T1 <- t + Tservicio1()
    } else if(ES[1] == 1 & ES[4] != 0){
        ES[1] <- 2
        ES[2] <- NNA
        T1 <- t + Tservicio1()
     } else if(ES[1] == 2 & ES[2] == 0){
        ES[1] <- 3
        ES[2] <- NNA
        T1 <- t + Tservicio1()
     } else if(ES[1] == 2 & ES[3] == 0){
        ES[1] <- 3
        ES[3] <- NNA
        T2 <- t + Tservicio2()
     } else if(ES[1] == 2 & ES[4] == 0){
        ES[1] <- 3
        ES[4] <- NNA
        T3 <- t + Tservicio3()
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
    if(ES[1] == 1){
      ES <- c(0)
      T1 <- Inf
    } else if(ES[1] == 2){
      ES[1] <- 1
      ES[2] <- 0
      T1 <- Inf
    } else {
      ES[1] <- ES[1] - 1
      ES[2] <- ES[5]
      ES <- ES[-5] # Eliminamos la cuarta posicion
      T1 <- t + Tservicio1()
    }
  }

  # Caso 3
  if(T2  == min(TA, T1, T2, T3)){
    t <- T2
    C2 <- C2 + 1
    D[ES[3]] <- t # Registra la salida del servidor 2
    if(ES[1] == 1){
      ES <- c(0)
      T2 <- Inf
    } else if(ES[1] == 2){
      ES[1] <- 1
      ES[3] <- 0
      T2 <- Inf
    } else {
      ES[1] <- ES[1] - 1
      ES[3] <- ES[5]
      ES <- ES[-5] # Eliminamos la cuarta posicion
      T2 <- t + Tservicio2()
    }
  }

  # Caso 4
  if(T3  == min(TA, T1, T2, T3)){
    t <- T3
    C3 <- C3 + 1
    D[ES[4]] <- t # Registra la salida del servidor 2
    if(ES[1] == 1){
      ES <- c(0)
      T3 <- Inf
    } else if(ES[1] == 2){
      ES[1] <- 1
      ES[4] <- 0
      T3 <- Inf
    } else {
      ES[1] <- ES[1] - 1
      ES[4] <- ES[5]
      ES <- ES[-5] # Eliminamos la cuarta posicion
      T3 <- t + Tservicio2()
    }
  }
}
  return(list(TArribo = A, TSalidas = D))
}