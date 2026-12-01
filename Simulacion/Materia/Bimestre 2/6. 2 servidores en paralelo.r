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

sle2p <- function(TT){
A1 <- A2 <- D <- c()
t <- NNA <- C1 <- C2 <-0
ES <- c(0)
TA <- Tllegada()
T1 <- T2 <- Inf
while(t < TT || max(ES) > 0){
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
  }

  # Caso 2
  if(T1  == min(TA, T1, T2)){
    t <- T1
    C1 <- C1 + 1
    D[] <- t
    if(ES[1] == 1){
      T1 <- Inf
    }

  }
}
}
  