library(dplyr)

IDF <- function(datos, conservarEmp = F){
  #Función que regresa los indices de las instancias que no son inconsistencias
  atributos <- names(datos)
  clase <- tail(atributos, 1)
  atributos <- atributos[1:(length(atributos)-1)]
  #Grupos de ejemplos con valores de atributos iguales
  datos$n <- seq(1, nrow(datos))
  unicos <- datos |> group_by_at(atributos) |> 
    summarise(indices = list(n) ,.groups = "keep") 
  #Indices de ejemplos inconsistentes
  descartadas = c()
  conservadas = c()
  #Recoleccion de indices
  for (i in unicos$indices){
    if (length(unlist(unique(datos[i,clase]))) > 1){
      conteos <- table(datos[i,clase])
      clases <- unlist(dimnames(conteos))
      valores <- as.numeric(conteos)
      max <- -Inf
      maxClase <- NULL
      empate <- F
      #Verificacion de clase mayoritaria
      for (j in 1:length(clases)){
        if (valores[j] > max){
          max <- valores[j]
          maxClase <- clases[j]
          empate <- F
        } else if (valores[j] == max){
          empate = T
        }
      }
      #Verificacion de empates
      if(empate == T & conservarEmp == T){
        conservadas <- c(conservadas, unlist(i))
      }
      if(empate == T & conservarEmp == F){
        descartadas <- c(descartadas, unlist(i))
      } else{
        descartadas <- c(descartadas, unlist(i)[datos[i,clase] != maxClase])
        conservadas <- c(conservadas, unlist(i)[datos[i,clase] == maxClase])
      }
    }
    else{
      conservadas <- c(conservadas, unlist(i))
    }
  }
  #Resultado, puede modificarse para regresar indices de inconsistencias
  list(conserved = list(as.numeric(conservadas)), 
       deleted = list(as.numeric(descartadas)))
}