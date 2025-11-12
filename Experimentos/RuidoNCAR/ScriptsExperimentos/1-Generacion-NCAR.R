# Definición del directorio de trabajo
library(rstudioapi)
setwd(dirname(getActiveDocumentContext()$path))  

# Instalación y carga de la libreria para generar datos
library(remotes)
install_github("dmgalicia/ClassNoise")
library(ClassNoise)

# Librerias usadas
library(dplyr)
library(RWeka)
library(bnlearn)
library(groupdata2)

# Datos para la ejecución
datos <- c("qb", "mux11")
niveles  <- c(0.0, 0.1, 0.2, 0.3, 0.4)
muestras <- c(1000, 2500, 5000, 7500, 10000, 25000, 50000, 75000, 100000, 500000)

# Carga de datos
data(list = datos)
dataframes <- list(qb, mux11)

# Generación de datos por dominio, nivel de ruido y número de ejemplos
for (i in 1:2){
  estructura <- read.bif(paste("../../EstruturasRB/", datos[i], ".bif", sep = ""))
  ejemplosUnicos <- dataframes[[i]] |> group_by_all() |> summarise(.groups = "keep") |> as.data.frame()
  for (nivel in niveles){
    modelo <- NCAR(data = dataframes[[i]], noise = nivel, net = estructura)
    for (tamaño in muestras){
      mejor <- NULL
      mejorRuido <- 1000
      if(nivel == 0){
        if(i == 1){
          mejor <- rbn(modelo$parameters, tamaño*5)
          df <- inner_join(mejor, ejemplosUnicos, by = names(ejemplosUnicos))
          Eb <- tamaño * sum(qb$Class == "B")/nrow(qb)
          Cb <- sample_n(filter(df, Class == "B"), Eb)
          Cnb <- sample_n(filter(df, Class == "NB"), tamaño-Eb)
          mejor <- rbind(Cb, Cnb)
          mejorRuido <- 0
        }else{
          mejor <- rbn(modelo$parameters, tamaño)
          mejorRuido <- 0
        }
      }else{
        for (j in 1:500){
          if(i == 1){
            generados <- rbn(modelo$parameters, tamaño*5)
            df <- inner_join(generados, ejemplosUnicos, by = names(ejemplosUnicos))
            Eb <- tamaño * sum(qb$Class == "B")/nrow(qb)
            Cb <- sample_n(filter(df, Class == "B"), Eb)
            Cnb <- sample_n(filter(df, Class == "NB"), tamaño-Eb)
            generados <- rbind(Cb, Cnb)
          }else{
            generados <- rbn(modelo$parameters, tamaño)
          }
          ruido <- generados |> filter(Class != ObservedClass) %>% nrow() / tamaño
          diferencia <- nivel - ruido
          if(diferencia < 0 & ruido < mejorRuido){
            mejor <- generados
            mejorRuido <- ruido
          }
        }
      }
      mejor <- lapply(mejor, factor) |> as.data.frame()
      cat("Tamaño de muestra:", tamaño, 
          "Error esperado:",    nivel, 
          "Error real:",        mejorRuido,
          "Inconsistencias",    
          ClassNoise::inconsistency(mejor |>  mutate(ObservedClass = NULL, Error = NULL))$pct, "\n")
      nombre <- paste("../DatosNCAR/", datos[i], "-", nivel*100, "-", tamaño, ".arff", sep = "")
      write.arff(mejor, file = nombre)
    }
  }
}

# Validación cruzada de 10 pliegues repetida 10 veces
for (i in 1:2){
  for (nivel in niveles){
    for (tamaño in muestras){
      df <- read.arff(paste("../DatosNCAR/", datos[i], "-", nivel*100, "-", tamaño, ".arff", sep = ""))
      pliegue <- 1
      for (j in 1:10){
        idx <- data.frame(id = 1:nrow(df))
        idx <- fold(idx, k = 10)
        for (k in 1:10){
          train <- idx |> filter(`.folds` != k) |> ungroup() |> mutate(.folds = NULL) |> unlist()
          test  <- idx |> filter(`.folds` == k) |> ungroup() |> mutate(.folds = NULL) |> unlist()
          write.arff(df[train,], 
                     paste("../PlieguesCV/", datos[i], "-", nivel*100, "-", tamaño, "-train-", pliegue, ".arff", sep = ""))
          write.arff(df[test,], 
                     paste("../PlieguesCV/", datos[i], "-", nivel*100, "-", tamaño, "-test-" , pliegue, ".arff", sep = ""))
          pliegue <- pliegue + 1 
        }
      }
    }
  }
}

