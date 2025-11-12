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

# Funciones usadas
source("../../FuncionesGenerales/Windowings.R")
source("../../FuncionesGenerales/Filtros.R")
source("../../FuncionesGenerales/DivergenciaKL.R")

# Datos para la ejecución
datos <- c("mux11")
niveles  <- c(0.0, 0.1, 0.2, 0.3, 0.4)
muestras <- c(1000, 2500, 5000, 7500, 10000, 25000, 50000, 75000, 100000, 500000)

# Carga de datos
data(list = datos)
dataframes <- list(qb, mux11)


resultados <- "Conjunto,Ruido,Tamaño,Pliegue,Tiempo,Iteraciones,Reduccion,F4,Inconsistencias,ER1,ER2,Precision,AUC,Nodos"
pliegue <- 1
for (i in seq(length(datos))){
  for (nivel in niveles){
    for (tamaño in muestras){
      print(c(datos[i], nivel*100, tamaño))
      for (j in 1:100){
        train <- read.arff(paste("../PlieguesCV/", datos[i], "-", nivel*100, "-", tamaño, "-train-", j, ".arff", sep = ""))
        test  <- read.arff(paste("../PlieguesCV/", datos[i], "-", nivel*100, "-", tamaño, "-test-",  j, ".arff", sep = ""))
        trainO <- train
        train <- train |> mutate(Class = NULL, Error = NULL, Class = ObservedClass, ObservedClass = NULL)
        test  <- test  |> mutate(Error = NULL, ObservedClass = NULL)
        inicio <- Sys.time()
        filtro <- IDF(train)
        trainO2 <- trainO[unlist(filtro$conserved),]
        train <- train[unlist(filtro$conserved),]
        rwindowing <- windowing(train)
        fin <- Sys.time()
        modelo <- rwindowing$model
        ventana <- trainO2[rwindowing$window,]
        f4 <- discF4(train[rwindowing$window,])$value
        inconsistencias <- inconsistency(train[rwindowing$window,])[[1]]
        write.arff(ventana, 
                   paste("../Ventanas/Windowing+FI+j48/", datos[i], "-", nivel*100, "-", tamaño, "-ventana-", j, ".arff", sep = "" ))
        reduccion <- (nrow(ventana)*100)/nrow(train)
        ER1 <- 100 - ((nrow(ventana |> filter(Error == "False")) * 100) / nrow(trainO |> filter(Error == "False")))
        ER2 <- (nrow(ventana |> filter(Error == "True")) * 100)  / nrow(trainO |> filter(Error == "True"))
        evaluacion <- evaluate_Weka_classifier(object = modelo, newdata = test, numFolds=0, class = T)
        resultados <- paste(resultados, "\n", datos[i], ",", nivel*100, ",", tamaño, ",", j, ",", 
                            sprintf(as.numeric(difftime(fin, inicio, units = "secs")), fmt = '%#.2f'), ",", 
                            rwindowing$iterations, ",", 
                            sprintf(reduccion, fmt = '%#.2f'), ",", 
                            sprintf(f4*100, fmt = '%#.2f'), ",", 
                            sprintf(inconsistencias*100, fmt = '%#.2f'), ",", 
                            sprintf(ER1, fmt = '%#.2f'), ",", 
                            sprintf(ER2, fmt = '%#.2f'), ",", 
                            sprintf(evaluacion$details["pctCorrect"], fmt = '%#.2f'), ",", 
                            sprintf(mean(evaluacion$detailsClass[,"areaUnderROC"])*100, fmt = '%#.2f'), ",", 
                            modelo$classifier$measureTreeSize(), sep = "") 
      }
    }
  }
}

fileConn <- file("../ResultadosNCAR/6-Windowing+FI+j48-NCAR.txt")
writeLines(resultados, fileConn)
close(fileConn)

resultados <- c()
pliegue <- 1
for (i in seq(length(datos))){
  for (nivel in niveles){
    for (tamaño in muestras){
      print(c(datos[i], nivel*100, tamaño))
      for (j in 1:100){
        train <- read.arff(paste("../PlieguesCV/", datos[i], "-", nivel*100, "-", tamaño, "-train-", j, ".arff", sep = ""))
        train <- train |> mutate(Class = NULL, Error = NULL, Class = ObservedClass, ObservedClass = NULL)
        ventana <- read.arff(paste("../Ventanas/Windowing+FI+j48/", datos[i], "-", nivel*100, "-", tamaño, "-ventana-", j, ".arff", sep = "" ))
        ventana <- ventana |> mutate(Class = NULL, Error = NULL, Class = ObservedClass, ObservedClass = NULL)
        resultados <- c(resultados, dist_KL(train,ventana))
      }
    }
  }
}

df <- read.csv("../ResultadosNCAR/6-Windowing+FI+j48-NCAR.txt", stringsAsFactors = T) 
df$DivergenciaKL <- resultados
write.csv(df, "../ResultadosNCAR/6-Windowing+FI+j48-NCAR.txt", row.names = F)

df2 <- df |> group_by(Conjunto, Ruido, Tamaño,) |> 
  summarise(Tiempo.mn = sprintf(mean(Tiempo), fmt = "%#.2f"), Tiempo.md = sprintf(median(Tiempo), fmt = "%#.2f"), Tiempo.ma = sprintf(max(Tiempo), fmt = "%#.2f"), Tiempo.mi = sprintf(min(Tiempo), fmt = "%#.2f"),
            Iteraciones.mn = sprintf(mean(Iteraciones), fmt = "%#.2f"), Iteraciones.md = sprintf(median(Iteraciones), fmt = "%#.2f"), Iteraciones.ma = sprintf(max(Iteraciones), fmt = "%#.2f"), Iteraciones.mi = sprintf(min(Iteraciones), fmt = "%#.2f"),
            Reduccion.mn = sprintf(mean(Reduccion), fmt = "%#.2f"), Reduccion.md = sprintf(median(Reduccion), fmt = "%#.2f"), Reduccion.ma = sprintf(max(Reduccion), fmt = "%#.2f"), Reduccion.mi = sprintf(min(Reduccion), fmt = "%#.2f"),
            F4.mn = sprintf(mean(F4), fmt = "%#.2f"), F4.md = sprintf(median(F4), fmt = "%#.2f"), F4.ma = sprintf(max(F4), fmt = "%#.2f"), F4.mi = sprintf(min(F4), fmt = "%#.2f"),
            Inconsistencias.mn = sprintf(mean(Inconsistencias), fmt = "%#.2f"), Inconsistencias.md = sprintf(median(Inconsistencias), fmt = "%#.2f"), Inconsistencias.ma = sprintf(max(Inconsistencias), fmt = "%#.2f"), Inconsistencias.mi = sprintf(min(Inconsistencias), fmt = "%#.2f"),
            ER1.mn = sprintf(mean(ER1), fmt = "%#.2f"), ER1.md = sprintf(median(ER1), fmt = "%#.2f"), ER1.ma = sprintf(max(ER1), fmt = "%#.2f"), ER1.mi = sprintf(min(ER1), fmt = "%#.2f"),
            ER2.mn = sprintf(mean(ER2), fmt = "%#.2f"), ER2.md = sprintf(median(ER2), fmt = "%#.2f"), ER2.ma = sprintf(max(ER2), fmt = "%#.2f"), ER2.mi = sprintf(min(ER2), fmt = "%#.2f"),
            Precision.mn = sprintf(mean(Precision), fmt = "%#.2f"), Precision.md = sprintf(median(Precision), fmt = "%#.2f"), Precision.ma = sprintf(max(Precision), fmt = "%#.2f"), Precision.mi = sprintf(min(Precision), fmt = "%#.2f"),
            AUC.mn = sprintf(mean(AUC), fmt = "%#.2f"), AUC.md = sprintf(median(AUC), fmt = "%#.2f"), AUC.ma = sprintf(max(AUC), fmt = "%#.2f"), AUC.mi = sprintf(min(AUC), fmt = "%#.2f"),
            Nodos.mn = sprintf(mean(Nodos), fmt = "%#.2f"), Nodos.md = sprintf(median(Nodos), fmt = "%#.2f"), Nodos.ma = sprintf(max(Nodos), fmt = "%#.2f"), Nodos.mi = sprintf(min(Nodos), fmt = "%#.2f"),
            DivergenciaKL.mn = sprintf(mean(DivergenciaKL), fmt = "%#.4f"), DivergenciaKL.md = sprintf(median(DivergenciaKL), fmt = "%#.4f"), DivergenciaKL.ma = sprintf(max(DivergenciaKL), fmt = "%#.4f"), DivergenciaKL.mi = sprintf(min(DivergenciaKL), fmt = "%#.4f"),
            .groups = 'keep')


write.csv(df2, "../ResumenesNCAR/6-Resumen-Windowing+FI+j48-NCAR.csv", row.names = F)
