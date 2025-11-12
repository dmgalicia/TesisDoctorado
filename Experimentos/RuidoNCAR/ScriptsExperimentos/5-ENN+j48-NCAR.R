# Definición del directorio de trabajo
library(rstudioapi)
setwd(dirname(getActiveDocumentContext()$path))  

# Instalación y carga de la libreria para generar datos
install.packages(c('RWeka', 'kknn', 'caret', 'e1071', 'randomForest', 'rJava'))
library(remotes)
install_github("dmgalicia/ClassNoise")
devtools::install_github("melissakey/NoiseFiltersR")

# Librerias usadas
library(dplyr)
library(RWeka)
library(kknn)
library(caret)
library(e1071)
library(randomForest)
library(rJava)
library(ClassNoise)
library(NoiseFiltersR)

# Funciones usadas
source("../../FuncionesGenerales/Filtros.R")
source("../../FuncionesGenerales/DivergenciaKL.R")

# Datos para la ejecución
datos <- c("qb", "mux11")
niveles  <- c(0.0, 0.1, 0.2, 0.3, 0.4)
muestras <- c(1000, 2500, 5000, 7500, 10000, 25000)


# Carga de datos
data(list = datos)
dataframes <- list(qb, mux11)


resultados <- "Conjunto,Ruido,Tamaño,Filtro,Pliegue,Tiempo,Reduccion,F4,Inconsistencias,ER1,ER2,Precision,AUC,Nodos"
pliegue <- 1
for (i in seq(length(datos))){
  for (nivel in niveles){
    for (tamaño in muestras){
      print(c(datos[i], nivel*100, tamaño))
      t1 <- Sys.time()
      for (j in 1:100){
        if (i %% 10 == 0){print(i)}
        train <- read.arff(paste("../PlieguesCV/", datos[i], "-", nivel*100, "-", tamaño, "-train-", j, ".arff", sep = ""))
        test  <- read.arff(paste("../PlieguesCV/", datos[i], "-", nivel*100, "-", tamaño, "-test-",  j, ".arff", sep = ""))
        trainO <- train
        train <- train |> mutate(Class = NULL, Error = NULL, Class = ObservedClass, ObservedClass = NULL) |> as.data.frame()
        test  <- test  |> mutate(Error = NULL, ObservedClass = NULL)|> as.data.frame()
        inicio <- Sys.time()
        filtro <- ENN(Class~., data = train)
        fin <- Sys.time()
        modelo <- J48(Class~., data = filtro$cleanData)
        ventana <- trainO[!seq(1, nrow(train)) %in% filtro$remIdx,]
        f4 <- discF4(filtro$cleanData)$value
        inconsistencias <- inconsistency(filtro$cleanData)[[1]]
        write.arff(ventana, 
                   paste("../Ventanas/ENN+j48/", datos[i], "-", nivel*100, "-", tamaño, "-ventana-ENN-", j, ".arff", sep = "" ))
        reduccion <- (nrow(ventana)*100)/nrow(train)
        ER1 <- 100 - ((nrow(ventana |> filter(Error == "False")) * 100) / nrow(trainO |> filter(Error == "False")))
        ER2 <- (nrow(ventana |> filter(Error == "True")) * 100)  / nrow(trainO |> filter(Error == "True"))
        evaluacion <- evaluate_Weka_classifier(object = modelo, newdata = test, numFolds=0, class = T)
        resultados <- paste(resultados, "\n", datos[i], ",", nivel*100, ",", tamaño, ",", "ENN", ",", j, ",", 
                            sprintf(as.numeric(difftime(fin, inicio, units = "secs")), fmt = '%#.2f'), ",", 
                            sprintf(reduccion, fmt = '%#.2f'), ",", 
                            sprintf(f4*100, fmt = '%#.2f'), ",", 
                            sprintf(inconsistencias*100, fmt = '%#.2f'), ",",
                            sprintf(ER1, fmt = '%#.2f'), ",", 
                            sprintf(ER2, fmt = '%#.2f'), ",", 
                            sprintf(evaluacion$details["pctCorrect"], fmt = '%#.2f'), ",", 
                            sprintf(mean(evaluacion$detailsClass[,"areaUnderROC"])*100, fmt = '%#.2f'), ",", 
                            modelo$classifier$measureTreeSize(), sep = "") 
      }
      t2 <- Sys.time()
      print(t2-t1)
    }
  }
}

fileConn <- file("../ResultadosNCAR/5-ENN+j48-NCAR-8.txt")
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
        ventana <- read.arff(paste("../Ventanas/ENN+j48/", datos[i], "-", nivel*100, "-", tamaño, "-ventana-ENN-", j, ".arff", sep = "" ))
        ventana <- ventana |> mutate(Class = NULL, Error = NULL, Class = ObservedClass, ObservedClass = NULL)
        resultados <- c(resultados, dist_KL(train,ventana))
      }
    }
  }
}

df <- read.csv("../ResultadosNCAR/5-ENN+j48-NCAR.txt", stringsAsFactors = T)
df$DivergenciaKL <- resultados
write.csv(df, "../ResultadosNCAR/5-ENN+j48-NCAR-2.txt", row.names = F)
# 
# df <- read.csv("../ResultadosNCAR/5-ENN+j48-NCAR.txt", stringsAsFactors = T)

# df2 <- df |> group_by(Conjunto, Ruido, Tamaño,) |> 
#   summarise(Tiempo.mn = sprintf(mean(Tiempo), fmt = "%#.2f"), Tiempo.md = sprintf(median(Tiempo), fmt = "%#.2f"), Tiempo.ma = sprintf(max(Tiempo), fmt = "%#.2f"), Tiempo.mi = sprintf(min(Tiempo), fmt = "%#.2f"),
#             Reduccion.mn = sprintf(mean(Reduccion), fmt = "%#.2f"), Reduccion.md = sprintf(median(Reduccion), fmt = "%#.2f"), Reduccion.ma = sprintf(max(Reduccion), fmt = "%#.2f"), Reduccion.mi = sprintf(min(Reduccion), fmt = "%#.2f"),
#             F4.mn = sprintf(mean(F4), fmt = "%#.2f"), F4.md = sprintf(median(F4), fmt = "%#.2f"), F4.ma = sprintf(max(F4), fmt = "%#.2f"), F4.mi = sprintf(min(F4), fmt = "%#.2f"),
#             Inconsistencias.mn = sprintf(mean(Inconsistencias), fmt = "%#.2f"), Inconsistencias.md = sprintf(median(Inconsistencias), fmt = "%#.2f"), Inconsistencias.ma = sprintf(max(Inconsistencias), fmt = "%#.2f"), Inconsistencias.mi = sprintf(min(Inconsistencias), fmt = "%#.2f"),
#             ER1.mn = sprintf(mean(ER1), fmt = "%#.2f"), ER1.md = sprintf(median(ER1), fmt = "%#.2f"), ER1.ma = sprintf(max(ER1), fmt = "%#.2f"), ER1.mi = sprintf(min(ER1), fmt = "%#.2f"),
#             ER2.mn = sprintf(mean(ER2), fmt = "%#.2f"), ER2.md = sprintf(median(ER2), fmt = "%#.2f"), ER2.ma = sprintf(max(ER2), fmt = "%#.2f"), ER2.mi = sprintf(min(ER2), fmt = "%#.2f"),
#             Precision.mn = sprintf(mean(Precision), fmt = "%#.2f"), Precision.md = sprintf(median(Precision), fmt = "%#.2f"), Precision.ma = sprintf(max(Precision), fmt = "%#.2f"), Precision.mi = sprintf(min(Precision), fmt = "%#.2f"),
#             AUC.mn = sprintf(mean(AUC), fmt = "%#.2f"), AUC.md = sprintf(median(AUC), fmt = "%#.2f"), AUC.ma = sprintf(max(AUC), fmt = "%#.2f"), AUC.mi = sprintf(min(AUC), fmt = "%#.2f"),
#             Nodos.mn = sprintf(mean(Nodos), fmt = "%#.2f"), Nodos.md = sprintf(median(Nodos), fmt = "%#.2f"), Nodos.ma = sprintf(max(Nodos), fmt = "%#.2f"), Nodos.mi = sprintf(min(Nodos), fmt = "%#.2f"),
#             DivergenciaKL.mn = sprintf(mean(DivergenciaKL), fmt = "%#.4f"), DivergenciaKL.md = sprintf(median(DivergenciaKL), fmt = "%#.4f"), DivergenciaKL.ma = sprintf(max(DivergenciaKL), fmt = "%#.4f"), DivergenciaKL.mi = sprintf(min(DivergenciaKL), fmt = "%#.4f"),
#             .groups = 'keep')
# 
# write.csv(df2, "../ResumenesNCAR/5-Resumen-ENN+j48-NCAR.csv", row.names = F)

