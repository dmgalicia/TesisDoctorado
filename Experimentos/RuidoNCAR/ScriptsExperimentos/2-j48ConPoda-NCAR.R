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
library(rJava)
options(java.parameters = "-Xmx8000m")

# Datos para la ejecución
datos <- c("qb", "mux11")
niveles  <- c(0.0, 0.1, 0.2, 0.3, 0.4)
muestras <- c(1000, 2500, 5000, 7500, 10000, 25000, 50000, 75000, 100000, 500000)

# Carga de datos
data(list = datos)
dataframes <- list(qb, mux11)


resultados <- "Conjunto,Ruido,Tamaño,Pliegue,Tiempo,Precision,AUC,Nodos"
pliegue <- 1
for (i in 1:2){
  for (nivel in niveles){
    for (tamaño in muestras){
      print(c(datos[i], nivel*100, tamaño))
      for (j in 1:100){
        train <- read.arff(paste("../PlieguesCV/", datos[i], "-", nivel*100, "-", tamaño, "-train-", j, ".arff", sep = ""))
        test  <- read.arff(paste("../PlieguesCV/", datos[i], "-", nivel*100, "-", tamaño, "-test-",  j, ".arff", sep = ""))
        train <- train |> mutate(Class = NULL, Error = NULL, Class = ObservedClass, ObservedClass = NULL)
        test  <- test  |> mutate(Error = NULL, ObservedClass = NULL)
        inicio <- Sys.time()
        modelo <- J48(Class~., data = train, control = Weka_control(U = F))
        fin <- Sys.time()
        evaluacion <- evaluate_Weka_classifier(object = modelo, newdata = test, numFolds=0, class = T)
        auc <- evaluacion$detailsClass[,"areaUnderROC"]
        auc[is.na(evaluacion$detailsClass[,"precision"])] <- 0
        resultados <- paste(resultados, "\n", datos[i], ",", nivel*100, ",", tamaño, ",", j, ",",
                            sprintf(as.numeric(difftime(fin, inicio, units = "secs")), fmt = '%#.2f'), ",", 
                            sprintf(evaluacion$details["pctCorrect"], fmt = '%#.2f'), ",", 
                            sprintf(sum(auc*(table(test$Class)/nrow(test)))*100, fmt = '%#.2f'), ",", 
                            modelo$classifier$measureTreeSize(), sep = "") 
      }
    }
  }
}

fileConn <- file("../ResultadosNCAR/2-j48ConPoda-NCAR.txt")
writeLines(resultados, fileConn)
close(fileConn)


df <- read.csv("../ResultadosNCAR/2-j48ConPoda-NCAR.txt")

df2 <- df |> group_by(Conjunto, Ruido, Tamaño,) |> 
  summarise(Tiempo.mn = sprintf(mean(Tiempo), fmt = "%#.2f"), Tiempo.md = sprintf(median(Tiempo), fmt = "%#.2f"), Tiempo.ma = sprintf(max(Tiempo), fmt = "%#.2f"), Tiempo.mi = sprintf(min(Tiempo), fmt = "%#.2f"),
            Precision.mn = sprintf(mean(Precision), fmt = "%#.2f"), Precision.md = sprintf(median(Precision), fmt = "%#.2f"), Precision.ma = sprintf(max(Precision), fmt = "%#.2f"), Precision.mi = sprintf(min(Precision), fmt = "%#.2f"),
            AUC.mn = sprintf(mean(AUC), fmt = "%#.2f"), AUC.md = sprintf(median(AUC), fmt = "%#.2f"), AUC.ma = sprintf(max(AUC), fmt = "%#.2f"), AUC.mi = sprintf(min(AUC), fmt = "%#.2f"),
            Nodos.mn = sprintf(mean(Nodos), fmt = "%#.2f"), Nodos.md = sprintf(median(Nodos), fmt = "%#.2f"), Nodos.ma = sprintf(max(Nodos), fmt = "%#.2f"), Nodos.mi = sprintf(min(Nodos), fmt = "%#.2f"),
            .groups = 'keep')

write.csv(df2, "../ResumenesNCAR/2-Resumen-j48ConPoda-NCAR.csv", row.names = F)
