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

# Datos para la ejecución
datos <- c("qb", "mux11")
niveles  <- c(0.0, 0.1, 0.2, 0.3, 0.4)
muestras <- c(1000, 2500, 5000, 7500, 10000, 25000, 50000, 75000, 100000, 500000)

# Carga de datos
data(list = datos)
dataframes <- list(qb, mux11)

resultados <- "Conjunto,Ruido,Tamaño,Pliegue,RuidoVerdadero,F4,Inconsistencias"
pliegue <- 1
for (i in 1:2){
  for (nivel in niveles){
    for (tamaño in muestras){
      print(c(datos[i], nivel*100, tamaño))
      for (j in 1:100){
        train <- read.arff(paste("../PlieguesCV/", datos[i], "-", nivel*100, "-", tamaño, "-train-", j, ".arff", sep = ""))
        ruido <- nrow(train |> filter(Error == "True")) / nrow(train)
        train <- train |> mutate(Class = NULL, Error = NULL, Class = ObservedClass, ObservedClass = NULL)
        f4 <- discF4(train)$value
        inconsistencias <- inconsistency(train)[[1]]
        resultados <- paste(resultados, "\n", datos[i], ",", nivel*100, ",", tamaño, ",", j, ",", 
                            sprintf(ruido*100, fmt = '%#.2f'), ",", 
                            sprintf(f4*100, fmt = '%#.2f'), ",", 
                            sprintf(inconsistencias*100, fmt = '%#.2f'), sep = "") 
      }
    }
  }
}

fileConn <- file("../ResultadosNCAR/1-Metricas-NCAR.txt")
writeLines(resultados, fileConn)
close(fileConn)

df <- read.csv("../ResultadosNCAR/1-Metricas-NCAR.txt")
df2 <- df |> group_by(Conjunto, Ruido, Tamaño,) |> 
  summarise(RuidoVerdadero.mn = sprintf(mean(RuidoVerdadero), fmt = "%#.2f"),
            RuidoVerdadero.md = sprintf(median(RuidoVerdadero), fmt = "%#.2f"), 
            RuidoVerdadero.mi = sprintf(min(RuidoVerdadero), fmt = "%#.2f"), 
            RuidoVerdadero.ma = sprintf(max(RuidoVerdadero), fmt = "%#.2f"),
            F4.mn = sprintf(mean(F4), fmt = "%#.2f"), 
            F4.md = sprintf(median(F4), fmt = "%#.2f"), 
            F4.mi = sprintf(min(F4), fmt = "%#.2f"), 
            F4.ma = sprintf(max(F4), fmt = "%#.2f"),
            Inconsistencias.mn = sprintf(mean(Inconsistencias), fmt = "%#.2f"), 
            Inconsistencias.md = sprintf(median(Inconsistencias), fmt = "%#.2f"), 
            Inconsistencias.mi = sprintf(min(Inconsistencias), fmt = "%#.2f"), 
            Inconsistencias.ma = sprintf(max(Inconsistencias), fmt = "%#.2f"),
            .groups = 'keep')

write.csv(df2, "../ResumenesNCAR/1-Resumen-Metricas-NCAR.csv", row.names = F)
