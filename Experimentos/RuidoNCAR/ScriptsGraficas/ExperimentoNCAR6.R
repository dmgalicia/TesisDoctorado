# Definición del directorio de trabajo
library(rstudioapi)
setwd(dirname(getActiveDocumentContext()$path))  

# Librerias usadas
library(dplyr)
library(ggplot2)
library(sysfonts)
library(showtext)

# Carga de fuente
font_add("GillSansMT", regular = "GIL_____.TTF")
showtext_auto()

etiquetas <- c('900' = 'Entrenamiento: 900',
               '4500' = 'Entrenamiento: 4.5K', '9000' = 'Entrenamiento: 9K',
               '45000' = 'Entrenamiento: 45K', '90000' = 'Entrenamiento: 90K')

tema <- theme_bw() +  
  theme(legend.position = "top",legend.margin= margin(t = 0, r = 0, b = 0, l = 0, unit = "cm"), legend.box.margin=margin(-10,-10,-10,-10),
        panel.grid.minor = element_blank(), panel.grid.major = element_line(linewidth = 0.35),
        axis.title.y = element_blank(), axis.title = element_text(family = "GillSansMT"), 
        axis.text = element_text(family = "GillSansMT"), strip.text = element_text(family = "GillSansMT", size = 8),
        strip.placement = "outside", strip.background = element_rect(fill = "#F3F3F3"),
        legend.text = element_text(family = "GillSansMT"), legend.title =element_text(family = "GillSansMT"),
        plot.margin = unit(c(0.4 ,0,0,0), "cm")) 


# COMPARACIÓN PRECISIÓN W.tec1 CON WJ48 Y J48

niveles  <- c(0.0, 0.1, 0.2, 0.3, 0.4)
muestras <- c(1000, 2500, 5000, 7500, 10000, 25000, 50000, 75000, 100000, 500000)
df <- read.csv("../ResultadosNCAR/6-Windowing+FI+j48-NCAR.txt", stringsAsFactors = T)
df2 <- read.csv("../ResultadosNCAR/3-Windowing+j48-NCAR.txt", stringsAsFactors = T)

variables  <- c("Precision", "AUC", "Nodos")
etiquetasv <- c("Mayor precisión", "Mayor AUC", "Menor # de nodos")

comparaciones <- data.frame(matrix(ncol = 13, nrow = 0)) 
colnames(comparaciones) <- c('Nivel', 'Tamaño', 'Central.Tecnica1', 'Central.Tecnica2', "ShapiroWilk.dif", 
                             "Central.dif", 'Test.pvalue', 'Test.PS', "Diferencia.Test",
                             "VariableX", "Variable Y", "Test.pvalue.adj", "Diferencia.Test.adj")


for (i in seq(length(variables))) {
  matriz <- data.frame(matrix(ncol = 8, nrow = 0)) 
  colnames(matriz) <- c('Nivel', 'Tamaño', 'Central.Tecnica1', 'Central.Tecnica2', 
                        "ShapiroWilk.dif", "Central.dif", 'Test.pvalue', 'Test.PS')
  print(i)
  for (nivel in niveles){
    for (tamaño in muestras){
      diffs <- (df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist()) - (df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist())
      
      identical <-length(unique(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist() -
                                  df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist()))==1
      
      if(identical==F){
        shapiro <- shapiro.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist()-
                                  df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist())$p.value < 0.05
      }else{
        shapiro <- NA
      }
      
      matriz[nrow(matriz) + 1,] <- c(# Nivel
        as.numeric(nivel*100), 
        # Tamaño
        as.numeric(tamaño), 
        # Medida de tendencia central 1
        ifelse(shapiro == T || identical,
               median(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist(), na.rm = T),
               mean(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist(), na.rm = T)),
        # Medida de tendencia central 2
        ifelse(shapiro == T || identical,
               df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist() |> median(na.rm = T),
               df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist() |> mean(na.rm = T)),
        # P value de la prueba shapiro-wilk en las diferencias
        ifelse(identical == T, NA,
               shapiro.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist()-
                              df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist())$p.value),
        # Medida de tendencia central de las diferencias
        ifelse(shapiro == T || identical,
               median(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist()-
                        df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist(), na.rm=T),
               mean(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist()-
                      df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist(), na.rm=T)),
        # P value de la prueba estadística (t o Wilcoxon)
        ifelse(identical == F & shapiro == T,
               wilcox.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist(),
                           df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist(),
                           paired = T)$p.value,
               ifelse(identical == F & shapiro == F,
                      t.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist(),
                             df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist(),
                             paired = T)$p.value,
                      NA)),
        # Probabilidad de superioridad
        (sum(diffs > 0) + 0.5*sum(diffs == 0)) / length(diffs)
      )
    }
  }
  
  matriz <- matriz |> mutate(Diferencia.Test = ifelse(Test.pvalue <= 0.05, T, F), 
                             ShapiroWilk.dif = ifelse(is.na(ShapiroWilk.dif), 0, ShapiroWilk.dif),
                             VariableX = etiquetasv[i], VariableY = "Entrenamiento")
  
  
  matriz$Test.pvalue.adj <- p.adjust(matriz$Test.pvalue, method = "BH") 
  matriz$Diferencia.Test.adj = ifelse(matriz$Test.pvalue.adj <= 0.05, T, F)
  
  comparaciones <- rbind(comparaciones, matriz)
}

comparaciones$VariableX <- factor(comparaciones$VariableX, levels = c("Mayor precisión", "Mayor AUC", "Menor # de nodos"))

comparaciones <- comparaciones |> mutate(Resultado = ifelse(Central.dif > 0, "Windowing+FI+J48", "Windowing+J48"),
                                         Resultado = ifelse(Central.dif == 0, ifelse(Test.PS > 0.5, "Windowing+FI+J48", "Windowing+J48"), Resultado),
                                         Resultado = ifelse(Diferencia.Test.adj == F,"Sin diferencias", Resultado),
                                         Resultado = ifelse(is.na(Diferencia.Test.adj),"Sin diferencias", Resultado),
                                         Resultado = ifelse(VariableX == "Menor # de nodos", 
                                                            ifelse(Resultado == "Windowing+J48", "Windowing+FI+J48", 
                                                                   ifelse(Resultado == "Windowing+FI+J48", "Windowing+J48", "Sin diferencias")), Resultado),
                                         Test.PS = ifelse(VariableX == "Menor # de nodos", 
                                                          1-Test.PS, Test.PS),
                                         VariableY = "W+FI+j48 vs W+J48")

comparaciones <- comparaciones |> mutate(Test.PS = ifelse(is.na(Test.pvalue.adj), 
                                                          "-", sprintf(Test.PS, fmt = "%0.2f")),
                                         Test.PS = ifelse(Diferencia.Test.adj == F & Test.PS != "-", 
                                                          "-", Test.PS))

df2 <- read.csv("../ResultadosNCAR/2-j48ConPoda-NCAR.txt", stringsAsFactors = T)

comparaciones2 <- data.frame(matrix(ncol = 13, nrow = 0)) 
colnames(comparaciones) <- c('Nivel', 'Tamaño', 'Central.Tecnica1', 'Central.Tecnica2', "ShapiroWilk.dif", 
                             "Central.dif", 'Test.pvalue', 'Test.PS', "Diferencia.Test",
                             "VariableX", "Variable Y", "Test.pvalue.adj", "Diferencia.Test.adj")


for (i in seq(length(variables))) {
  matriz <- data.frame(matrix(ncol = 8, nrow = 0)) 
  colnames(matriz) <- c('Nivel', 'Tamaño', 'Central.Tecnica1', 'Central.Tecnica2', 
                        "ShapiroWilk.dif", "Central.dif", 'Test.pvalue', 'Test.PS')
  print(i)
  for (nivel in niveles){
    for (tamaño in muestras){
      diffs <- (df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist()) - (df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist())
      
      identical <-length(unique(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist() -
                                  df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist()))==1
      
      if(identical==F){
        shapiro <- shapiro.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist()-
                                  df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist())$p.value < 0.05
      }else{
        shapiro <- NA
      }
      
      matriz[nrow(matriz) + 1,] <- c(# Nivel
        as.numeric(nivel*100), 
        # Tamaño
        as.numeric(tamaño), 
        # Medida de tendencia central 1
        ifelse(shapiro == T || identical,
               median(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist(), na.rm = T),
               mean(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist(), na.rm = T)),
        # Medida de tendencia central 2
        ifelse(shapiro == T || identical,
               df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist() |> median(na.rm = T),
               df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist() |> mean(na.rm = T)),
        # P value de la prueba shapiro-wilk en las diferencias
        ifelse(identical == T, NA,
               shapiro.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist()-
                              df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist())$p.value),
        # Medida de tendencia central de las diferencias
        ifelse(shapiro == T || identical,
               median(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist()-
                        df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist(), na.rm=T),
               mean(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist()-
                      df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist(), na.rm=T)),
        # P value de la prueba estadística (t o Wilcoxon)
        ifelse(identical == F & shapiro == T,
               wilcox.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist(),
                           df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist(),
                           paired = T)$p.value,
               ifelse(identical == F & shapiro == F,
                      t.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist(),
                             df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist(),
                             paired = T)$p.value,
                      NA)),
        # Probabilidad de superioridad
        (sum(diffs > 0) + 0.5*sum(diffs == 0)) / length(diffs)
      )
    }
  }
  
  matriz <- matriz |> mutate(Diferencia.Test = ifelse(Test.pvalue <= 0.05, T, F), 
                             ShapiroWilk.dif = ifelse(is.na(ShapiroWilk.dif), 0, ShapiroWilk.dif),
                             VariableX = etiquetasv[i], VariableY = "Entrenamiento")
  
  
  matriz$Test.pvalue.adj <- p.adjust(matriz$Test.pvalue, method = "BH") 
  matriz$Diferencia.Test.adj = ifelse(matriz$Test.pvalue.adj <= 0.05, T, F)
  
  comparaciones2 <- rbind(comparaciones2, matriz)
}

comparaciones2$VariableX <- factor(comparaciones2$VariableX, levels = c("Mayor precisión", "Mayor AUC", "Menor # de nodos"))

comparaciones2 <- comparaciones2 |> mutate(Resultado = ifelse(Central.dif > 0, "Windowing+FI+J48", "J48"),
                                         Resultado = ifelse(Central.dif == 0, ifelse(Test.PS > 0.5, "Windowing+FI+J48", "J48"), Resultado),
                                         Resultado = ifelse(Diferencia.Test.adj == F,"Sin diferencias", Resultado),
                                         Resultado = ifelse(is.na(Diferencia.Test.adj),"Sin diferencias", Resultado),
                                         Resultado = ifelse(VariableX == "Menor # de nodos", 
                                                            ifelse(Resultado == "J48", "Windowing+FI+J48", 
                                                                   ifelse(Resultado == "Windowing+FI+J48", "J48", "Sin diferencias")), 
                                                            Resultado),
                                         Test.PS = ifelse(VariableX == "Menor # de nodos", 1-Test.PS, Test.PS),
                                         VariableY = "W+FI+j48 vs J48")

comparaciones2 <- comparaciones2 |> mutate(Test.PS = ifelse(is.na(Test.pvalue.adj), 
                                                          "-", sprintf(Test.PS, fmt = "%0.2f")),
                                         Test.PS = ifelse(Diferencia.Test.adj == F & Test.PS != "-", 
                                                          "-", Test.PS))

names(comparaciones) <- c("Nivel", "Tamaño", "Central.Tecnica1", "Central.Tecnica2", "ShapiroWilk.dif", "Central.dif",
                           "Test.pvalue", "Test.PS", "Diferencia.Test", "VariableX", "VariableY", "Test.pvalue.adj",
                           "Diferencia.Test.adj", "Resultado")

names(comparaciones2) <- c("Nivel", "Tamaño", "Central.Tecnica1", "Central.Tecnica2", "ShapiroWilk.dif", "Central.dif",
                           "Test.pvalue", "Test.PS", "Diferencia.Test", "VariableX", "VariableY", "Test.pvalue.adj",
                           "Diferencia.Test.adj", "Resultado")

comparaciones3 <- rbind(comparaciones, comparaciones2)

comparaciones3$VariableX <- factor(comparaciones3$VariableX, levels = c("Mayor precisión", "Mayor AUC", "Menor # de nodos"))
comparaciones3$Resultado <- factor(comparaciones3$Resultado, levels = c("J48", "Windowing+J48", "Sin diferencias", "Windowing+FI+J48"))

comparaciones3 |> mutate(Entrenamiento = Tamaño*0.9) |> 
  filter(Tamaño %in% c(1000, 5000, 10000, 50000, 100000, 500000)) |> 
  ggplot(aes(x = as.factor(Nivel), y = as.factor(Entrenamiento), fill = Resultado, label = Test.PS)) + 
  geom_tile(color = "black") + xlab("Nivel de ruido") + ylab("Tamaño del entrenamiento") +
  coord_equal() + theme_bw() + scale_x_discrete(expand=c(0,0))+  scale_y_discrete(expand=c(0,0))+
  scale_fill_manual(values = c("gray30", "gray", "white", "#28AD56")) +
  facet_grid(VariableY~VariableX, switch = "y") + tema + 
  geom_text(family = "GillSansMT", size = 2) + theme(axis.title.y = element_text(angle = 90))
ggsave("Gráficas/E6-MC-MétricasÁrbol.pdf", width = 6, height = 4.8, units = "in")

### Segundo Mapa de calor

df <- read.csv("../ResultadosNCAR/6-Windowing+FI+j48-NCAR.txt", stringsAsFactors = T)
df2 <- read.csv("../ResultadosNCAR/3-Windowing+j48-NCAR.txt", stringsAsFactors = T)


variables  <- c("Precision", "AUC", "Nodos", "Tiempo", "Iteraciones", "Reduccion", "DivergenciaKL",  
                "Inconsistencias", "ER1", "ER2", "F4")
etiquetasv <- c("Mayor precisión", "Mayor AUC", "Menor # de nodos", 
                "Menor tiempo", "Menor # de iteraciones", "Menor % de datos",  "Menor divergencia KL", 
                "Menos inconsistencias", "Menor % de ER1", "Menor % de ER2", "Menor F4")


comparaciones <- data.frame(matrix(ncol = 13, nrow = 0)) 
colnames(comparaciones) <- c('Nivel', 'Tamaño', 'Central.Tecnica1', 'Central.Tecnica2', "ShapiroWilk.dif", 
                             "Central.dif", 'Test.pvalue', 'Test.PS', "Diferencia.Test",
                             "VariableX", "Variable Y", "Test.pvalue.adj", "Diferencia.Test.adj")


for (i in seq(length(variables))) {
  matriz <- data.frame(matrix(ncol = 8, nrow = 0)) 
  colnames(matriz) <- c('Nivel', 'Tamaño', 'Central.Tecnica1', 'Central.Tecnica2', 
                        "ShapiroWilk.dif", "Central.dif", 'Test.pvalue', 'Test.PS')
  print(i)
  for (nivel in niveles){
    for (tamaño in muestras){
      diffs <- (df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist()) - (df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist())
      
      identical <-length(unique(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist() -
                                  df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist()))==1
      
      if(identical==F){
        shapiro <- shapiro.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist()-
                                  df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist())$p.value < 0.05
      }else{
        shapiro <- NA
      }
      
      matriz[nrow(matriz) + 1,] <- c(# Nivel
        as.numeric(nivel*100), 
        # Tamaño
        as.numeric(tamaño), 
        # Medida de tendencia central 1
        ifelse(shapiro == T || identical,
               median(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist(), na.rm = T),
               mean(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist(), na.rm = T)),
        # Medida de tendencia central 2
        ifelse(shapiro == T || identical,
               df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist() |> median(na.rm = T),
               df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist() |> mean(na.rm = T)),
        # P value de la prueba shapiro-wilk en las diferencias
        ifelse(identical == T, NA,
               shapiro.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist()-
                              df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist())$p.value),
        # Medida de tendencia central de las diferencias
        ifelse(shapiro == T || identical,
               median(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist()-
                        df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist(), na.rm=T),
               mean(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist()-
                      df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist(), na.rm=T)),
        # P value de la prueba estadística (t o Wilcoxon)
        ifelse(identical == F & shapiro == T,
               wilcox.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist(),
                           df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist(),
                           paired = T)$p.value,
               ifelse(identical == F & shapiro == F,
                      t.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist(),
                             df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist(),
                             paired = T)$p.value,
                      NA)),
        # Probabilidad de superioridad
        (sum(diffs > 0) + 0.5*sum(diffs == 0)) / length(diffs)
      )
    }
  }
  
  matriz <- matriz |> mutate(Diferencia.Test = ifelse(Test.pvalue <= 0.05, T, F), 
                             ShapiroWilk.dif = ifelse(is.na(ShapiroWilk.dif), 0, ShapiroWilk.dif),
                             VariableX = etiquetasv[i], VariableY = "Entrenamiento")
  
  
  matriz$Test.pvalue.adj <- p.adjust(matriz$Test.pvalue, method = "BH") 
  matriz$Diferencia.Test.adj = ifelse(matriz$Test.pvalue.adj <= 0.05, T, F)
  
  comparaciones <- rbind(comparaciones, matriz)
}


comparaciones$VariableX <- factor(comparaciones$VariableX, levels = etiquetasv)

comparaciones <- comparaciones |> mutate(Resultado = ifelse(Central.dif > 0, "Windowing+FI+J48", "Windowing+J48"),
                                         Resultado = ifelse(Central.dif == 0, ifelse(Test.PS > 0.5, "Windowing+FI+J48", "Windowing+J48"), Resultado),
                                         Resultado = ifelse(Diferencia.Test.adj == F,"Sin diferencias", Resultado),
                                         Resultado = ifelse(is.na(Diferencia.Test.adj),"Sin diferencias", Resultado),
                                         Resultado = ifelse(VariableX %in% c("Menor # de nodos", "Menor tiempo", "Menor # de iteraciones",
                                                                             "Menor % de datos", "Menor % de ER1", 
                                                                             "Menor % de ER2", "Menor F4", 
                                                                             "Menos inconsistencias", "Menor divergencia KL"), 
                                                            ifelse(Resultado == "Windowing+FI+J48", "Windowing+J48", 
                                                                   ifelse(Resultado == "Windowing+J48", "Windowing+FI+J48", "Sin diferencias")), Resultado),
                                         Test.PS = ifelse(VariableX %in% c("Menor # de nodos", "Menor tiempo",
                                                                           "Menor % de datos", "Menor % de ER1", 
                                                                           "Menor % de ER2", "Menor F4", "Menor # de iteraciones",
                                                                           "Menos inconsistencias", "Menor divergencia KL"), 
                                                          1-Test.PS, Test.PS))

comparaciones <- comparaciones |> mutate(Test.PS = ifelse(is.na(Test.pvalue.adj), 
                                                          "-", sprintf(Test.PS, fmt = "%0.2f")),
                                         Test.PS = ifelse(Diferencia.Test.adj == F & Test.PS != "-", 
                                                          "-", Test.PS))
##Corrección
comparaciones <- comparaciones |> mutate(Resultado = ifelse(is.na(Test.pvalue), 
                                                            ifelse(Central.dif==0 | is.na(Central.dif), "Sin diferencias", 
                                                                   ifelse(Central.dif < 0, 
                                                                          "Windowing+FI+J48", "Windowing+J48")), 
                                                            Resultado))

comparaciones <- comparaciones |> mutate(Test.PS = ifelse(is.na(Test.pvalue), 
                                                            ifelse(Central.dif==0 | is.na(Central.dif), "-", 
                                                                   ifelse(Central.dif < 0, 
                                                                          "1.00", "0.00")), 
                                                          Test.PS))

comparaciones$Resultado <- factor(comparaciones$Resultado, levels = c("Windowing+J48", "Sin diferencias", "Windowing+FI+J48"))

comparaciones |> mutate(Entrenamiento = Tamaño*0.9,
                        VariableX =  factor(comparaciones$VariableX, 
                                            levels = c("Mayor precisión", "Mayor AUC", "Menor # de nodos", "Menor tiempo", "Menor # de iteraciones", 
                                                       "Menor % de datos", "Menor divergencia KL",  "Menos inconsistencias", "Menor F4",
                                                       "Menor % de ER1", "Menor % de ER2"))) |>
  filter(VariableX %in% c("Menor tiempo", "Menor # de iteraciones", "Menor % de datos", "Menor divergencia KL", 
                           "Menos inconsistencias", "Menor F4", "Menor % de ER1", "Menor % de ER2"), 
         Tamaño %in% c(1000, 5000, 10000, 50000, 100000, 500000)) |> 
  ggplot(aes(x = as.factor(Nivel), y = as.factor(Entrenamiento), fill = Resultado, label = Test.PS)) + 
  geom_tile(color = "black") + xlab("Nivel de ruido") + ylab("Tamaño del entrenamiento") +
  coord_equal() + theme_bw() + scale_x_discrete(expand=c(0,0))+  scale_y_discrete(expand=c(0,0))+
  scale_fill_manual(values = c("gray", "white", "#28AD56")) +
  facet_wrap(VariableX~., ncol = 4) + tema  + 
  geom_text(family = "GillSansMT", size = 2) + theme(axis.title.y = element_text(angle = 90))
ggsave("Gráficas/E6-MC-VariablesWindowing.pdf", width = 6, height = 4.3, units = "in")


## Diagramas de caja de Windowing+FI+J48 vs Windowing+J48

df <- read.csv("../ResultadosNCAR/6-Windowing+FI+j48-NCAR.txt")
df$Conjunto <- factor(df$Conjunto, levels = c("qb", "mux11"))
df <- df |> mutate(Entrenamiento = Tamaño*0.9) |> 
  filter(Tamaño %in% c(1000, 5000, 10000, 50000, 100000, 500000))
names(df) <- paste(names(df), "tec1", sep = ".")

df2 <- read.csv("../ResultadosNCAR/3-Windowing+j48-NCAR.txt.")
df2$Conjunto <- factor(df2$Conjunto, levels = c("qb", "mux11"))
df2 <- df2 |> mutate(Entrenamiento = Tamaño*0.9) |> 
  filter(Tamaño %in% c(1000, 5000, 10000, 50000, 100000, 500000))
names(df2) <- paste(names(df2), "tec2", sep = ".")

### PRECISIÓN DEL MODELO

a <- cbind(df, df2) |> mutate(DiferenciaPrecision = Precision.tec1-Precision.tec2, Variable = "Precisión") |> 
  select(Ruido.tec1, Conjunto.tec1, Entrenamiento.tec1, Tamaño.tec1, DiferenciaPrecision, Variable)
b <- cbind(df, df2) |> mutate(DiferenciaAUC = AUC.tec1-AUC.tec2, Variable = "AUC-ROC") |> 
  select(Ruido.tec1, Conjunto.tec1, Entrenamiento.tec1, Tamaño.tec1, DiferenciaAUC, Variable)

names(a) <- c("Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Diferencia", "Variable")
names(b) <- c("Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Diferencia", "Variable")

d <- rbind(a,b) |> group_by(Ruido, Tamaño) |> summarise() |>
  full_join(comparaciones |> mutate(Nivel = Nivel) |>  filter(VariableX %in% c("Mayor precisión", "Mayor AUC")), 
             by = c("Ruido" = "Nivel", "Tamaño" = "Tamaño")) |> 
  select(Ruido, Tamaño, Resultado, VariableX) |>
  mutate(VariableX = ifelse(VariableX == "Mayor AUC", "AUC-ROC", 
                            ifelse(VariableX == "Mayor precisión", "Precisión", "Nodos")))

e <- rbind(a,b) |> full_join(d, by = c("Ruido"="Ruido", "Tamaño"="Tamaño", "Variable"="VariableX")) |> 
  mutate(Variable = ifelse(Variable == "Precisión", "Diferencia en precisión", "Diferencia en AUC-ROC"))

e$Variable = factor(e$Variable, levels = c("Diferencia en precisión", "Diferencia en AUC-ROC"))

e |> filter (Tamaño %in% c(1000, 5000, 10000, 50000, 100000), Diferencia !=0) |> 
  ggplot(aes(x = Ruido, y = Diferencia, group = Ruido, color = Resultado)) + 
  geom_boxplot(width = 7, linewidth = 0.3, outlier.size = 0.25) +
  geom_hline(aes(yintercept = 0), color = "black", linewidth = 0.3) +
  geom_text(data = e |> filter (Tamaño %in% c(1000, 5000, 10000, 50000, 100000), Diferencia !=0) |>
              group_by(Ruido, Tamaño, Entrenamiento, Variable) |> summarise(n = n(), max = max(Diferencia)) |> 
              mutate(Variable = factor(Variable, levels = c("Diferencia en precisión", "Diferencia en AUC-ROC"))),
            aes(x = Ruido, y = max + 3, label = n), color = "black", size = 2) +
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas), switch = "y", scales = "free") + 
  xlab("Nivel de ruido")  + tema +
  scale_x_continuous(limits = c(-5, 45),breaks = seq(0, 40, 10)) +
  scale_color_manual(values = c("gray30", "gray", "#28AD56"))
ggsave("Gráficas/E6-DC-MétricasÁrbol.pdf", width = 6, height = 3.5, units = "in")

### TAMAÑO DEL MODELO

c <- cbind(df, df2) |> mutate(DiferenciaNodos = Nodos.tec1-Nodos.tec2, Variable = "Nodos") |> 
  select(Ruido.tec1, Conjunto.tec1, Entrenamiento.tec1, Tamaño.tec1, DiferenciaNodos, Variable)
names(c) <- c("Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Diferencia", "Variable")

d <- c |> group_by(Ruido, Tamaño) |> summarise() |>
  full_join(comparaciones |> mutate(Nivel = Nivel) |>  filter(VariableX %in% c("Menor # de nodos")), 
            by = c("Ruido" = "Nivel", "Tamaño" = "Tamaño")) |> 
  select(Ruido, Tamaño, Resultado, VariableX) |>
  mutate(VariableX = "Nodos")

e <- c |> full_join(d, by = c("Ruido"="Ruido", "Tamaño"="Tamaño", "Variable"="VariableX")) |> 
  mutate(Variable = "Diferencia en nodos")

e |> filter (Tamaño %in% c(1000, 5000, 10000, 50000, 100000), Diferencia !=0) |> 
  ggplot(aes(x = Ruido, y = Diferencia, group = Ruido, color = Resultado)) + 
  geom_boxplot(width = 7, linewidth = 0.3, outlier.size = 0.25) +
  geom_hline(aes(yintercept = 0), color = "black", linewidth = 0.3) +
  geom_text(data = e |> filter (Tamaño %in% c(1000, 5000, 10000, 50000, 100000), Diferencia !=0) |>
              group_by(Ruido, Tamaño, Entrenamiento, Variable) |> summarise(n = n(), max = max(Diferencia)) |> 
              mutate(Variable = factor(Variable, levels = c("Diferencia en nodos"))),
            aes(x = Ruido, y = max + 75, label = n), color = "black", size = 2) +
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas), switch = "y", scales = "free") + 
  xlab("Nivel de ruido")  + tema + 
  scale_y_continuous(limits = c(-250, 1500), breaks = seq(-500, 2000, 500)) +
  scale_x_continuous(limits = c(-5, 45), breaks = seq(0, 40, 10)) +
  scale_color_manual(values = c("gray30", "gray", "#28AD56"))
ggsave("Gráficas/E6-DC-NodosÁrbol.pdf", width = 6, height = 2, units = "in")

### CALIDAD DEL MUESTREO

a <- cbind(df, df2) |> mutate(DiferenciaReduccion = Reduccion.tec1-Reduccion.tec2, Variable = "% de ejemplos") |> 
  select(Ruido.tec1, Conjunto.tec1, Entrenamiento.tec1, Tamaño.tec1, DiferenciaReduccion, Variable)
b <- cbind(df, df2) |> mutate(DiferenciaER1 = DivergenciaKL.tec1-DivergenciaKL.tec2, Variable = "Divergencia KL") |> 
  select(Ruido.tec1, Conjunto.tec1, Entrenamiento.tec1, Tamaño.tec1, DiferenciaER1, Variable)

names(a) <- c("Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Diferencia", "Variable")
names(b) <- c("Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Diferencia", "Variable")

d <- rbind(a,b) |> group_by(Ruido, Tamaño) |> summarise() |>
  full_join(comparaciones |> filter(VariableX %in% c("Menor % de datos", "Menor divergencia KL")), 
            by = c("Ruido" = "Nivel", "Tamaño" = "Tamaño")) |> 
  select(Ruido, Tamaño, Resultado, VariableX) |>
  mutate(VariableX = ifelse(VariableX == "Menor % de datos", "% de ejemplos", "Divergencia KL"))

e <- rbind(a,b) |> full_join(d, by = c("Ruido"="Ruido", "Tamaño"="Tamaño", "Variable"="VariableX")) |> 
  mutate(Variable = ifelse(Variable == "% de ejemplos", "Diferencia en ejemplos", "Diferencia en divergencia"))

e |> filter (Tamaño %in% c(1000, 5000, 10000, 50000, 100000), Diferencia !=0) |> 
  mutate(Variable = factor(Variable, levels = c("Diferencia en ejemplos", "Diferencia en divergencia"))) |> 
  ggplot(aes(x = Ruido, y = Diferencia, group = Ruido, color = Resultado)) + 
  geom_boxplot(width = 7, linewidth = 0.3, outlier.size = 0.25) +
  geom_hline(aes(yintercept = 0), color = "black", linewidth = 0.3) +
  geom_text(data = e |> filter (Tamaño %in% c(1000, 5000, 10000, 50000, 100000), Diferencia !=0) |>
              group_by(Ruido, Tamaño, Entrenamiento, Variable) |> summarise(n = n(), max = max(Diferencia)) |> 
              mutate(Variable = factor(Variable, levels = c("Diferencia en ejemplos", "Diferencia en divergencia"))),
            aes(x = Ruido, y = max + ifelse(Variable == "Diferencia en ejemplos", 7, 0.05), label = n), color = "black", size = 2) +
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas), switch = "y", scales = "free") + 
  xlab("Nivel de ruido")  + tema +
  scale_x_continuous(limits = c(-5, 45),breaks = seq(0, 40, 10)) +
  scale_color_manual(values = c("gray30", "gray", "#28AD56"))
ggsave("Gráficas/E6-DC-MétricasFiltrado.pdf", width = 6, height = 3.5, units = "in")

### ERRRORES DE FILTRADO

a <- cbind(df, df2) |> mutate(DiferenciaER1 = ER1.tec1-ER1.tec2, Variable = "ER1") |> 
  select(Ruido.tec1, Conjunto.tec1, Entrenamiento.tec1, Tamaño.tec1, DiferenciaER1, Variable)
b <- cbind(df, df2) |> mutate(DiferenciaER2 = ER2.tec1-ER2.tec2, Variable = "ER2") |> 
  select(Ruido.tec1, Conjunto.tec1, Entrenamiento.tec1, Tamaño.tec1, DiferenciaER2, Variable)

names(a) <- c("Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Diferencia", "Variable")
names(b) <- c("Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Diferencia", "Variable")

d <- rbind(a,b) |> group_by(Ruido, Tamaño) |> summarise() |>
  full_join(comparaciones |> filter(VariableX %in% c("Menor % de ER1", "Menor % de ER2")), 
            by = c("Ruido" = "Nivel", "Tamaño" = "Tamaño")) |> 
  select(Ruido, Tamaño, Resultado, VariableX) |>
  mutate(VariableX = ifelse(VariableX == "Menor % de ER1", "ER1", "ER2"))

e <- rbind(a,b) |> full_join(d, by = c("Ruido"="Ruido", "Tamaño"="Tamaño", "Variable"="VariableX")) |> 
  mutate(Variable = ifelse(Variable == "ER1", "Diferencia en ER1", "Diferencia en ER2"))

e |> filter (Tamaño %in% c(1000, 5000, 10000, 50000, 100000), Diferencia !=0) |> 
  mutate(Variable = factor(Variable, levels = c("Diferencia en ER1", "Diferencia en ER2"))) |> 
  ggplot(aes(x = Ruido, y = Diferencia, group = Ruido, color = Resultado)) + 
  geom_boxplot(width = 7, linewidth = 0.3, outlier.size = 0.25) +
  geom_hline(aes(yintercept = 0), color = "black", linewidth = 0.3) +
  geom_text(data = e |> filter (Tamaño %in% c(1000, 5000, 10000, 50000, 100000), Diferencia !=0) |>
              group_by(Ruido, Tamaño, Entrenamiento, Variable) |> summarise(n = n(), max = max(Diferencia)) |> 
              mutate(Variable = factor(Variable, levels = c("Diferencia en ER1", "Diferencia en ER2"))),
            aes(x = Ruido, y = max + 8, label = n), color = "black", size = 2) +
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas), switch = "y", scales = "free") + 
  xlab("Nivel de ruido")  + tema +
  scale_x_continuous(limits = c(-5, 45),breaks = seq(0, 40, 10)) +
  scale_color_manual(values = c("gray30", "gray", "#28AD56"))
ggsave("Gráficas/E6-DC-ErroresFiltrado.pdf", width = 6, height = 3.5, units = "in")

### EFICIENCIA COMPUTACIONAL

a <- cbind(df, df2) |> mutate(DiferenciaTiempo = Tiempo.tec1-Tiempo.tec2, Variable = "Tiempo (segundos)") |> 
  select(Ruido.tec1, Conjunto.tec1, Entrenamiento.tec1, Tamaño.tec1, DiferenciaTiempo, Variable)
b <- cbind(df, df2) |> mutate(DiferenciaIteraciones = Iteraciones.tec1-Iteraciones.tec2, Variable = "Iteraciones") |> 
  select(Ruido.tec1, Conjunto.tec1, Entrenamiento.tec1, Tamaño.tec1, DiferenciaIteraciones, Variable)

names(a) <- c("Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Diferencia", "Variable")
names(b) <- c("Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Diferencia", "Variable")

d <- rbind(a,b) |> group_by(Ruido, Tamaño) |> summarise() |>
  full_join(comparaciones |> filter(VariableX %in% c("Menor tiempo", "Menor # de iteraciones")), 
            by = c("Ruido" = "Nivel", "Tamaño" = "Tamaño")) |> 
  select(Ruido, Tamaño, Resultado, VariableX) |>
  mutate(VariableX = ifelse(VariableX == "Menor tiempo", "Tiempo (segundos)", "Iteraciones"))

e <- rbind(a,b) |> full_join(d, by = c("Ruido"="Ruido", "Tamaño"="Tamaño", "Variable"="VariableX")) |> 
  mutate(Variable = ifelse(Variable == "Iteraciones", "Diferencia en iteraciones", "Diferencia en segundos"))

e |> filter (Tamaño %in% c(1000, 5000, 10000, 50000, 100000), Diferencia !=0) |> 
  mutate(Variable = factor(Variable, levels = c("Diferencia en segundos", "Diferencia en iteraciones"))) |> 
  ggplot(aes(x = Ruido, y = Diferencia, group = Ruido, color = Resultado)) + 
  geom_boxplot(width = 7, linewidth = 0.3, outlier.size = 0.25) +
  geom_hline(aes(yintercept = 0), color = "black", linewidth = 0.3) +
  geom_text(data = e |> filter (Tamaño %in% c(1000, 5000, 10000, 50000, 100000), Diferencia !=0) |>
              group_by(Ruido, Tamaño, Entrenamiento, Variable) |> summarise(n = n(), max = max(Diferencia)) |> 
              mutate(Variable = factor(Variable, levels = c("Diferencia en segundos", "Diferencia en iteraciones"))),
            aes(x = Ruido, y = max + ifelse(Variable == "Diferencia en segundos", 0.8, 4), label = n), color = "black", size = 2) +
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas), switch = "y", scales = "free") + 
  xlab("Nivel de ruido")  + tema +
  scale_x_continuous(limits = c(-5, 45),breaks = seq(0, 40, 10)) +
  scale_color_manual(values = c("gray30", "gray", "#28AD56"))
ggsave("Gráficas/E6-DC-PropiedadesWindowing.pdf", width = 6, height = 3.5, units = "in")
