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

etiquetas <- c('2250' = 'Entrenamiento: 2.25K', '4500' = 'Entrenamiento: 4.5K', '6750' = 'Entrenamiento: 6.75K', 
               '9000' = 'Entrenamiento: 9K', '22500' = 'Entrenamiento: 22.5K')

tema <- theme_bw() +  
  theme(legend.position = "top",legend.margin= margin(t = 0, r = 0, b = 0, l = 0, unit = "cm"), legend.box.margin=margin(-10,-10,-10,-10),
        panel.grid.minor = element_blank(), panel.grid.major = element_line(linewidth = 0.35),
        axis.title.y = element_blank(), axis.title = element_text(family = "GillSansMT"), 
        axis.text = element_text(family = "GillSansMT"), strip.text = element_text(family = "GillSansMT", size = 8),
        strip.placement = "outside", strip.background = element_rect(fill = "#F3F3F3"),
        legend.text = element_text(family = "GillSansMT"), legend.title =element_text(family = "GillSansMT"),
        plot.margin = unit(c(0.4 ,0,0,0), "cm")) 

#Gráficos de lineas

df <- read.csv("../ResultadosNCAR/5-ENN+j48-NCAR-2.txt")
df <- df |> group_by(Ruido, Tamaño,) |> 
  summarise(Tiempo.mn = mean(Tiempo), Tiempo.md = median(Tiempo), Tiempo.ma = max(Tiempo), Tiempo.mi = min(Tiempo),
            Reduccion.mn = mean(Reduccion), Reduccion.md = median(Reduccion), Reduccion.ma = max(Reduccion), Reduccion.mi = min(Reduccion),
            F4.mn = mean(F4), F4.md = median(F4), F4.ma = max(F4), F4.mi = min(F4),
            Inconsistencias.mn = mean(Inconsistencias), Inconsistencias.md = median(Inconsistencias), Inconsistencias.ma = max(Inconsistencias), Inconsistencias.mi = min(Inconsistencias),
            ER1.mn = mean(ER1), ER1.md = median(ER1), ER1.ma = max(ER1), ER1.mi = min(ER1),
            ER2.mn = mean(ER2), ER2.md = median(ER2), ER2.ma = max(ER2), ER2.mi = min(ER2),
            Precision.mn = mean(Precision), Precision.md = median(Precision), Precision.ma = max(Precision), Precision.mi = min(Precision),
            AUC.mn = mean(AUC), AUC.md = median(AUC), AUC.ma = max(AUC), AUC.mi = min(AUC),
            Nodos.mn = mean(Nodos), Nodos.md = median(Nodos), Nodos.ma = max(Nodos), Nodos.mi = min(Nodos),
            DivergenciaKL.mn = mean(DivergenciaKL), DivergenciaKL.md = median(DivergenciaKL), DivergenciaKL.ma = max(DivergenciaKL), DivergenciaKL.mi = min(DivergenciaKL),
            .groups = 'keep')
df <- df |> mutate(Entrenamiento = Tamaño*0.9)

df2 <- read.csv("../ResultadosNCAR/5-BBNR+j48-NCAR.txt")
df2 <- df2 |> group_by(Ruido, Tamaño,) |> 
  summarise(Tiempo.mn = mean(Tiempo), Tiempo.md = median(Tiempo), Tiempo.ma = max(Tiempo), Tiempo.mi = min(Tiempo),
            Reduccion.mn = mean(Reduccion), Reduccion.md = median(Reduccion), Reduccion.ma = max(Reduccion), Reduccion.mi = min(Reduccion),
            F4.mn = mean(F4), F4.md = median(F4), F4.ma = max(F4), F4.mi = min(F4),
            Inconsistencias.mn = mean(Inconsistencias), Inconsistencias.md = median(Inconsistencias), Inconsistencias.ma = max(Inconsistencias), Inconsistencias.mi = min(Inconsistencias),
            ER1.mn = mean(ER1), ER1.md = median(ER1), ER1.ma = max(ER1), ER1.mi = min(ER1),
            ER2.mn = mean(ER2), ER2.md = median(ER2), ER2.ma = max(ER2), ER2.mi = min(ER2),
            Precision.mn = mean(Precision), Precision.md = median(Precision), Precision.ma = max(Precision), Precision.mi = min(Precision),
            AUC.mn = mean(AUC), AUC.md = median(AUC), AUC.ma = max(AUC), AUC.mi = min(AUC),
            Nodos.mn = mean(Nodos), Nodos.md = median(Nodos), Nodos.ma = max(Nodos), Nodos.mi = min(Nodos),
            DivergenciaKL.mn = mean(DivergenciaKL), DivergenciaKL.md = median(DivergenciaKL), DivergenciaKL.ma = max(DivergenciaKL), DivergenciaKL.mi = min(DivergenciaKL),
            .groups = 'keep')
df2 <- df2 |> mutate(Entrenamiento = Tamaño*0.9)

df3 <- read.csv("../ResultadosNCAR/4-FI+j48-NCAR.txt")
df3 <- df3 |> group_by(Ruido, Tamaño,) |> 
  summarise(Tiempo.mn = mean(Tiempo), Tiempo.md = median(Tiempo), Tiempo.ma = max(Tiempo), Tiempo.mi = min(Tiempo),
            Reduccion.mn = mean(Reduccion), Reduccion.md = median(Reduccion), Reduccion.ma = max(Reduccion), Reduccion.mi = min(Reduccion),
            F4.mn = mean(F4), F4.md = median(F4), F4.ma = max(F4), F4.mi = min(F4),
            Inconsistencias.mn = mean(Inconsistencias), Inconsistencias.md = median(Inconsistencias), Inconsistencias.ma = max(Inconsistencias), Inconsistencias.mi = min(Inconsistencias),
            ER1.mn = mean(ER1), ER1.md = median(ER1), ER1.ma = max(ER1), ER1.mi = min(ER1),
            ER2.mn = mean(ER2), ER2.md = median(ER2), ER2.ma = max(ER2), ER2.mi = min(ER2),
            Precision.mn = mean(Precision), Precision.md = median(Precision), Precision.ma = max(Precision), Precision.mi = min(Precision),
            AUC.mn = mean(AUC), AUC.md = median(AUC), AUC.ma = max(AUC), AUC.mi = min(AUC),
            Nodos.mn = mean(Nodos), Nodos.md = median(Nodos), Nodos.ma = max(Nodos), Nodos.mi = min(Nodos),
            DivergenciaKL.mn = mean(DivergenciaKL), DivergenciaKL.md = median(DivergenciaKL), DivergenciaKL.ma = max(DivergenciaKL), DivergenciaKL.mi = min(DivergenciaKL),
            .groups = 'keep')
df3 <- df3 |> mutate(Entrenamiento = Tamaño*0.9)

a <- df |> mutate(Variable = "Precisión", Tecnica = "ENN+J48") |> 
  select(Tecnica, Variable, Ruido, Entrenamiento, Tamaño, Precision.mn,
         Precision.md, Precision.mi, Precision.ma)

b <- df |> mutate(Variable = "AUC-ROC", Tecnica = "ENN+J48") |> 
  select(Tecnica, Variable, Ruido, Entrenamiento, Tamaño, AUC.mn, 
         AUC.md, AUC.mi, AUC.ma)

c <- df2 |> mutate(Variable = "Precisión", Tecnica = "BBNR+J48") |> 
  select(Tecnica, Variable, Ruido, Entrenamiento, Tamaño, Precision.mn,
         Precision.md, Precision.mi, Precision.ma)

d <- df2 |> mutate(Variable = "AUC-ROC", Tecnica = "BBNR+J48") |> 
  select(Tecnica, Variable, Ruido, Entrenamiento, Tamaño, AUC.mn,
         AUC.md, AUC.mi, AUC.ma)

e <- df3 |> mutate(Variable = "Precisión", Tecnica = "FI+J48") |> 
  select(Tecnica, Variable, Ruido, Entrenamiento, Tamaño, Precision.mn,
         Precision.md, Precision.mi, Precision.ma)

f <- df3 |> mutate(Variable = "AUC-ROC", Tecnica = "FI+J48") |> 
  select(Tecnica, Variable, Ruido, Entrenamiento, Tamaño, AUC.mn,
         AUC.md, AUC.mi, AUC.ma)



names(a) <- c("Técnica", "Variable", "Ruido", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(b) <- c("Técnica", "Variable", "Ruido", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(c) <- c("Técnica", "Variable", "Ruido", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(d) <- c("Técnica", "Variable", "Ruido", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(e) <- c("Técnica", "Variable", "Ruido", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(f) <- c("Técnica", "Variable", "Ruido", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")

rbind(a, b, c, d, e, f) |> filter (Tamaño %in% c(2500, 5000, 7500, 10000, 25000)) |> 
  mutate(Variable = factor(Variable, levels = c("Precisión", "AUC-ROC", "Nodos")),
         Técnica = factor(Técnica, levels =c( "FI+J48", "ENN+J48", "BBNR+J48"))) |> 
  ggplot(aes(x = Ruido, y = Media, group = Técnica, color = Técnica)) +
  geom_point(size = 0.8) + geom_line(linewidth = 0.3, alpha=0.7) + 
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas), switch = "y", scales = "free_y") + 
  xlab("Nivel de ruido") + scale_colour_manual(values = c("#28AD56", "#18529D", "gray30")) + tema
ggsave("Gráficas/E5-GL-DesempeñoÁrbol.pdf", width = 6, height = 3.2, units = "in")


a <- df |> mutate(Variable = "Nodos", Tecnica = "ENN+J48") |> 
  select(Tecnica, Variable, Ruido, Entrenamiento, Tamaño, Nodos.mn,
         Nodos.md, Nodos.mi, Nodos.ma)

b <- df2 |> mutate(Variable = "Nodos", Tecnica = "BBNR+J48") |> 
  select(Tecnica, Variable, Ruido, Entrenamiento, Tamaño, Nodos.mn,
         Nodos.md, Nodos.mi, Nodos.ma)

c <- df3 |> mutate(Variable = "Nodos", Tecnica = "FI+J48") |> 
  select(Tecnica, Variable, Ruido, Entrenamiento, Tamaño, Nodos.mn,
         Nodos.md, Nodos.mi, Nodos.ma)

names(a) <- c("Técnica", "Variable", "Ruido", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(b) <- c("Técnica", "Variable", "Ruido", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(c) <- c("Técnica", "Variable", "Ruido", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")

rbind(a, b, c) |> filter (Tamaño %in% c(2500, 5000, 7500, 10000, 25000)) |> 
  mutate(Variable = factor(Variable, levels = c("Nodos")),
         Técnica = factor(Técnica, levels =c( "FI+J48", "ENN+J48", "BBNR+J48"))) |> 
  ggplot(aes(x = Ruido, y = Media, group = Técnica, color = Técnica)) +
  geom_point(size = 0.8) + geom_line(linewidth = 0.3, alpha=0.7) + 
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas), switch = "y", scales = "free_y") + 
  xlab("Nivel de ruido") + scale_colour_manual(values = c("#28AD56", "#18529D", "gray30")) + tema
ggsave("Gráficas/E5-GL-Nodos.pdf", width = 6, height = 2, units = "in")


a <- df |> mutate(Variable = "Tiempo (segundos)", Tecnica = "ENN+J48") |> 
  select(Tecnica, Variable, Ruido, Entrenamiento, Tamaño, Tiempo.mn, 
         Tiempo.md, Tiempo.mi, Tiempo.ma)
b <- df2 |> mutate(Variable = "Tiempo (segundos)", Tecnica = "BBNR+J48") |> 
  select(Tecnica, Variable, Ruido, Entrenamiento, Tamaño, Tiempo.mn, 
         Tiempo.md, Tiempo.mi, Tiempo.ma)
c <- df3 |> mutate(Variable = "Tiempo (segundos)", Tecnica = "FI+J48") |> 
  select(Tecnica, Variable, Ruido, Entrenamiento, Tamaño, Tiempo.mn, 
         Tiempo.md, Tiempo.mi, Tiempo.ma)

names(a) <- c("Técnica", "Variable", "Ruido", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(b) <- c("Técnica", "Variable", "Ruido", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(c) <- c("Técnica", "Variable", "Ruido", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")

rbind(a, b, c) |> filter (Tamaño %in% c(2500, 5000, 7500, 10000, 25000)) |> 
  mutate(Variable = factor(Variable, levels = c("Tiempo (segundos)")),
         Técnica = factor(Técnica, levels =c( "FI+J48", "ENN+J48", "BBNR+J48"))) |> 
  ggplot(aes(x = Ruido, y = Media, group = Técnica, color = Técnica)) +
  geom_point(size = 0.8) + geom_line(linewidth = 0.3, alpha=0.7) + 
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas), switch = "y", scales = "free_y") + 
  xlab("Nivel de ruido") + scale_colour_manual(values = c("#28AD56", "#18529D", "gray30")) + tema
ggsave("Gráficas/E5-GL-Tiempo.pdf", width = 6, height = 2, units = "in")


a <- df |> mutate(Variable = "% ejemplos usados", Tecnica = "ENN+J48") |> 
  select(Tecnica, Variable, Ruido, Entrenamiento, Tamaño, Reduccion.mn,
         Reduccion.md, Reduccion.mi, Reduccion.ma)
b <- df2 |> mutate(Variable = "% ejemplos usados", Tecnica = "BBNR+J48") |> 
  select(Tecnica, Variable, Ruido, Entrenamiento, Tamaño, Reduccion.mn,
         Reduccion.md, Reduccion.mi, Reduccion.ma)
c <- df3 |> mutate(Variable = "% ejemplos usados", Tecnica = "FI+J48") |> 
  select(Tecnica, Variable, Ruido, Entrenamiento, Tamaño, Reduccion.mn,
         Reduccion.md, Reduccion.mi, Reduccion.ma)
d <- df |> mutate(Variable = "Divergencia KL", Tecnica = "ENN+J48") |> 
  select(Tecnica, Variable, Ruido, Entrenamiento, Tamaño, DivergenciaKL.mn,
         DivergenciaKL.md, DivergenciaKL.mi, DivergenciaKL.ma)
e <- df2 |> mutate(Variable = "Divergencia KL", Tecnica = "BBNR+J48") |> 
  select(Tecnica, Variable, Ruido, Entrenamiento, Tamaño, DivergenciaKL.mn,
         DivergenciaKL.md, DivergenciaKL.mi, DivergenciaKL.ma)
f <- df3 |> mutate(Variable = "Divergencia KL", Tecnica = "FI+J48") |> 
  select(Tecnica, Variable, Ruido, Entrenamiento, Tamaño, DivergenciaKL.mn,
         DivergenciaKL.md, DivergenciaKL.mi, DivergenciaKL.ma)

names(a) <- c("Técnica", "Variable", "Ruido", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(b) <- c("Técnica", "Variable", "Ruido", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(c) <- c("Técnica", "Variable", "Ruido", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(d) <- c("Técnica", "Variable", "Ruido", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(e) <- c("Técnica", "Variable", "Ruido", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(f) <- c("Técnica", "Variable", "Ruido", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")

rbind(a, b, c, d, e, f) |> filter (Tamaño %in% c(2500, 5000, 7500, 10000, 25000)) |> 
  mutate(Variable = factor(Variable, levels = c("% ejemplos usados", "Divergencia KL")),
         Técnica = factor(Técnica, levels =c( "FI+J48", "ENN+J48", "BBNR+J48"))) |> 
  ggplot(aes(x = Ruido, y = Media, group = Técnica, color = Técnica)) +
  geom_point(size = 0.8) + geom_line(linewidth = 0.3, alpha=0.7) + 
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas), switch = "y", scales = "free_y") + 
  xlab("Nivel de ruido") + scale_colour_manual(values = c("#28AD56", "#18529D", "gray30")) + tema
ggsave("Gráficas/E5-GL-FiltradoDatos.pdf", width = 6, height = 3.2, units = "in")


a <- df |> mutate(Variable = "ER1 (filtrado)", Tecnica = "ENN+J48") |> 
  select(Tecnica, Variable, Ruido, Entrenamiento, Tamaño, ER1.mn, ER1.md, ER1.mi, ER1.ma)
b <- df2 |> mutate(Variable = "ER1 (filtrado)", Tecnica = "BBNR+J48") |> 
  select(Tecnica, Variable, Ruido, Entrenamiento, Tamaño, ER1.mn, ER1.md, ER1.mi, ER1.ma)
c <- df3 |> mutate(Variable = "ER1 (filtrado)", Tecnica = "FI+J48") |> 
  select(Tecnica, Variable, Ruido, Entrenamiento, Tamaño, ER1.mn, ER1.md, ER1.mi, ER1.ma)
d <- df |> mutate(Variable = "ER2 (filtrado)", Tecnica = "ENN+J48") |> 
  select(Tecnica, Variable, Ruido, Entrenamiento, Tamaño, ER2.mn, ER2.md, ER2.mi, ER2.ma)
e <- df2 |> mutate(Variable = "ER2 (filtrado)", Tecnica = "BBNR+J48") |>  
  select(Tecnica, Variable, Ruido, Entrenamiento, Tamaño, ER2.mn, ER2.md, ER2.mi, ER2.ma)
f <- df3 |> mutate(Variable = "ER2 (filtrado)", Tecnica = "FI+J48") |>  
  select(Tecnica, Variable, Ruido, Entrenamiento, Tamaño, ER2.mn, ER2.md, ER2.mi, ER2.ma)

names(a) <- c("Técnica", "Variable", "Ruido", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(b) <- c("Técnica", "Variable", "Ruido", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(c) <- c("Técnica", "Variable", "Ruido", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(d) <- c("Técnica", "Variable", "Ruido", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(e) <- c("Técnica", "Variable", "Ruido", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(f) <- c("Técnica", "Variable", "Ruido", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")

rbind(a, b, c, d, e, f) |> filter (Tamaño %in% c(2500, 5000, 7500, 10000, 25000)) |> 
  mutate(Variable = factor(Variable, levels = c("ER1 (filtrado)", "ER2 (filtrado)")),
         Técnica = factor(Técnica, levels =c( "FI+J48", "ENN+J48", "BBNR+J48"))) |> 
  ggplot(aes(x = Ruido, y = Media, group = Técnica, color = Técnica)) +
  geom_point(size = 0.8) + geom_line(linewidth = 0.3, alpha=0.7) + 
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas), switch = "y", scales = "free_y") + 
  xlab("Nivel de ruido") + scale_colour_manual(values = c("#28AD56", "#18529D", "gray30")) + tema
ggsave("Gráficas/E5-GL-ErroresFiltrado.pdf", width = 6, height = 3.2, units = "in")

# COMPARACIÓN ENN

niveles  <- c(0.0, 0.1, 0.2, 0.3, 0.4)
muestras <- c(1000, 2500, 5000, 7500, 10000, 25000)
df <- read.csv("../ResultadosNCAR/4-FI+j48-NCAR.txt", stringsAsFactors = T)
df2 <- read.csv("../ResultadosNCAR/5-ENN+j48-NCAR.txt", stringsAsFactors = T)


variables  <- c("Precision", "AUC", "Nodos", "Tiempo", "Reduccion", "ER1", "ER2", "F4")
etiquetasv <- c("Mayor precisión", "Mayor AUC", "Menor # de nodos","Menor tiempo",
                "Menor % de datos", "Menor % de ER1", "Menor % de ER2", "Menor F4")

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

comparaciones <- comparaciones |> mutate(Resultado = ifelse(Central.dif > 0, "FI+J48", "ENN+J48"),
                                         Resultado = ifelse(Central.dif == 0, ifelse(Test.PS > 0.5, "FI+J48", "ENN+J48"), Resultado),
                                         Resultado = ifelse(Diferencia.Test.adj == F,"Sin diferencias", Resultado),
                                         Resultado = ifelse(is.na(Diferencia.Test.adj),"Sin diferencias", Resultado),
                                         Resultado = ifelse(VariableX %in% c("Menor # de nodos", "Menor tiempo",
                                                                             "Menor % de datos", "Menor % de ER1", 
                                                                             "Menor % de ER2", "Menor F4", 
                                                                             "Menos inconsistencias", "Menor divergencia KL"), 
                                                            ifelse(Resultado == "FI+J48", "ENN+J48", 
                                                                   ifelse(Resultado == "ENN+J48", "FI+J48", "Sin diferencias")), Resultado),
                                         Test.PS = ifelse(VariableX %in% c("Menor # de nodos", "Menor tiempo",
                                                                             "Menor % de datos", "Menor % de ER1", 
                                                                             "Menor % de ER2", "Menor F4", 
                                                                             "Menos inconsistencias", "Menor divergencia KL"), 
                                                            1-Test.PS, Test.PS))

comparaciones$Resultado <- factor(comparaciones$Resultado, levels = c("ENN+J48", "Sin diferencias", "FI+J48"))

comparaciones <- comparaciones |> mutate(Test.PS = ifelse(is.na(Test.pvalue.adj), 
                                                          "-", sprintf(Test.PS, fmt = "%0.2f")),
                                         Test.PS = ifelse(Diferencia.Test.adj == F & Test.PS != "-", 
                                                          "-", Test.PS))

comparaciones |> mutate(Entrenamiento = Tamaño*0.9) |> 
  filter(VariableX %in% etiquetasv) |> 
  ggplot(aes(x = as.factor(Nivel), y = as.factor(Entrenamiento), fill = Resultado, label = Test.PS)) + 
  geom_tile(color = "black") + xlab("Nivel de ruido") + ylab("Tamaño del entrenamiento") +
  coord_equal() + theme_bw() + scale_x_discrete(expand=c(0,0))+  scale_y_discrete(expand=c(0,0))+
  scale_fill_manual(values = c("#18529D", "white", "#28AD56")) +
  facet_wrap(VariableX~., ncol = 4) + tema + 
  geom_text(family = "GillSansMT", size = 2) + theme(axis.title.y = element_text(angle = 90))
ggsave("Gráficas/E5-MC-Comparación.ENN.FI.pdf", width = 6, height = 4.5, units = "in")

# COMPARACIÓN BBNR

df <- read.csv("../ResultadosNCAR/4-FI+j48-NCAR.txt", stringsAsFactors = T)
df2 <- read.csv("../ResultadosNCAR/5-BBNR+j48-NCAR.txt", stringsAsFactors = T)


variables  <- c("Precision", "AUC", "Nodos", "Tiempo", "Reduccion", "ER1", "ER2", "F4")
etiquetasv <- c("Mayor precisión", "Mayor AUC", "Menor # de nodos","Menor tiempo",
                "Menor % de datos", "Menor % de ER1", "Menor % de ER2", "Menor F4")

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

comparaciones <- comparaciones |> mutate(Resultado = ifelse(Central.dif > 0, "FI+J48", "BBNR+J48"),
                                         Resultado = ifelse(Central.dif == 0, ifelse(Test.PS > 0.5, "FI+J48", "BBNR+J48"), Resultado),
                                         Resultado = ifelse(Diferencia.Test.adj == F,"Sin diferencias", Resultado),
                                         Resultado = ifelse(is.na(Diferencia.Test.adj),"Sin diferencias", Resultado),
                                         Resultado = ifelse(VariableX %in% c("Menor # de nodos", "Menor tiempo",
                                                                             "Menor % de datos", "Menor % de ER1", 
                                                                             "Menor % de ER2", "Menor F4", 
                                                                             "Menos inconsistencias", "Menor divergencia KL"), 
                                                            ifelse(Resultado == "FI+J48", "BBNR+J48", 
                                                                   ifelse(Resultado == "BBNR+J48", "FI+J48", "Sin diferencias")), Resultado),
                                         Test.PS = ifelse(VariableX %in% c("Menor # de nodos", "Menor tiempo",
                                                                             "Menor % de datos", "Menor % de ER1", 
                                                                             "Menor % de ER2", "Menor F4", 
                                                                             "Menos inconsistencias", "Menor divergencia KL"), 
                                                            1-Test.PS, Test.PS))

comparaciones$Resultado <- factor(comparaciones$Resultado, levels = c("BBNR+J48", "Sin diferencias", "FI+J48"))

comparaciones <- comparaciones |> mutate(Test.PS = ifelse(is.na(Test.pvalue.adj), 
                                                          "-", sprintf(Test.PS, fmt = "%0.2f")),
                                         Test.PS = ifelse(Diferencia.Test.adj == F & Test.PS != "-", 
                                                          "-", Test.PS))

comparaciones |> mutate(Entrenamiento = Tamaño*0.9) |> 
  filter(VariableX %in% etiquetasv) |> 
  ggplot(aes(x = as.factor(Nivel), y = as.factor(Entrenamiento), fill = Resultado, label = Test.PS)) + 
  geom_tile(color = "black") + xlab("Nivel de ruido") + ylab("Tamaño del entrenamiento") +
  coord_equal() + theme_bw() + scale_x_discrete(expand=c(0,0))+  scale_y_discrete(expand=c(0,0))+
  scale_fill_manual(values = c("gray30", "white", "#28AD56")) +
  facet_wrap(VariableX~., ncol = 4) + tema + 
  geom_text(family = "GillSansMT", size = 2) + theme(axis.title.y = element_text(angle = 90))
ggsave("Gráficas/E5-MC-Comparación.BBNR.FI.pdf", width = 6, height = 4.5, units = "in")
