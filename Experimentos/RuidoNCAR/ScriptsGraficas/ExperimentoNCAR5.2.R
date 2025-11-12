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

etiquetas <- c('225' = 'Entrenamiento: 225', '900' = 'Entrenamiento: 900',
               '4500' = 'Entrenamiento: 4500', '18000' = 'Entrenamiento: 18000')


df <- read.csv("../ResumenesNCAR/Resumen-FiltroBBNR+j48NCAR.csv")
df$Conjunto <- factor(df$Conjunto, levels = c("qb", "mux11"))
df <- df |> mutate(Entrenamiento = Tamaño*0.9)

df2 <- read.csv("../ResumenesNCAR/Resumen-Filtro+j48NCAR.csv")
df2$Conjunto <- factor(df2$Conjunto, levels = c("qb", "mux11"))
df2 <- df2 |> mutate(Entrenamiento = Tamaño*0.9)

a <- df |> mutate(Variable = "Precisión", Tecnica = "BBNR+J48") |> 
  select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, Precision.mn, Precision.md, Precision.mi, Precision.ma)

b <- df |> mutate(Variable = "AUC-ROC", Tecnica = "BBNR+J48") |> 
  select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, AUC.mn, AUC.md, AUC.mi, AUC.ma)

c <- df2 |> mutate(Variable = "Precisión", Tecnica = "FI+J48") |> 
  select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, Precision.mn, Precision.md, Precision.mi, Precision.ma)

d <- df2 |> mutate(Variable = "AUC-ROC", Tecnica = "FI+J48") |> 
  select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, AUC.mn, AUC.md, AUC.mi, AUC.ma)

names(a) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(b) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(c) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(d) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")

tema <- theme_bw() +  
  theme(legend.position = "top",legend.margin=margin(0,0,0,0), legend.box.margin=margin(-10,-10,-10,-10),
        panel.grid.minor = element_blank(), panel.grid.major = element_line(linewidth = 0.35),
        axis.title.y = element_blank(), axis.title = element_text(family = "GillSansMT"), 
        axis.text = element_text(family = "GillSansMT"), strip.text = element_text(family = "GillSansMT"),
        strip.placement = "outside", strip.background = element_rect(fill = "#F3F3F3"),
        legend.text = element_text(family = "GillSansMT"), legend.title =element_text(family = "GillSansMT"),
        plot.margin = unit(c(0.3,0,0,0), "cm")) 

rbind(a, b, c, d) |> filter (Tamaño %in% c(250, 1000, 5000, 20000)) |> 
  mutate(Variable = factor(Variable, levels = c("Precisión", "AUC-ROC")),
         Técnica = factor(Técnica, levels =c("BBNR+J48", "FI+J48"))) |> 
  ggplot(aes(x = Ruido, y = Media, group = interaction(Conjunto, Técnica), color = Conjunto)) +
  geom_point(size = 0.8) + geom_line(aes(linetype = Técnica), linewidth = 0.4, alpha=0.7) + 
  scale_y_continuous(limits = c(50,100), breaks = seq(0,100,10)) +
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas), switch = "y") + 
  xlab("Nivel de ruido") + scale_colour_manual(values = c("#18529D", "#28AD56")) + tema
ggsave("E5-LíneaComparaciónBBNR-DesempeñoÁrbol.pdf", width = 6, height = 3.5, units = "in")


a <- df |> mutate(Variable = "Tiempo (segundos)", Tecnica = "BBNR+J48") |> 
  select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, Tiempo.mn, Tiempo.md, Tiempo.mi, Tiempo.ma)
b <- df2 |> mutate(Variable = "Tiempo (segundos)", Tecnica = "FI+J48") |> 
  select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, Tiempo.mn, Tiempo.md, Tiempo.mi, Tiempo.ma)

names(a) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(b) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")

rbind(a,b) |> filter (Tamaño %in% c(250, 1000, 5000, 20000)) |>  
  mutate(Técnica = factor(Técnica, levels =c("BBNR+J48", "FI+J48"))) |> 
  ggplot(aes(x = Ruido, y = Media, group = interaction(Conjunto, Técnica), color = Conjunto)) +
  geom_point(size = 0.8) + geom_line(aes(linetype = Técnica), linewidth = 0.4, alpha=0.7) + 
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas), switch = "y") + 
  xlab("Nivel de ruido") + scale_colour_manual(values = c("#18529D", "#28AD56")) + tema
ggsave("E5-LíneaComparaciónBBNR-TiempoÁrbol.pdf", width = 6, height = 2, units = "in")

a <- df |> mutate(Variable = ifelse(Conjunto == "qb", "Nodos (qb)", "Nodos (mux 11)"), Tecnica ="BBNR+J48") |> 
  select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, Nodos.mn, Nodos.md, Nodos.mi, Nodos.ma)
b <- df2 |> mutate(Variable = ifelse(Conjunto == "qb", "Nodos (qb)", "Nodos (mux 11)"), Tecnica ="FI+J48") |> 
  select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, Nodos.mn, Nodos.md, Nodos.mi, Nodos.ma)

names(a) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(b) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")

rbind(a,b) |> filter (Tamaño %in% c(250, 1000, 5000, 20000)) |>  
  mutate(Técnica = factor(Técnica, levels =c("BBNR+J48", "FI+J48"))) |> 
  ggplot(aes(x = Ruido, y = Media, group = interaction(Conjunto, Técnica), color = Conjunto)) +
  geom_point(size = 0.8) + geom_line(aes(linetype = Técnica), linewidth = 0.4, alpha=0.7) +  geom_point(aes(x = 0, y = 0), color = "#00000000")+
  facet_grid(Variable~Entrenamiento, scales = "free_y", labeller = labeller(Entrenamiento = etiquetas), switch = "y") + 
  xlab("Nivel de ruido") + scale_colour_manual(values = c("#18529D", "#28AD56")) + tema
ggsave("E5-LíneaComparaciónBBNR-NodosÁrbol.pdf", width = 6, height = 3.5, units = "in")

a <- df |> mutate(Variable = "% ejemplos usados", Tecnica = "BBNR+J48") |> 
  select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, Reduccion.mn, Reduccion.md, Reduccion.mi, Reduccion.ma)

b <- df |> mutate(Variable = "ER1 (filtrado)", Tecnica = "BBNR+J48") |> 
  select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, ER1.mn, ER1.md, ER1.mi, ER1.ma)

c <- df |> mutate(Variable = "ER2 (filtrado)", Tecnica = "BBNR+J48") |> 
  select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, ER2.mn, ER2.md, ER2.mi, ER2.ma)

d <- df2 |> mutate(Variable = "% ejemplos usados", Tecnica = "FI+J48") |> 
  select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, Reduccion.mn, Reduccion.md, Reduccion.mi, Reduccion.ma)

e <- df2 |> mutate(Variable = "ER1 (filtrado)", Tecnica = "FI+J48") |> 
  select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, ER1.mn, ER1.md, ER1.mi, ER1.ma)

f <- df2 |> mutate(Variable = "ER2 (filtrado)", Tecnica = "FI+J48") |>  
  select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, ER2.mn, ER2.md, ER2.mi, ER2.ma)

names(a) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(b) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(c) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(d) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(e) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(f) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")

rbind(a, b, c, d, e ,f) |> filter (Tamaño %in% c(250, 1000, 5000, 20000)) |> 
  mutate(Variable = factor(Variable, levels = c("% ejemplos usados", "ER1 (filtrado)", "ER2 (filtrado)"))) |> 
  ggplot(aes(x = Ruido, y = Media, group = interaction(Conjunto, Técnica), color = Conjunto)) +
  geom_point(size = 0.8) + geom_line(aes(linetype = Técnica), linewidth = 0.4) + scale_y_continuous(limits = c(0,100), breaks = seq(0,100,20)) +
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas), switch = "y") + 
  xlab("Nivel de ruido") + scale_colour_manual(values = c("#18529D", "#28AD56")) + tema
ggsave("E5-Línea-ReducciónFiltradoBBNR.pdf", width = 6, height = 4.5, units = "in")



# COMPARACIÓN --------------------------

niveles  <- c(0.0, 0.1, 0.2, 0.3, 0.4)
muestras <- c(250, 500, 1000, 5000, 20000, 10000, 20000)
df <- read.csv("../ResultadosNCAR/FiltroBBNR+j48NCAR.txt", stringsAsFactors = T)
df2 <- read.csv("../ResultadosNCAR/Filtro+j48NCAR.txt", stringsAsFactors = T)

matriz <- data.frame(matrix(ncol = 8, nrow = 0)) 
colnames(matriz) <- c('Nivel', 'Tamaño', 'Wilcoxon.pvalue', 'Wilcoxon.PS', 'Mediana.Tecnica1', 'Mediana.Tecnica2', "ShapiroWilk.Tecnica1", "ShapiroWilk.Tecnica2")
for (nivel in niveles){
  for (tamaño in muestras){
    diffs <- (df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Precision) |>  unlist()) - (df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Precision) |>  unlist())
    matriz[nrow(matriz) + 1,] <- c(as.numeric(nivel), 
                                   as.numeric(tamaño), 
                                   wilcox.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Precision) |>  unlist(),
                                               df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Precision) |>  unlist(),
                                               paired = T)$p.value,
                                   (sum(diffs > 0) + 0.5*sum(diffs == 0)) / length(diffs),
                                   df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Precision) |>  unlist() |> median(),
                                   df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Precision) |>  unlist() |> median(),
                                   ifelse(length(unique(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Precision) |>  unlist()))==1, NA,
                                          shapiro.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Precision) |>  unlist())$p.value),
                                   ifelse(length(unique(df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Precision) |>  unlist()))==1, NA,
                                          shapiro.test(df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Precision) |>  unlist())$p.value)
    )
  }
}

cat(unique(matriz$ShapiroWilk.Tecnica1 < 0.01), unique(matriz$ShapiroWilk.Tecnica2 < 0.01))

comparaciones <- matriz |> mutate(Diferencia.Wilcoxon = ifelse(Wilcoxon.pvalue <= 0.05, T, F), 
                                  Resultado = ifelse(Wilcoxon.PS > 0.5, "BBNR+J48", "FI+J48"),
                                  Resultado = if_else(Diferencia.Wilcoxon == F,"Sin diferencias", Resultado),
                                  Resultado = if_else(is.na(Diferencia.Wilcoxon),"Sin diferencias", Resultado),
                                  ShapiroWilk.Tecnica1 = ifelse(is.na(ShapiroWilk.Tecnica1), 0, ShapiroWilk.Tecnica1),
                                  ShapiroWilk.Tecnica2 = ifelse(is.na(ShapiroWilk.Tecnica2), 0, ShapiroWilk.Tecnica2),
                                  VariableX = "Mayor precisión", VariableY = "Entrenamiento")

matriz <- data.frame(matrix(ncol = 8, nrow = 0)) 
colnames(matriz) <- c('Nivel', 'Tamaño', 'Wilcoxon.pvalue', 'Wilcoxon.PS', 'Mediana.Tecnica1', 'Mediana.Tecnica2', "ShapiroWilk.Tecnica1", "ShapiroWilk.Tecnica2")
for (nivel in niveles){
  for (tamaño in muestras){
    diffs <- (df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(AUC) |>  unlist()) - (df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(AUC) |>  unlist())
    matriz[nrow(matriz) + 1,] <- c(as.numeric(nivel), 
                                   as.numeric(tamaño), 
                                   wilcox.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(AUC) |>  unlist(),
                                               df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(AUC) |>  unlist(),
                                               paired = T)$p.value,
                                   (sum(diffs > 0) + 0.5*sum(diffs == 0)) / length(diffs),
                                   df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(AUC) |>  unlist() |> median(),
                                   df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(AUC) |>  unlist() |> median(),
                                   ifelse(length(unique(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(AUC) |>  unlist()))==1, NA,
                                          shapiro.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(AUC) |>  unlist())$p.value),
                                   ifelse(length(unique(df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(AUC) |>  unlist()))==1, NA,
                                          shapiro.test(df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(AUC) |>  unlist())$p.value)
    )
  }
}

cat(unique(matriz$ShapiroWilk.Tecnica1 < 0.01), unique(matriz$ShapiroWilk.Tecnica2 < 0.01))

comparaciones <- rbind(comparaciones,
                       matriz |> mutate(Diferencia.Wilcoxon = ifelse(Wilcoxon.pvalue <= 0.05, T, F), 
                                        Resultado = ifelse(Wilcoxon.PS > 0.5, "BBNR+J48", "FI+J48"),
                                        Resultado = if_else(Diferencia.Wilcoxon == F,"Sin diferencias", Resultado),
                                        Resultado = if_else(is.na(Diferencia.Wilcoxon),"Sin diferencias", Resultado),
                                        ShapiroWilk.Tecnica1 = ifelse(is.na(ShapiroWilk.Tecnica1), 0, ShapiroWilk.Tecnica1),
                                        ShapiroWilk.Tecnica2 = ifelse(is.na(ShapiroWilk.Tecnica2), 0, ShapiroWilk.Tecnica2),
                                        VariableX = "Mayor AUC", VariableY = "Entrenamiento"))

matriz <- data.frame(matrix(ncol = 8, nrow = 0)) 
colnames(matriz) <- c('Nivel', 'Tamaño', 'Wilcoxon.pvalue', 'Wilcoxon.PS', 'Mediana.Tecnica1', 'Mediana.Tecnica2', "ShapiroWilk.Tecnica1", "ShapiroWilk.Tecnica2")
for (nivel in niveles){
  for (tamaño in muestras){
    diffs <- (df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Nodos) |>  unlist()) - (df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Nodos) |>  unlist())
    matriz[nrow(matriz) + 1,] <- c(as.numeric(nivel), 
                                   as.numeric(tamaño), 
                                   wilcox.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Nodos) |>  unlist(),
                                               df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Nodos) |>  unlist(),
                                               paired = T)$p.value,
                                   (sum(diffs > 0) + 0.5*sum(diffs == 0)) / length(diffs),
                                   df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Nodos) |>  unlist() |> median(),
                                   df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Nodos) |>  unlist() |> median(),
                                   ifelse(length(unique(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Nodos) |>  unlist()))==1, NA,
                                          shapiro.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Nodos) |>  unlist())$p.value),
                                   ifelse(length(unique(df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Nodos) |>  unlist()))==1, NA,
                                          shapiro.test(df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Nodos) |>  unlist())$p.value)
    )
  }
}

cat(unique(matriz$ShapiroWilk.Tecnica1 < 0.01), unique(matriz$ShapiroWilk.Tecnica2 < 0.01))

comparaciones <- rbind(comparaciones,
                       matriz |> mutate(Diferencia.Wilcoxon = ifelse(Wilcoxon.pvalue <= 0.05, T, F), 
                                        Resultado = ifelse(Wilcoxon.PS < 0.5, "BBNR+J48", "FI+J48"),
                                        Resultado = if_else(Diferencia.Wilcoxon == F,"Sin diferencias", Resultado),
                                        Resultado = if_else(is.na(Diferencia.Wilcoxon),"Sin diferencias", Resultado),
                                        ShapiroWilk.Tecnica1 = ifelse(is.na(ShapiroWilk.Tecnica1), 0, ShapiroWilk.Tecnica1),
                                        ShapiroWilk.Tecnica2 = ifelse(is.na(ShapiroWilk.Tecnica2), 0, ShapiroWilk.Tecnica2),
                                        VariableX = "Menor # de nodos", VariableY = "Entrenamiento"))


matriz <- data.frame(matrix(ncol = 8, nrow = 0)) 
colnames(matriz) <- c('Nivel', 'Tamaño', 'Wilcoxon.pvalue', 'Wilcoxon.PS', 'Mediana.Tecnica1', 'Mediana.Tecnica2', "ShapiroWilk.Tecnica1", "ShapiroWilk.Tecnica2")
for (nivel in niveles){
  for (tamaño in muestras){
    diffs <- (df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Tiempo) |>  unlist()) - (df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Tiempo) |>  unlist())
    matriz[nrow(matriz) + 1,] <- c(as.numeric(nivel), 
                                   as.numeric(tamaño), 
                                   wilcox.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Tiempo) |>  unlist(),
                                               df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Tiempo) |>  unlist(),
                                               paired = T)$p.value,
                                   (sum(diffs > 0) + 0.5*sum(diffs == 0)) / length(diffs),
                                   df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Tiempo) |>  unlist() |> median(),
                                   df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Tiempo) |>  unlist() |> median(),
                                   ifelse(length(unique(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Tiempo) |>  unlist()))==1, NA,
                                          shapiro.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Tiempo) |>  unlist())$p.value),
                                   ifelse(length(unique(df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Tiempo) |>  unlist()))==1, NA,
                                          shapiro.test(df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Tiempo) |>  unlist())$p.value)
    )
  }
}

cat(unique(matriz$ShapiroWilk.Tecnica1 < 0.01), unique(matriz$ShapiroWilk.Tecnica2 < 0.01))

comparaciones <- rbind(comparaciones,
                       matriz |> mutate(Diferencia.Wilcoxon = ifelse(Wilcoxon.pvalue <= 0.05, T, F), 
                                        Resultado = ifelse(Wilcoxon.PS < 0.5, "BBNR+J48", "FI+J48"),
                                        Resultado = if_else(Diferencia.Wilcoxon == F,"Sin diferencias", Resultado),
                                        Resultado = if_else(is.na(Diferencia.Wilcoxon),"Sin diferencias", Resultado),
                                        ShapiroWilk.Tecnica1 = ifelse(is.na(ShapiroWilk.Tecnica1), 0, ShapiroWilk.Tecnica1),
                                        ShapiroWilk.Tecnica2 = ifelse(is.na(ShapiroWilk.Tecnica2), 0, ShapiroWilk.Tecnica2),
                                        VariableX = "Menor tiempo", VariableY = "Entrenamiento"))

#####
matriz <- data.frame(matrix(ncol = 8, nrow = 0)) 
colnames(matriz) <- c('Nivel', 'Tamaño', 'Wilcoxon.pvalue', 'Wilcoxon.PS', 'Mediana.Tecnica1', 'Mediana.Tecnica2', "ShapiroWilk.Tecnica1", "ShapiroWilk.Tecnica2")
for (nivel in niveles){
  for (tamaño in muestras){
    diffs <- (df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Reduccion) |>  unlist()) - (df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Reduccion) |>  unlist())
    matriz[nrow(matriz) + 1,] <- c(as.numeric(nivel), 
                                   as.numeric(tamaño), 
                                   wilcox.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Reduccion) |>  unlist(),
                                               df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Reduccion) |>  unlist(),
                                               paired = T)$p.value,
                                   (sum(diffs > 0) + 0.5*sum(diffs == 0)) / length(diffs),
                                   df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Reduccion) |>  unlist() |> median(),
                                   df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Reduccion) |>  unlist() |> median(),
                                   ifelse(length(unique(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Reduccion) |>  unlist()))==1, NA,
                                          shapiro.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Reduccion) |>  unlist())$p.value),
                                   ifelse(length(unique(df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Reduccion) |>  unlist()))==1, NA,
                                          shapiro.test(df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Reduccion) |>  unlist())$p.value)
    )
  }
}

cat(unique(matriz$ShapiroWilk.Tecnica1 < 0.01), unique(matriz$ShapiroWilk.Tecnica2 < 0.01))

comparaciones <- rbind(comparaciones, matriz |> mutate(Diferencia.Wilcoxon = ifelse(Wilcoxon.pvalue <= 0.05, T, F), 
                                                       Resultado = ifelse(Wilcoxon.PS < 0.5, "BBNR+J48", "FI+J48"),
                                                       Resultado = if_else(Diferencia.Wilcoxon == F,"Sin diferencias", Resultado),
                                                       Resultado = if_else(is.na(Diferencia.Wilcoxon),"Sin diferencias", Resultado),
                                                       ShapiroWilk.Tecnica1 = ifelse(is.na(ShapiroWilk.Tecnica1), 0, ShapiroWilk.Tecnica1),
                                                       ShapiroWilk.Tecnica2 = ifelse(is.na(ShapiroWilk.Tecnica2), 0, ShapiroWilk.Tecnica2),
                                                       VariableX = "Menor % de datos", VariableY = "Entrenamiento"))

matriz <- data.frame(matrix(ncol = 8, nrow = 0)) 
colnames(matriz) <- c('Nivel', 'Tamaño', 'Wilcoxon.pvalue', 'Wilcoxon.PS', 'Mediana.Tecnica1', 'Mediana.Tecnica2', "ShapiroWilk.Tecnica1", "ShapiroWilk.Tecnica2")
for (nivel in niveles){
  for (tamaño in muestras){
    diffs <- (df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Inconsistencias) |>  unlist()) - (df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Inconsistencias) |>  unlist())
    matriz[nrow(matriz) + 1,] <- c(as.numeric(nivel), 
                                   as.numeric(tamaño), 
                                   wilcox.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Inconsistencias) |>  unlist(),
                                               df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Inconsistencias) |>  unlist(),
                                               paired = T)$p.value,
                                   (sum(diffs > 0) + 0.5*sum(diffs == 0)) / length(diffs),
                                   df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Inconsistencias) |>  unlist() |> median(),
                                   df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Inconsistencias) |>  unlist() |> median(),
                                   ifelse(length(unique(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Inconsistencias) |>  unlist()))==1, NA,
                                          shapiro.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Inconsistencias) |>  unlist())$p.value),
                                   ifelse(length(unique(df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Inconsistencias) |>  unlist()))==1, NA,
                                          shapiro.test(df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(Inconsistencias) |>  unlist())$p.value)
    )
  }
}

cat(unique(matriz$ShapiroWilk.Tecnica1 < 0.01), unique(matriz$ShapiroWilk.Tecnica2 < 0.01))

comparaciones <- rbind(comparaciones,
                       matriz |> mutate(Diferencia.Wilcoxon = ifelse(Wilcoxon.pvalue <= 0.05, T, F), 
                                        Resultado = ifelse(Wilcoxon.PS < 0.5, "BBNR+J48", "FI+J48"),
                                        Resultado = if_else(Diferencia.Wilcoxon == F,"Sin diferencias", Resultado),
                                        Resultado = if_else(is.na(Diferencia.Wilcoxon),"Sin diferencias", Resultado),
                                        ShapiroWilk.Tecnica1 = ifelse(is.na(ShapiroWilk.Tecnica1), 0, ShapiroWilk.Tecnica1),
                                        ShapiroWilk.Tecnica2 = ifelse(is.na(ShapiroWilk.Tecnica2), 0, ShapiroWilk.Tecnica2),
                                        VariableX = "Menos inconsistencias", VariableY = "Entrenamiento"))

matriz <- data.frame(matrix(ncol = 8, nrow = 0)) 
colnames(matriz) <- c('Nivel', 'Tamaño', 'Wilcoxon.pvalue', 'Wilcoxon.PS', 'Mediana.Tecnica1', 'Mediana.Tecnica2', "ShapiroWilk.Tecnica1", "ShapiroWilk.Tecnica2")
for (nivel in niveles){
  for (tamaño in muestras){
    diffs <- (df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(F4) |>  unlist()) - (df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(F4) |>  unlist())
    matriz[nrow(matriz) + 1,] <- c(as.numeric(nivel), 
                                   as.numeric(tamaño), 
                                   wilcox.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(F4) |>  unlist(),
                                               df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(F4) |>  unlist(),
                                               paired = T)$p.value,
                                   (sum(diffs > 0) + 0.5*sum(diffs == 0)) / length(diffs),
                                   df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(F4) |>  unlist() |> median(),
                                   df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(F4) |>  unlist() |> median(),
                                   ifelse(length(unique(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(F4) |>  unlist()))==1, NA,
                                          shapiro.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(F4) |>  unlist())$p.value),
                                   ifelse(length(unique(df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(F4) |>  unlist()))==1, NA,
                                          shapiro.test(df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(F4) |>  unlist())$p.value)
    )
  }
}

cat(unique(matriz$ShapiroWilk.Tecnica1 < 0.01), unique(matriz$ShapiroWilk.Tecnica2 < 0.01))

comparaciones <- rbind(comparaciones,
                       matriz |> mutate(Diferencia.Wilcoxon = ifelse(Wilcoxon.pvalue <= 0.05, T, F), 
                                        Resultado = ifelse(Wilcoxon.PS < 0.5, "BBNR+J48", "FI+J48"),
                                        Resultado = if_else(Diferencia.Wilcoxon == F,"Sin diferencias", Resultado),
                                        Resultado = if_else(is.na(Diferencia.Wilcoxon),"Sin diferencias", Resultado),
                                        ShapiroWilk.Tecnica1 = ifelse(is.na(ShapiroWilk.Tecnica1), 0, ShapiroWilk.Tecnica1),
                                        ShapiroWilk.Tecnica2 = ifelse(is.na(ShapiroWilk.Tecnica2), 0, ShapiroWilk.Tecnica2),
                                        VariableX = "Menor F4", VariableY = "Entrenamiento"))



matriz <- data.frame(matrix(ncol = 8, nrow = 0)) 
colnames(matriz) <- c('Nivel', 'Tamaño', 'Wilcoxon.pvalue', 'Wilcoxon.PS', 'Mediana.Tecnica1', 'Mediana.Tecnica2', "ShapiroWilk.Tecnica1", "ShapiroWilk.Tecnica2")
for (nivel in niveles){
  for (tamaño in muestras){
    diffs <- (df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(ER1) |>  unlist()) - (df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(ER1) |>  unlist())
    matriz[nrow(matriz) + 1,] <- c(as.numeric(nivel), 
                                   as.numeric(tamaño), 
                                   wilcox.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(ER1) |>  unlist(),
                                               df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(ER1) |>  unlist(),
                                               paired = T)$p.value,
                                   (sum(diffs > 0) + 0.5*sum(diffs == 0)) / length(diffs),
                                   df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(ER1) |>  unlist() |> median(),
                                   df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(ER1) |>  unlist() |> median(),
                                   ifelse(length(unique(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(ER1) |>  unlist()))==1, NA,
                                          shapiro.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(ER1) |>  unlist())$p.value),
                                   ifelse(length(unique(df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(ER1) |>  unlist()))==1, NA,
                                          shapiro.test(df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(ER1) |>  unlist())$p.value)
    )
  }
}

cat(unique(matriz$ShapiroWilk.Tecnica1 < 0.01), unique(matriz$ShapiroWilk.Tecnica2 < 0.01))

comparaciones <- rbind(comparaciones,
                       matriz |> mutate(Diferencia.Wilcoxon = ifelse(Wilcoxon.pvalue <= 0.05, T, F), 
                                        Resultado = ifelse(Wilcoxon.PS < 0.5, "BBNR+J48", "FI+J48"),
                                        Resultado = if_else(Diferencia.Wilcoxon == F,"Sin diferencias", Resultado),
                                        Resultado = if_else(is.na(Diferencia.Wilcoxon),"Sin diferencias", Resultado),
                                        ShapiroWilk.Tecnica1 = ifelse(is.na(ShapiroWilk.Tecnica1), 0, ShapiroWilk.Tecnica1),
                                        ShapiroWilk.Tecnica2 = ifelse(is.na(ShapiroWilk.Tecnica2), 0, ShapiroWilk.Tecnica2),
                                        VariableX = "Menor % de ER1", VariableY = "Entrenamiento"))

matriz <- data.frame(matrix(ncol = 8, nrow = 0)) 
colnames(matriz) <- c('Nivel', 'Tamaño', 'Wilcoxon.pvalue', 'Wilcoxon.PS', 'Mediana.Tecnica1', 'Mediana.Tecnica2', "ShapiroWilk.Tecnica1", "ShapiroWilk.Tecnica2")
for (nivel in niveles){
  for (tamaño in muestras){
    diffs <- (df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(ER2) |>  unlist()) - (df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(ER2) |>  unlist())
    matriz[nrow(matriz) + 1,] <- c(as.numeric(nivel), 
                                   as.numeric(tamaño), 
                                   ifelse(as.numeric(nivel)==0, NA, 
                                          wilcox.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(ER2) |>  unlist(),
                                                      df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(ER2) |>  unlist(),
                                                      paired = T)$p.value),
                                   (sum(diffs > 0) + 0.5*sum(diffs == 0)) / length(diffs),
                                   df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(ER2) |>  unlist() |> median(),
                                   df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(ER2) |>  unlist() |> median(),
                                   ifelse(length(unique(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(ER2) |>  unlist()))==1, NA,
                                          shapiro.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(ER2) |>  unlist())$p.value),
                                   ifelse(length(unique(df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(ER2) |>  unlist()))==1, NA,
                                          shapiro.test(df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(ER2) |>  unlist())$p.value)
    )
  }
}

cat(unique(matriz$ShapiroWilk.Tecnica1 < 0.01), unique(matriz$ShapiroWilk.Tecnica2 < 0.01))

comparaciones <- rbind(comparaciones,
                       matriz |> mutate(Diferencia.Wilcoxon = ifelse(Wilcoxon.pvalue <= 0.05, T, F), 
                                        Resultado = ifelse(Wilcoxon.PS < 0.5, "BBNR+J48", "FI+J48"),
                                        Resultado = if_else(Diferencia.Wilcoxon == F,"Sin diferencias", Resultado),
                                        Resultado = if_else(is.na(Diferencia.Wilcoxon),"Sin diferencias", Resultado),
                                        ShapiroWilk.Tecnica1 = ifelse(is.na(ShapiroWilk.Tecnica1), 0, ShapiroWilk.Tecnica1),
                                        ShapiroWilk.Tecnica2 = ifelse(is.na(ShapiroWilk.Tecnica2), 0, ShapiroWilk.Tecnica2),
                                        VariableX = "Menor % de ER2", VariableY = "Entrenamiento"))


matriz <- data.frame(matrix(ncol = 8, nrow = 0)) 
colnames(matriz) <- c('Nivel', 'Tamaño', 'Wilcoxon.pvalue', 'Wilcoxon.PS', 'Mediana.Tecnica1', 'Mediana.Tecnica2', "ShapiroWilk.Tecnica1", "ShapiroWilk.Tecnica2")
for (nivel in niveles){
  for (tamaño in muestras){
    diffs <- (df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(DivergenciaKL) |>  unlist()) - (df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(DivergenciaKL) |>  unlist())
    matriz[nrow(matriz) + 1,] <- c(as.numeric(nivel), 
                                   as.numeric(tamaño), 
                                   wilcox.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(DivergenciaKL) |>  unlist(),
                                               df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(DivergenciaKL) |>  unlist(),
                                               paired = T)$p.value,
                                   (sum(diffs > 0) + 0.5*sum(diffs == 0)) / length(diffs),
                                   df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(DivergenciaKL) |>  unlist() |> median(),
                                   df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(DivergenciaKL) |>  unlist() |> median(),
                                   ifelse(length(unique(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(DivergenciaKL) |>  unlist()))==1, NA,
                                          shapiro.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(DivergenciaKL) |>  unlist())$p.value),
                                   ifelse(length(unique(df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(DivergenciaKL) |>  unlist()))==1, NA,
                                          shapiro.test(df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(DivergenciaKL) |>  unlist())$p.value)
    )
  }
}

cat(unique(matriz$ShapiroWilk.Tecnica1 < 0.01), unique(matriz$ShapiroWilk.Tecnica2 < 0.01))

comparaciones <- rbind(comparaciones,
                       matriz |> mutate(Diferencia.Wilcoxon = ifelse(Wilcoxon.pvalue <= 0.05, T, F), 
                                        Resultado = ifelse(Wilcoxon.PS < 0.5, "BBNR+J48", "FI+J48"),
                                        Resultado = if_else(Diferencia.Wilcoxon == F,"Sin diferencias", Resultado),
                                        Resultado = if_else(is.na(Diferencia.Wilcoxon),"Sin diferencias", Resultado),
                                        ShapiroWilk.Tecnica1 = ifelse(is.na(ShapiroWilk.Tecnica1), 0, ShapiroWilk.Tecnica1),
                                        ShapiroWilk.Tecnica2 = ifelse(is.na(ShapiroWilk.Tecnica2), 0, ShapiroWilk.Tecnica2),
                                        VariableX = "Menor divergencia KL", VariableY = "Entrenamiento"))

comparaciones$VariableX <- factor(comparaciones$VariableX, levels = c("Mayor precisión", "Mayor AUC", "Menor # de nodos", "Menor tiempo",
                                                                      "Menor % de datos", "Menos inconsistencias",
                                                                      "Menor F4", "Menor % de ER1", "Menor % de ER2", "Menor divergencia KL"))

comparaciones$Resultado <- factor(comparaciones$Resultado, levels = c("FI+J48", "Sin diferencias", "BBNR+J48"))

comparaciones |> mutate(Entrenamiento = Tamaño*0.9) |> 
  ggplot(aes(x = as.factor(Nivel*100), y = as.factor(Entrenamiento), fill = Resultado)) + 
  geom_tile(color = "black") + xlab("Nivel de ruido") + ylab("Tamaño del entrenamiento") +
  coord_equal() + theme_bw() + scale_x_discrete(expand=c(0,0))+  scale_y_discrete(expand=c(0,0))+
  scale_fill_manual(values = c("#18529D", "white", "#28AD56")) +
  facet_wrap(VariableX~., ncol =4) + 
  theme(legend.position = "top",legend.margin=margin(0,0,4,0), legend.box.margin=margin(-10,-10,-10,-10),
        panel.grid.minor = element_blank(), panel.grid.major = element_line(linewidth = 0.35),
        axis.title = element_text(family = "GillSansMT"), axis.text = element_text(family = "GillSansMT"), 
        strip.text = element_text(family = "GillSansMT"), strip.background = element_rect(fill = "#F3F3F3"),
        strip.placement = "outside", legend.text = element_text(family = "GillSansMT"),
        legend.title =element_text(family = "GillSansMT"), plot.margin = unit(c(0.3,0,0,0), "cm")) 
ggsave("E5-Calor-ComparaciónBBNR.pdf", width = 6, height = 2.7, units = "in")
