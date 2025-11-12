# Definición del directorio de trabajo
library(rstudioapi)
setwd(dirname(getActiveDocumentContext()$path))  

# Librerias usadas
library(dplyr)
library(ggplot2)
library(ggdist)
library(sysfonts)
library(showtext)
library(reshape2)

# Carga de fuente
font_add("GillSansMT", regular = "GIL_____.TTF")
showtext_auto()

etiquetas <- c('900' = 'Entrenamiento: 900',
               '4500' = 'Entrenamiento: 4.5K', '9000' = 'Entrenamiento: 9K',
               '45000' = 'Entrenamiento: 45K', '90000' = 'Entrenamiento: 90K')

tema <- theme_bw() +  
  theme(legend.position = "top",legend.margin=margin(0,0,0,0), legend.box.margin=margin(-10,-10,-10,-10),
        panel.grid.minor = element_blank(), panel.grid.major = element_line(linewidth = 0.35),
        axis.title.y = element_blank(), axis.title = element_text(family = "GillSansMT"), 
        axis.text = element_text(family = "GillSansMT"), strip.text = element_text(family = "GillSansMT"),
        strip.placement = "outside", strip.background = element_rect(fill = "#F3F3F3"),
        legend.text = element_text(family = "GillSansMT"), legend.title =element_text(family = "GillSansMT"),
        plot.margin = unit(c(0.4 ,0,0,0), "cm")) 


# COMPARACIÓN CON WINDOWING+J48

niveles  <- c(0.0, 0.1, 0.2, 0.3, 0.4)
muestras <- c(1000, 2500, 5000, 7500, 10000, 25000, 50000, 75000, 100000, 500000)
df <- read.csv("../ResultadosNCAR/4-FI+j48-NCAR.txt", stringsAsFactors = T)
df2 <- read.csv("../ResultadosNCAR/2-j48ConPoda-NCAR.txt", stringsAsFactors = T)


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

comparaciones <- comparaciones |> mutate(Resultado = ifelse(Central.dif > 0, "FI+J48", "J48"),
                                         Resultado = ifelse(Central.dif == 0, ifelse(Test.PS > 0.5, "FI+J48", "J48"), Resultado),
                                         Resultado = ifelse(Diferencia.Test.adj == F,"Sin diferencias", Resultado),
                                         Resultado = ifelse(is.na(Diferencia.Test.adj),"Sin diferencias", Resultado),
                                         Resultado = ifelse(VariableX == "Menor # de nodos", 
                                                            ifelse(Resultado == "J48", "FI+J48", 
                                                                   ifelse(Resultado == "FI+J48", "J48", "Sin diferencias")), Resultado),
                                         Test.PS = ifelse(VariableX == "Menor # de nodos", 
                                                          1-Test.PS, Test.PS))

comparaciones <- comparaciones |> mutate(Test.PS = ifelse(is.na(Test.pvalue.adj), 
                                                              "-", sprintf(Test.PS, fmt = "%0.2f")),
                                         Test.PS = ifelse(Diferencia.Test.adj == F & Test.PS != "-", 
                                                              "-", Test.PS))

comparaciones$Resultado <- factor(comparaciones$Resultado, levels = c("FI+J48", "Sin diferencias", "J48"))
  
comparaciones |> mutate(Tamaño = as.numeric(Tamaño)) |> filter(Tamaño %in% c(1000, 5000, 10000, 50000, 100000, 500000)) |> 
  mutate(Entrenamiento = Tamaño*0.9) |> 
  ggplot(aes(x = as.factor(Nivel), y = as.factor(Entrenamiento), fill = Resultado, label = Test.PS)) + 
  geom_tile(color = "black") + xlab("Nivel de ruido") +
  coord_equal() + theme_bw() + scale_x_discrete(expand=c(0,0))+  scale_y_discrete(expand=c(0,0))+
  scale_fill_manual(values = c("#28AD56", "white", "#18529D")) +
  facet_grid(.~VariableX, switch = "y") + tema + ylab("Tamaño del entrenamiento") + 
  geom_text(family = "GillSansMT", size = 2) + theme(axis.title.y = element_text(angle = 90))

ggsave("Gráficas/E4-MC-MétricasÁrbol.pdf", width = 6, height = 2.7, units = "in")

# Diagramas de caja, diferencias entre WJ48 y J48

df <- read.csv("../ResultadosNCAR/4-FI+j48-NCAR.txt")
df$Conjunto <- factor(df$Conjunto, levels = c("qb", "mux11"))
df <- df |> mutate(Entrenamiento = Tamaño*0.9)
names(df) <- paste(names(df), "tec1", sep = ".")

df2 <- read.csv("../ResultadosNCAR/2-j48ConPoda-NCAR.txt")
df2$Conjunto <- factor(df2$Conjunto, levels = c("qb", "mux11"))
df2 <- df2 |> mutate(Entrenamiento = Tamaño*0.9)
names(df2) <- paste(names(df2), "tec2", sep = ".")

a <- cbind(df, df2) |> mutate(DiferenciaPrecision = Precision.tec1-Precision.tec2, Variable = "Precisión") |> 
  select(Ruido.tec1, Conjunto.tec1, Entrenamiento.tec1, Tamaño.tec1, DiferenciaPrecision, Variable)

#a <- a |> filter(Entrenamiento.tec1 == 90000, Ruido.tec1 == 30, DiferenciaPrecision !=0)

b <- cbind(df, df2) |> mutate(DiferenciaAUC = AUC.tec1-AUC.tec2, Variable = "AUC-ROC") |> 
  select(Ruido.tec1, Conjunto.tec1, Entrenamiento.tec1, Tamaño.tec1, DiferenciaAUC, Variable)

#b <- b |> filter(Entrenamiento.tec1 == 90000, Ruido.tec1 == 30, DiferenciaAUC !=0)

names(a) <- c("Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Diferencia", "Variable")
names(b) <- c("Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Diferencia", "Variable")

c <- rbind(a,b) |> group_by(Ruido, Tamaño) |> summarise() |> 
  full_join(comparaciones |> filter(VariableX == "Mayor precisión" | VariableX == "Mayor AUC"), 
            by = c("Ruido" = "Nivel", "Tamaño" = "Tamaño")) |> 
  select(Ruido, Tamaño, Resultado, VariableX) |>
  mutate(VariableX = ifelse(VariableX=="Mayor AUC", "AUC-ROC", "Precisión"))

d <- rbind(a,b) |> full_join(c, by = c("Ruido"="Ruido", "Tamaño"="Tamaño", "Variable"="VariableX")) |> 
  mutate(Variable = ifelse(Variable == "Precisión", "Diferencia en precisión", "Diferencia en AUC-ROC"))

d |> filter (Tamaño %in% c(1000, 5000, 10000, 50000, 100000), Diferencia !=0) |> 
  mutate(Variable = factor(Variable, levels = c("Diferencia en precisión", "Diferencia en AUC-ROC"))) |> 
  ggplot(aes(x = Ruido, y = Diferencia, group = Ruido, color = Resultado)) + 
  #geom_violin(scale = "width", linewidth = 0.3) + 
  geom_boxplot(width = 7, linewidth = 0.3, outlier.size = 0.25) +
  geom_hline(aes(yintercept = 0), color = "black", linewidth = 0.3) +
  geom_text(data = d |> filter (Tamaño %in% c(1000, 5000, 10000, 50000, 100000), Diferencia !=0) |>
              group_by(Ruido, Tamaño, Entrenamiento, Variable) |> summarise(n = n(), max = max(Diferencia)) |> 
              mutate(Variable = factor(Variable, levels = c("Diferencia en precisión", "Diferencia en AUC-ROC"))),
            aes(x = Ruido, y = max + 2, label = n), color = "black", size = 2) +
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas), switch = "y", scales = "free") + 
  xlab("Nivel de ruido")  + tema + scale_y_continuous(breaks = seq(-100,100,10))+
  scale_x_continuous(limits = c(-5, 45),breaks = seq(0, 40, 10)) +
  scale_color_manual(values = c("#28AD56", "gray", "#18529D"))
ggsave("Gráficas/E4-DC-PrecisiónÁrbol.pdf", width = 6, height = 3.5, units = "in")

a <- cbind(df, df2) |> mutate(DiferenciaAUC = Nodos.tec1-Nodos.tec2, Variable = "Nodos") |> 
  select(Ruido.tec1, Conjunto.tec1, Entrenamiento.tec1, Tamaño.tec1, DiferenciaAUC, Variable)
names(a) <- c("Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Diferencia", "Variable")

b <- a |> group_by(Ruido, Tamaño) |> summarise() |> 
  full_join(comparaciones |> filter(VariableX == "Menor # de nodos"), 
            by = c("Ruido" = "Nivel", "Tamaño" = "Tamaño")) |> 
  select(Ruido, Tamaño, Resultado, VariableX) |>
  mutate(VariableX = "Nodos")

c <- a |> full_join(b, by = c("Ruido"="Ruido", "Tamaño"="Tamaño", "Variable"="VariableX")) |> 
  mutate(Variable = "Diferencia en nodos")

c |> filter (Tamaño %in% c(1000, 5000, 10000, 50000, 100000), Diferencia != 0) |>  
  ggplot(aes(x = Ruido, y = Diferencia, group = Ruido, color = Resultado)) + 
  #geom_violin(scale = "width", linewidth = 0.3) + 
  geom_boxplot(width = 7, linewidth = 0.3, outlier.size = 0.25) +
  geom_hline(aes(yintercept = 0), color = "black", linewidth = 0.3) +
  geom_text(data = c |> filter (Tamaño %in% c(1000, 5000, 10000, 50000, 100000), Diferencia !=0) |>
              group_by(Ruido, Tamaño, Entrenamiento, Variable) |> summarise(n = n(), max = max(Diferencia)) |> 
              mutate(Variable = factor(Variable, levels = c("Diferencia en nodos"))),
            aes(x = Ruido, y = max + 50, label = n), color = "black", size = 2) +
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas), switch = "y", scales = "free") + 
  xlab("Nivel de ruido")  + tema + scale_y_continuous(breaks = seq(0,1500,250))+
  scale_x_continuous(limits = c(-5, 45),breaks = seq(0, 40, 10)) +
  scale_color_manual(values = c("gray", "#18529D"))
ggsave("Gráficas/E4-DC-NodosÁrbol.pdf", width = 6, height = 2, units = "in")

# Gráficos de lineas

df <- read.csv("../ResumenesNCAR/4-Resumen-FI+j48-NCAR.csv")
df$Conjunto <- factor(df$Conjunto, levels = c("qb", "mux11"))
df <- df |> mutate(Entrenamiento = Tamaño*0.9)

df2 <- read.csv("../ResumenesNCAR/2-Resumen-j48ConPoda-NCAR.csv")
df2$Conjunto <- factor(df2$Conjunto, levels = c("qb", "mux11"))
df2 <- df2 |> mutate(Entrenamiento = Tamaño*0.9)
# 
# a <- df |> mutate(Variable = "Precisión", Tecnica = "FI+j48") |>
#   select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, Precision.mn,
#          Precision.md, Precision.mi, Precision.ma)
# 
# c <- df2 |> mutate(Variable = "Precisión", Tecnica = "j48") |>
#   select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, Precision.mn,
#          Precision.md, Precision.mi, Precision.ma)
# 
# names(a) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento",
#               "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
# names(c) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento",
#               "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
# 
# b <- df |> mutate(Variable = "AUC-ROC", Tecnica = "FI+j48") |>
#   select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, AUC.mn,
#          AUC.md, AUC.mi, AUC.ma)
# 
# d <- df2 |> mutate(Variable = "AUC-ROC", Tecnica = "j48") |>
#   select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, AUC.mn,
#          AUC.md, AUC.mi, AUC.ma)
# 
# names(b) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento",
#               "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
# names(d) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento",
#               "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
# 
# e <- df |> mutate(Variable = "Nodos", Tecnica ="FI+j48") |>
#   select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, Nodos.mn,
#          Nodos.md, Nodos.mi, Nodos.ma)
# 
# f <- df2 |> mutate(Variable = "Nodos", Tecnica ="j48") |>
#   select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, Nodos.mn,
#          Nodos.md, Nodos.mi, Nodos.ma)
# 
# names(e) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento",
#               "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
# names(f) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento",
#               "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
# 
# rbind(a, b, c, d, e, f) |> filter (Tamaño %in% c(1000, 5000, 10000, 50000, 100000)) |> 
#   mutate(Variable = factor(Variable, levels = c("Precisión", "AUC-ROC",  "Nodos")),
#          Técnica = factor(Técnica, levels =c("FI+j48", "j48"))) |> 
#   ggplot(aes(x = Ruido, y = Media, group = interaction(Conjunto, Técnica), color = Conjunto)) +
#   geom_point(size = 0.8) + geom_line(aes(linetype = Técnica), linewidth = 0.3, alpha=0.7) + 
#   facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas),
#              switch = "y", scales = "free_y") + 
#   xlab("Nivel de ruido") + scale_colour_manual(values = c("#18529D", "#28AD56")) + tema
# ggsave("Gráficas/E4-GL-MétricasÁrbol.pdf", width = 6, height = 4.5, units = "in")

# Los tiempos de inducción del J48 y el filtro no son comparables

a <- df |> mutate(Variable = "% ejemplos usados") |> 
  select(Variable, Ruido, Conjunto, Entrenamiento, Tamaño, Reduccion.mn, 
         Reduccion.md, Reduccion.mi, Reduccion.ma)

b <- df |> mutate(Variable = "Divergencia KL") |> 
  select(Variable, Ruido, Conjunto, Entrenamiento, Tamaño, DivergenciaKL.mn, 
         DivergenciaKL.md, DivergenciaKL.mi, DivergenciaKL.ma)

names(a) <- c("Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño", 
              "Media", "Mediana", "Mínimo", "Máximo")
names(b) <- c("Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño", 
              "Media", "Mediana", "Mínimo", "Máximo")

rbind(a, b) |> filter (Tamaño %in% c(1000, 5000, 10000, 50000, 100000)) |> 
  mutate(Variable = factor(Variable, levels = c("% ejemplos usados", "Divergencia KL"))) |> 
  ggplot(aes(x = Ruido, y = Media, group = Conjunto, color = Conjunto)) +
  geom_smooth(aes(ymin = Mínimo, ymax = Máximo, fill = Conjunto),
              alpha = 0.3, linewidth = 0.3, stat = "identity") + geom_point(size = 0.4) + 
  geom_errorbar(aes(ymin = Mínimo, ymax = Máximo), width = 1, linewidth = 0.3) + 
  geom_point(size = 0.8) + xlab("Nivel de ruido") + 
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas),
             switch = "y", scales = "free_y") + 
  geom_point(aes(x = 0, y = 0), color = "#00000000")+
  scale_colour_manual(values = c("#18529D", "#28AD56")) + 
  scale_fill_manual(values = c("#18529D", "#28AD56")) + tema

ggsave("Gráficas/E4-GL-PropiedadesVentanas.pdf", width = 6, height = 3.2, units = "in")

a <- df |> mutate(Variable = "ER1 (filtrado)") |> 
  select(Variable, Ruido, Conjunto, Entrenamiento, Tamaño, ER1.mn, ER1.md, ER1.mi, ER1.ma)

b <- df |> mutate(Variable = "ER2 (filtrado)") |> 
  select(Variable, Ruido, Conjunto, Entrenamiento, Tamaño, ER2.mn, ER2.md, ER2.mi, ER2.ma)

names(a) <- c("Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño", 
              "Media", "Mediana", "Mínimo", "Máximo")
names(b) <- c("Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño", 
              "Media", "Mediana", "Mínimo", "Máximo")

rbind(a, b) |> filter (Tamaño %in% c(1000, 5000, 10000, 50000, 100000)) |> 
  mutate(Variable = factor(Variable, levels = c("ER1 (filtrado)", "ER2 (filtrado)"))) |> 
  ggplot(aes(x = Ruido, y = Media, group = Conjunto, color = Conjunto)) +
  geom_smooth(aes(ymin = Mínimo, ymax = Máximo, fill = Conjunto),
              alpha = 0.3, linewidth = 0.3, stat = "identity") + geom_point(size = 0.4) + 
  geom_errorbar(aes(ymin = Mínimo, ymax = Máximo), width = 1, linewidth = 0.3) + 
  geom_point(size = 0.8) + xlab("Nivel de ruido") + 
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas), switch = "y") + 
  scale_colour_manual(values = c("#18529D", "#28AD56")) + 
  scale_fill_manual(values = c("#18529D", "#28AD56")) + tema
ggsave("Gráficas/E4-GL-FiltradoVentanas.pdf", width = 6, height = 3.2, units = "in")

a <- df |> mutate(Variable = "Métrica F4") |> 
  select(Variable, Ruido, Conjunto, Entrenamiento, Tamaño, F4.mn, F4.md, F4.mi, F4.ma)

names(a) <- c("Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño", 
              "Media", "Mediana", "Mínimo", "Máximo")

a |> filter (Tamaño %in% c(1000, 5000, 10000, 50000, 100000)) |> 
  mutate(Variable = factor(Variable, levels = c("Métrica F4", "% inconsistencias"))) |> 
  ggplot(aes(x = Ruido, y = Media, group = Conjunto, color = Conjunto)) +
  geom_smooth(aes(ymin = Mínimo, ymax = Máximo, fill = Conjunto),
              alpha = 0.3, linewidth = 0.3, stat = "identity") + geom_point(size = 0.4) + 
  geom_errorbar(aes(ymin = Mínimo, ymax = Máximo), width = 1, linewidth = 0.3) + 
  geom_point(size = 0.8) + xlab("Nivel de ruido") + 
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas), switch = "y") + 
  scale_colour_manual(values = c("#18529D", "#28AD56")) + 
  scale_fill_manual(values = c("#18529D", "#28AD56")) + tema
ggsave("Gráficas/E4-GL-MétricaF4.pdf", width = 6, height = 2, units = "in")

a <- df |> mutate(Variable = "Tiempo (segundos)") |>
  select(Variable, Ruido, Conjunto, Entrenamiento, Tamaño, Tiempo.mn, Tiempo.md, Tiempo.mi, Tiempo.ma)

names(a) <- c("Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño",
              "Media", "Mediana", "Mínimo", "Máximo")

a |> filter (Tamaño %in% c(1000, 5000, 10000, 50000, 100000)) |>
  mutate(Variable = factor(Variable, levels = c("Tiempo (segundos)"))) |>
  ggplot(aes(x = Ruido, y = Media, group = Conjunto, color = Conjunto)) +
  geom_smooth(aes(ymin = Mínimo, ymax = Máximo, fill = Conjunto),
              alpha = 0.3, linewidth = 0.3, stat = "identity") + geom_point(size = 0.4) +
  geom_errorbar(aes(ymin = Mínimo, ymax = Máximo), width = 1, linewidth = 0.3) +
  geom_point(size = 0.8) + xlab("Nivel de ruido") +
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas), switch = "y") +
  scale_colour_manual(values = c("#18529D", "#28AD56")) +
  scale_fill_manual(values = c("#18529D", "#28AD56")) + tema
ggsave("Gráficas/E4-GL-Tiempo.pdf", width = 6, height = 2, units = "in")
