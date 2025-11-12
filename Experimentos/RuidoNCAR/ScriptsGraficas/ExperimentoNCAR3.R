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

etiquetas <- c('900'   = 'Entrenamiento: 900', '4500'  = 'Entrenamiento: 4.5K', 
               '9000'  = 'Entrenamiento: 9K',  '45000' = 'Entrenamiento: 45K',  
               '90000' = 'Entrenamiento: 90K', '450000' = 'Entrenamiento: 450K')

tema <- theme_bw() +  
  theme(legend.position = "top", legend.margin = margin(0, 0, 0, 0), legend.box.margin = margin(-10,-10,-10,-10),
        panel.grid.minor = element_blank(), panel.grid.major = element_line(linewidth = 0.35),
        axis.title.y = element_blank(), axis.title = element_text(family = "GillSansMT"), 
        axis.text = element_text(family = "GillSansMT"), strip.text = element_text(family = "GillSansMT"),
        strip.placement = "outside", strip.background = element_rect(fill = "#F3F3F3"),
        legend.text = element_text(family = "GillSansMT"), legend.title =element_text(family = "GillSansMT"),
        plot.margin = unit(c(0.4,0,0,0), "cm")) 


# COMPARACIÓN CON J48

niveles  <- c(0.0, 0.1, 0.2, 0.3, 0.4)
muestras <- c(1000, 2500, 5000, 7500, 10000, 25000, 50000, 75000, 100000, 500000)
df <- read.csv("../ResultadosNCAR/3-Windowing+j48-NCAR.txt", stringsAsFactors = T)
df2 <- read.csv("../ResultadosNCAR/2-j48ConPoda-NCAR.txt", stringsAsFactors = T)

variables  <- c("Precision", "AUC", "Nodos")
etiquetasv <- c("Mayor precisión", "Mayor AUC", "Menor # de nodos")

comparaciones <- data.frame(matrix(ncol = 13, nrow = 0)) 
colnames(comparaciones) <- c('Nivel', 'Tamaño', 'Wilcoxon.pvalue', 'Wilcoxon.PS', 'Mediana.Tecnica1', 
                             'Mediana.Tecnica2', "ShapiroWilk.dif", "Mediana.dif", "Diferencia.Wilcoxon",
                             "VariableX", "Variable Y", "Wilcoxon.pvalue.adj", "Diferencia.Wilcoxon.adj")

for (i in seq(length(variables))) {
  matriz <- data.frame(matrix(ncol = 8, nrow = 0)) 
  colnames(matriz) <- c('Nivel', 'Tamaño', 'Wilcoxon.pvalue', 'Wilcoxon.PS', 'Mediana.Tecnica1', 'Mediana.Tecnica2', "ShapiroWilk.dif", "Mediana.dif")
  print(i)
  for (nivel in niveles){
    for (tamaño in muestras){
      diffs <- (df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist()) - (df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist())
      matriz[nrow(matriz) + 1,] <- c(as.numeric(nivel*100), 
                                     as.numeric(tamaño), 
                                     wilcox.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist(),
                                                 df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist(),
                                                 paired = T)$p.value,
                                     (sum(diffs > 0) + 0.5*sum(diffs == 0)) / length(diffs),
                                     df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist() |> median(),
                                     df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist() |> median(),
                                     ifelse(length(unique(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist() -
                                                            df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist()))==1,
                                            NA,
                                            shapiro.test(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist()-
                                                           df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist())$p.value),
                                     median(df |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist()-
                                              df2 |>  filter(Ruido == as.numeric(nivel)*100, Tamaño == as.numeric(tamaño)) |> select(variables[i]) |>  unlist())
      )
    }
  }
  
  table(matriz$ShapiroWilk.dif < 0.01, useNA = "ifany")
  
  matriz <- matriz |> mutate(Diferencia.Wilcoxon = ifelse(Wilcoxon.pvalue <= 0.05, T, F), 
                             ShapiroWilk.dif = ifelse(is.na(ShapiroWilk.dif), 0, ShapiroWilk.dif),
                             VariableX = etiquetasv[i], VariableY = "Entrenamiento")
  
  
  matriz$Wilcoxon.pvalue.adj <- p.adjust(matriz$Wilcoxon.pvalue, method = "BH") 
  matriz$Diferencia.Wilcoxon.adj = ifelse(matriz$Wilcoxon.pvalue.adj <= 0.05, T, F)
  
  comparaciones <- rbind(comparaciones, matriz)
}

comparaciones$VariableX <- factor(comparaciones$VariableX, levels = c("Mayor precisión", "Mayor AUC", "Menor # de nodos"))

comparaciones <- comparaciones |> mutate(Resultado = ifelse(Mediana.dif > 0, "Windowing+J48", "J48"),
                                         Resultado = ifelse(Mediana.dif == 0, ifelse(Wilcoxon.PS > 0.5, "Windowing+J48", "J48"), Resultado),
                                         Resultado = ifelse(Diferencia.Wilcoxon.adj == F,"Sin diferencias", Resultado),
                                         Resultado = ifelse(is.na(Diferencia.Wilcoxon.adj),"Sin diferencias", Resultado),
                                         Resultado = ifelse(VariableX == "Menor # de nodos", 
                                                            ifelse(Resultado == "J48", "Windowing+J48", 
                                                                   ifelse(Resultado == "Windowing+J48", "J48", "Sin diferencias")), Resultado),
                                         Wilcoxon.PS = ifelse(VariableX == "Menor # de nodos", 
                                                          1-Wilcoxon.PS, Wilcoxon.PS))

comparaciones <- comparaciones |> mutate(Wilcoxon.PS = ifelse(is.na(Wilcoxon.pvalue.adj), 
                                                              "-", sprintf(Wilcoxon.PS, fmt = "%0.2f")),
                                         Wilcoxon.PS = ifelse(Diferencia.Wilcoxon.adj == F & Wilcoxon.PS != "-", 
                                                              "-", Wilcoxon.PS))

comparaciones |> filter(Tamaño %in% c(1000, 5000, 10000, 50000, 100000, 500000)) |> 
  mutate(Entrenamiento = Tamaño*0.9) |> 
  ggplot(aes(x = as.factor(Nivel), y = as.factor(Entrenamiento), fill = Resultado, label = Wilcoxon.PS)) + 
  geom_tile(color = "black") + xlab("Nivel de ruido") +
  coord_equal() + theme_bw() + scale_x_discrete(expand=c(0,0))+  scale_y_discrete(expand=c(0,0))+
  scale_fill_manual(values = c("#18529D", "white", "#28AD56")) +
  facet_grid(.~VariableX, switch = "y") + tema + ylab("Tamaño del entrenamiento") + 
  geom_text(family = "GillSansMT", size = 2) + theme(axis.title.y = element_text(angle = 90))

ggsave("Gráficas/E3-MC-MétricasÁrbol.pdf", width = 6, height = 2.7, units = "in")

# Diagramas de caja, diferencias entre WJ48 y J48

df <- read.csv("../ResultadosNCAR/3-Windowing+j48-NCAR.txt")
df$Conjunto <- factor(df$Conjunto, levels = c("qb", "mux11"))
df <- df |> mutate(Entrenamiento = Tamaño*0.9)
names(df) <- paste(names(df), "tec1", sep = ".")

df2 <- read.csv("../ResultadosNCAR/2-j48ConPoda-NCAR.txt")
df2$Conjunto <- factor(df2$Conjunto, levels = c("qb", "mux11"))
df2 <- df2 |> mutate(Entrenamiento = Tamaño*0.9)
names(df2) <- paste(names(df2), "tec2", sep = ".")

a <- cbind(df, df2) |> mutate(DiferenciaPrecision = Precision.tec1-Precision.tec2, Variable = "Precisión") |> 
  select(Ruido.tec1, Conjunto.tec1, Entrenamiento.tec1, Tamaño.tec1, DiferenciaPrecision, Variable)
b <- cbind(df, df2) |> mutate(DiferenciaAUC = AUC.tec1-AUC.tec2, Variable = "AUC-ROC") |> 
  select(Ruido.tec1, Conjunto.tec1, Entrenamiento.tec1, Tamaño.tec1, DiferenciaAUC, Variable)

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
  xlab("Nivel de ruido")  + tema + scale_y_continuous(limits = c(-21, 21),breaks = seq(-100,100,10))+
  scale_x_continuous(limits = c(-5, 45),breaks = seq(0, 40, 10)) +
  scale_color_manual(values = c("#18529D", "gray", "#28AD56"))
ggsave("Gráficas/E3-DC-PrecisiónÁrbol.pdf", width = 6, height = 3.5, units = "in")

h <- d |> filter(Diferencia != 0) |> group_by(Ruido, Entrenamiento, Variable) |> 
  summarise(min = min(Diferencia), mediana = median(Diferencia), max = max(Diferencia), muestras = n()) |> 
  arrange(Variable, Entrenamiento, Ruido)

e <- cbind(df, df2) |> mutate(DiferenciaPrecision = Precision.tec1-Precision.tec2) |> 
  select(Ruido.tec1, Conjunto.tec1, Entrenamiento.tec1, Tamaño.tec1, 
         Precision.tec1, Precision.tec2, DiferenciaPrecision) |> 
  filter(Entrenamiento.tec1 == "4500", Ruido.tec1 == 30) |> 
  mutate(etiqueta.tec1 = Precision.tec1, 
         etiqueta.tec2 = Precision.tec2,
         Precision.tec1 = (((Precision.tec1-80)/(100-80))*(10-(-10)))-10,
         Precision.tec2 = (((Precision.tec2-80)/(100-80))*(10-(-10)))-10, ,
         DiferenciaPrecision2 = ifelse(DiferenciaPrecision == 0, NA, DiferenciaPrecision))|> 
  arrange(desc(DiferenciaPrecision)) |> mutate(id = 1:200) |>  
  melt(id.vars = c("id", "Ruido.tec1", "Conjunto.tec1", "Entrenamiento.tec1", "Tamaño.tec1")) 

ggplot() +
  geom_linerange(aes(x = factor(c("Precision.tec1","Precision.tec2","DiferenciaPrecision"), 
                                levels = c("Precision.tec1","Precision.tec2","DiferenciaPrecision","DiferenciaPrecision2")), 
                     ymin = -10, ymax = 10)) +
  geom_line(data = e |> filter(variable %in% c("Precision.tec1", "Precision.tec2", "DiferenciaPrecision", "DiferenciaPrecision2")), 
            aes(x = variable, y = value, group = id), color = "#ccccccaa") +
  geom_linerange(aes(y = c(10,5,0,-5,-10), xmin = 0.97, xmax = 1.03)) +
  geom_linerange(aes(y = c(10,5,0,-5,-10), xmin = 1.97, xmax = 2.03)) +
  geom_linerange(aes(y = c(10,5,0,-5,-10), xmin = 2.97, xmax = 3.03)) +
  geom_linerange(aes(y = 0, xmin = 3.06, xmax = 4.23), linetype = 1) +
  geom_linerange(aes(y = c(-6.4,-1.0,1.1,3,7.4,9.6), xmin = 4, xmax = 4.23), linetype = 1) +
  geom_linerange(aes(y = 10.5, xmin = 4.07, xmax = 4.23), linetype = 1) +
  geom_linerange(aes(x = 3.5, ymin = 0, ymax = 9.6), color = "#28AD56") +
  geom_linerange(aes(x = 3.5, ymin = 0, ymax = -6.4), color = "#18529D") +
  geom_point(data = e |> filter(variable == "Precision.tec1"), 
             aes(x = variable, y = value), size = 1, color = "#28AD56") +
  geom_point(data = e |> filter(variable == "Precision.tec2"), 
             aes(x = variable, y = value), size = 1, color = "#18529D") +
  geom_point(data = e |> filter(variable == "DiferenciaPrecision"), 
             aes(x = variable, y = value, color = value), size = 1) +
  geom_boxplot(data = e |> filter(variable %in% c("DiferenciaPrecision"), value != 0), color = "#28AD56",
               aes(x = variable, y = value), position = position_nudge(x = 1), width = 0.25) + 
  geom_text(aes(y = c(10,5,0,-5,-10), x = 0.9, label = c(100,95,90,85,80)), size = 3, family = "GillSansMT")+
  geom_text(aes(y = c(10,5,0,-5,-10), x = 1.9, label = c(100,95,90,85,80)), size = 3, family = "GillSansMT")+
  geom_text(aes(y = c(10,5,0,-5,-10), x = 2.9, label = c(10,5,0,-5,-10)), size = 3, family = "GillSansMT") +
  scale_color_gradient2(low = "#18529D", mid = "#20807A", high = "#28AD56", midpoint = 0) + 
  theme_void() + theme(legend.position = "none", plot.margin = unit(c(0,0,0,0), "cm")) +
  geom_text(aes(x = 1, y = 12.5, label = "Desempeño de\nla técnica 1\n200 observaciones"), 
            family = "GillSansMT", size = 3, lineheight = 0.9) +
  geom_text(aes(x = 2, y = 12.5, label = "Desempeño de\nla técnica 2\n200 observaciones"), 
            family = "GillSansMT", size = 3, lineheight = 0.9) +
  geom_text(aes(x = 3, y = 12.5, 
                label = "Diferencias en el desempeño\ntécnica 1 - técnica 2\n96 obs. distintas de cero"), 
            family = "GillSansMT", size = 3, lineheight = 0.9) +
  geom_text(aes(x = 4, y = 12.5, label = "Diagrama de caja de\ndiferencias no nulas\n"), 
            family = "GillSansMT", size = 3, lineheight = 0.9)+
  geom_text(aes(x = 4, y = 10.5, label = "96"), family = "GillSansMT", size = 3)+
  geom_label(aes(x = 3.5, y = 4.8, label = "65 diferencias\npositivas\nPS = 0.585"), 
             family = "GillSansMT", size = 2.5, color = "#28AD56", lineheight = 1)+
  geom_label(aes(x = 3.5, y = -3.2, label = "31 diferencias\nnegativas\nPS = 0.415"), 
             family = "GillSansMT", size = 2.5, color = "#18529D", lineheight = 1) +
  geom_label(aes(x = 3.5, y = 0, label = "104 diferencias\nnulas"), 
             family = "GillSansMT", size = 2.5, color = "black", lineheight = 1) +
  geom_text(aes(x = 4.25, y = c(-6.4,-1.0,0,1.1,3,7.4,9.6, 10.5), 
                label = c("Mínimo", "1er cuartil", "Origen", "Mediana", 
                          "3er cuartil", "Máximo", "Valor atípico", "Observaciones")), 
            hjust = 0, size = 2.5, family = "GillSansMT") +
  geom_point(aes(x = 5, y = 0), color = "#00000000") +
  scale_x_discrete(expand = c(0.2,0))
ggsave("Gráficas/E3-DC-Ejemplo.pdf", width = 7, height = 4, units = "in")


a <- cbind(df, df2) |> mutate(DiferenciaAUC = Nodos.tec1-Nodos.tec2, Variable = "Nodos") |> 
  select(Ruido.tec1, Conjunto.tec1, Entrenamiento.tec1, Tamaño.tec1, DiferenciaAUC, Variable)
names(a) <- c("Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Diferencia", "Variable")

b <- a |> group_by(Ruido, Tamaño) |> summarise() |> 
  full_join(comparaciones |> filter(VariableX == "Menor # de nodos"), 
            by = c("Ruido" = "Nivel", "Tamaño" = "Tamaño")) |> 
  select(Ruido, Tamaño, Resultado, VariableX) |>
  mutate(VariableX = "Nodos")

b$Resultado <- factor(b$Resultado, levels = c("J48", "Sin diferencias", "Windowing+J48"))

c <- a |> full_join(b, by = c("Ruido"="Ruido", "Tamaño"="Tamaño", "Variable"="VariableX")) |> 
  mutate(Variable = "Diferencia en nodos")

c |> filter (Tamaño %in% c(1000, 5000, 10000, 50000, 100000), Diferencia != 0) |>  
  ggplot(aes(x = Ruido, y = Diferencia, group = Ruido, color = Resultado)) + 
  geom_boxplot(width = 7, linewidth = 0.3, outlier.size = 0.25, na.rm = TRUE) +
  geom_hline(aes(yintercept = 0), color = "black", linewidth = 0.3) +
  geom_text(data = c |> filter (Tamaño %in% c(1000, 5000, 10000, 50000, 100000), Diferencia !=0) |>
              group_by(Ruido, Tamaño, Entrenamiento, Variable) |> summarise(n = n(), max = max(Diferencia)) |> 
              mutate(Variable = factor(Variable, levels = c("Diferencia en nodos"))),
            aes(x = Ruido, y = max + 30, label = n), color = "black", size = 2) +
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas), switch = "y", scales = "free") + 
  xlab("Nivel de ruido")  + tema + scale_y_continuous(limits = c(-250, 250), breaks = seq(-1000,1000,100)) + 
  scale_x_continuous(limits = c(-5, 45),breaks = seq(0, 40, 10)) +
  scale_color_manual(values = c("J48"="#18529D", "Sin diferencias"="gray", "Windowing+J48"="#28AD56"))
  
ggsave("Gráficas/E3-DC-NodosÁrbol.pdf", width = 6, height = 2, units = "in")

# Gráficos de lineas

df <- read.csv("../ResumenesNCAR/3-Resumen-Windowing+j48-NCAR.csv")
df$Conjunto <- factor(df$Conjunto, levels = c("qb", "mux11"))
df <- df |> mutate(Entrenamiento = Tamaño*0.9)

df2 <- read.csv("../ResumenesNCAR/2-Resumen-j48ConPoda-NCAR.csv")
df2$Conjunto <- factor(df2$Conjunto, levels = c("qb", "mux11"))
df2 <- df2 |> mutate(Entrenamiento = Tamaño*0.9)

a <- df |> mutate(Variable = "Precisión", Tecnica = "Windowing+J48") |> 
  select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, Precision.mn,
         Precision.md, Precision.mi, Precision.ma)

c <- df2 |> mutate(Variable = "Precisión", Tecnica = "J48") |> 
  select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, Precision.mn,
         Precision.md, Precision.mi, Precision.ma)

names(a) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")

names(c) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")

#a <- a |> mutate(diferenciasConJ48 = a$Media - c$Media)
#a <- a |> select(Conjunto, Entrenamiento, Ruido, diferenciasConJ48) |> filter (diferenciasConJ48 <0)

b <- df |> mutate(Variable = "AUC-ROC", Tecnica = "Windowing+J48") |> 
  select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, AUC.mn,
         AUC.md, AUC.mi, AUC.ma)

d <- df2 |> mutate(Variable = "AUC-ROC", Tecnica = "J48") |> 
  select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, AUC.mn,
         AUC.md, AUC.mi, AUC.ma)

names(b) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")

names(d) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")

#b <- b |> mutate(diferenciasConJ48 = b$Media - d$Media)
#b <- b |> select(Conjunto, Entrenamiento, Ruido, diferenciasConJ48) |> filter (diferenciasConJ48 == 0)

e <- df |> mutate(Variable = "Nodos", Tecnica ="Windowing+J48") |> 
  select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, Nodos.mn,
         Nodos.md, Nodos.mi, Nodos.ma)

f <- df2 |> mutate(Variable = "Nodos", Tecnica ="J48") |> 
  select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, Nodos.mn, 
         Nodos.md, Nodos.mi, Nodos.ma)

names(e) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")
names(f) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento", 
              "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")

#e <- e |> mutate(diferenciasConJ48 = e$Media - f$Media)
#e <- e |> mutate(Media2 = f$Media) |> select(Conjunto, Entrenamiento, Ruido, Media, Media2, diferenciasConJ48) |>
#  filter (Entrenamiento > 1000, diferenciasConJ48 < 0, Ruido == 0)

rbind(a, b, c, d, e, f) |> filter (Tamaño %in% c(1000, 5000, 10000, 50000, 100000)) |> 
  mutate(Variable = factor(Variable, levels = c("Precisión", "AUC-ROC",  "Nodos")),
         Técnica = factor(Técnica, levels = c("Windowing+J48", "J48"))) |> 
  ggplot(aes(x = Ruido, y = Media, group = interaction(Conjunto, Técnica), color = Conjunto)) +
  geom_point(size = 0.8) + geom_line(aes(linetype = Técnica), linewidth = 0.3, alpha=0.7) + 
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas),
             switch = "y", scales = "free_y") + 
  xlab("Nivel de ruido") + scale_colour_manual(values = c("#18529D", "#28AD56")) + tema
ggsave("Gráficas/E3-GL-MétricasÁrbol.pdf", width = 6, height = 4.5, units = "in")

a <- df |> mutate(Variable = "Tiempo (segundos)") |> 
  select(Variable, Ruido, Conjunto, Entrenamiento, Tamaño, Tiempo.mn,
         Tiempo.md, Tiempo.mi, Tiempo.ma)

names(a) <- c("Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño", 
              "Media", "Mediana", "Mínimo", "Máximo")

a |> filter (Tamaño %in% c(5000, 10000, 50000, 100000)) |>  
  ggplot(aes(x = Ruido, y = Media, group = Conjunto, color = Conjunto)) +
  geom_smooth(aes(ymin = Mínimo, ymax = Máximo, fill = Conjunto),
              alpha = 0.3, linewidth = 0.3, stat = "identity") + 
  geom_errorbar(aes(ymin = Mínimo, ymax = Máximo), width = 1, linewidth = 0.3) + 
  geom_point(size = 0.4) + #scale_y_continuous(limits = c(0, 4))+
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas), switch = "y") + 
  xlab("Nivel de ruido") + scale_colour_manual(values = c("#18529D", "#28AD56")) + 
  scale_fill_manual(values = c("#18529D", "#28AD56")) + tema
ggsave("Gráficas/E3-GL-Tiempo.pdf", width = 6, height = 2, units = "in")

a <- df |> mutate(Variable = "Iteraciones") |> 
  select(Variable, Ruido, Conjunto, Entrenamiento, Tamaño, Iteraciones.mn, 
         Iteraciones.md, Iteraciones.mi, Iteraciones.ma)

names(a) <- c("Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño",
              "Media", "Mediana", "Mínimo", "Máximo")

a |> filter (Tamaño %in% c(1000, 5000, 10000, 50000, 100000)) |> 
  mutate(Variable = factor(Variable, levels = c("Iteraciones"))) |> 
  ggplot(aes(x = Ruido, y = Media, group = Conjunto, color = Conjunto)) +
  geom_smooth(aes(ymin = Mínimo, ymax = Máximo, fill = Conjunto),
              alpha = 0.3, linewidth = 0.3, stat = "identity") + geom_point(size = 0.4) +  
  geom_errorbar(aes(ymin = Mínimo, ymax = Máximo), width = 1, linewidth = 0.3) + 
  geom_point(size = 0.4) + ylim(c(0,35)) +
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas), switch = "y") + 
  xlab("Nivel de ruido") + scale_colour_manual(values = c("#18529D", "#28AD56")) + 
  scale_fill_manual(values = c("#18529D", "#28AD56")) + tema
ggsave("Gráficas/E3-GL-Iteraciones.pdf", width = 6, height = 2, units = "in")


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
              alpha = 0.3, linewidth = 0.3, stat = "identity") + 
  geom_errorbar(aes(ymin = Mínimo, ymax = Máximo), width = 1, linewidth = 0.3) + 
  geom_point(size = 0.4) + xlab("Nivel de ruido") + 
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas),
             switch = "y", scales = "free_y") + 
  scale_colour_manual(values = c("#18529D", "#28AD56")) + 
  scale_fill_manual(values = c("#18529D", "#28AD56")) + tema
ggsave("Gráficas/E3-GL-PropiedadesVentanas.pdf", width = 6, height = 3.2, units = "in")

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
  geom_point(size = 0.4) + xlab("Nivel de ruido") + 
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas), switch = "y") + 
  scale_colour_manual(values = c("#18529D", "#28AD56")) + 
  scale_fill_manual(values = c("#18529D", "#28AD56")) + tema
ggsave("Gráficas/E3-GL-FiltradoVentanas.pdf", width = 6, height = 3.2, units = "in")

a <- df |> mutate(Variable = "% inconsistencias") |> 
  select(Variable, Ruido, Conjunto, Entrenamiento, Tamaño, Inconsistencias.mn, 
         Inconsistencias.md, Inconsistencias.mi, Inconsistencias.ma)

b <- df |> mutate(Variable = "Métrica F4") |> 
  select(Variable, Ruido, Conjunto, Entrenamiento, Tamaño, F4.mn, F4.md, F4.mi, F4.ma)

names(a) <- c("Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño", 
              "Media", "Mediana", "Mínimo", "Máximo")
names(b) <- c("Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño", 
              "Media", "Mediana", "Mínimo", "Máximo")

  
  rbind(a, b) |> filter (Tamaño %in% c(1000, 5000, 10000, 50000, 100000)) |> 
  mutate(Variable = factor(Variable, levels = c("Métrica F4", "% inconsistencias"))) |> 
  ggplot(aes(x = Ruido, y = Media, group = Conjunto, color = Conjunto)) +
  geom_smooth(aes(ymin = Mínimo, ymax = Máximo, fill = Conjunto),
              alpha = 0.3, linewidth = 0.3, stat = "identity") + 
  geom_errorbar(aes(ymin = Mínimo, ymax = Máximo), width = 1, linewidth = 0.3) + 
  geom_point(size = 0.4) + xlab("Nivel de ruido") + 
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas),
             switch = "y", scales = "free_y") + 
  scale_colour_manual(values = c("#18529D", "#28AD56")) + 
  scale_fill_manual(values = c("#18529D", "#28AD56")) + tema
ggsave("Gráficas/E3-GL-ComplejidadVentanas.pdf", width = 6, height = 3.2, units = "in")




