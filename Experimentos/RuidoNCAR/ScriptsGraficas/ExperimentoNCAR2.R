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

df <- read.csv("../ResumenesNCAR/2-Resumen-j48ConPoda-NCAR.csv")

df$Conjunto <- factor(df$Conjunto, levels = c("qb", "mux11"))
df <- df |> mutate(Entrenamiento = Tamaño*0.9)
etiquetas <- c('900'   = 'Entrenamiento: 900', '4500'  = 'Entrenamiento: 4.5K', 
               '9000'  = 'Entrenamiento: 9K',  '45000' = 'Entrenamiento: 45K',  
               '90000' = 'Entrenamiento: 90K', '450000' = 'Entrenamiento: 450K')

tema <- theme_bw() +  
  theme(legend.position = "top",legend.margin=margin(0,0,0,0), legend.box.margin=margin(-10,-10,-10,-10),
        panel.grid.minor = element_blank(), panel.grid.major = element_line(linewidth = 0.35),
        axis.title.y = element_blank(), axis.title = element_text(family = "GillSansMT"), 
        axis.text = element_text(family = "GillSansMT"), strip.text = element_text(family = "GillSansMT"),
        strip.placement = "outside", strip.background = element_rect(fill = "#F3F3F3"),
        legend.text = element_text(family = "GillSansMT"), legend.title =element_text(family = "GillSansMT"),
        plot.margin = unit(c(0.3,0,0,0), "cm")) 

a <- df |> mutate(Variable = "Precisión", Tecnica = "j48") |> 
  select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, Precision.mn,
         Precision.md, Precision.mi, Precision.ma)

b <- df |> mutate(Variable = "AUC-ROC", Tecnica = "j48") |> 
  select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, AUC.mn, 
         AUC.md, AUC.mi, AUC.ma)

c <- df |> mutate(Variable = "# de nodos", Tecnica ="j48") |> 
  select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, Nodos.mn, 
         Nodos.md, Nodos.mi, Nodos.ma)

names(a) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño",
              "Media", "Mediana", "Mínimo", "Máximo")
names(b) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño",
              "Media", "Mediana", "Mínimo", "Máximo")
names(c) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño",
              "Media", "Mediana", "Mínimo", "Máximo")

rbind(a, b, c) |> filter (Tamaño %in% c(1000, 5000, 10000, 50000, 100000)) |> 
  mutate(Variable = factor(Variable, levels = c("Precisión", "AUC-ROC", "# de nodos"))) |> 
  ggplot(aes(x = Ruido, y = Media, group = Conjunto, color = Conjunto)) +
  geom_smooth(aes(ymin = Mínimo, ymax = Máximo, fill = Conjunto), alpha = 0.3, linewidth = 0.3, stat = "identity") +
  geom_errorbar(aes(ymin = Mínimo, ymax = Máximo), width = 1, linewidth = 0.3) + 
  geom_point(size = 0.4) + geom_point(aes(x = 0, y = 0), color = "#00000000") +
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas), switch = "y", scales = "free_y") + 
  xlab("Nivel de ruido") + scale_colour_manual(values = c("#18529D", "#28AD56")) +
  scale_fill_manual(values = c("#18529D", "#28AD56")) + tema 
ggsave("Gráficas/E2-GL-MétricasÁrbol.pdf", width = 6, height = 4.5, units = "in")

#Gráfica de tiempo (NO RELEVANTE, comportamiento estable respecto al nivel de ruido), usar tabla.

a <- df |> mutate(Variable = "Tiempo (segundos)", Tecnica = "j48") |> 
  select(Tecnica, Variable, Ruido, Conjunto, Entrenamiento, Tamaño, Tiempo.mn, Tiempo.md, Tiempo.mi, Tiempo.ma)

names(a) <- c("Técnica", "Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño", "Media", "Mediana", "Mínimo", "Máximo")

a |> filter (Tamaño %in% c(1000,5000, 10000, 50000, 100000, 500000)) |>  
  mutate(Variable = factor(Variable, levels = c("Tiempo (segundos)"))) |> 
  ggplot(aes(x = Ruido, y = Media, group = Conjunto, color = Conjunto)) +
  geom_smooth(aes(ymin = Mínimo, ymax = Máximo, fill = Conjunto), alpha = 0.3, linewidth = 0.3, stat = "identity") +
  geom_errorbar(aes(ymin = Mínimo, ymax = Máximo), width = 1, linewidth = 0.3) + 
  geom_point(size = 0.4) + geom_point(aes(x = 0, y = 0), color = "#00000000") +
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas), switch = "y", scales = "free_y") + 
  xlab("Nivel de ruido") + scale_colour_manual(values = c("#18529D", "#28AD56")) +
  scale_fill_manual(values = c("#18529D", "#28AD56")) + tema 

library(reshape2)

df <- read.csv("../ResultadosNCAR/2-j48ConPoda-NCAR.txt")

df2 <- df |> select(Ruido, Tamaño, Tiempo) |> 
  filter(Tamaño %in% c(1000,5000, 10000, 50000, 100000, 500000)) |> 
  group_by(Tamaño, Ruido) |> 
  summarise(Promedio = paste(sprintf(mean(Tiempo), fmt = "%0.2f"), "±",
                             sprintf(sd(Tiempo), fmt = "%0.2f"))) |> 
  dcast(Tamaño~Ruido)

write.csv(df2, "tablaTiempo.csv")

