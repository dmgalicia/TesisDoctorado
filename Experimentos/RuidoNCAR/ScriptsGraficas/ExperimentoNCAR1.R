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

df <- read.csv("../ResumenesNCAR/1-Resumen-Metricas-NCAR.csv")

df$Conjunto <- factor(df$Conjunto, levels = c("qb", "mux11"))
df <- df |> mutate(Entrenamiento = Tamaño*0.9)
etiquetas <- c('900'   = 'Entrenamiento: 900', '4500'  = 'Entrenamiento: 4.5K', 
               '9000'  = 'Entrenamiento: 9K',  '45000' = 'Entrenamiento: 45K',  
               '90000' = 'Entrenamiento: 90K', '450000' = 'Entrenamiento: 450K')

a <- df |> mutate(Variable = "Métrica F4") |> 
  select(Variable, Ruido, Conjunto, Entrenamiento, Tamaño, F4.mn, F4.md, F4.mi, F4.ma)

b <- df |> mutate(Variable = "% de inconsistencias") |> 
  select(Variable, Ruido, Conjunto, Entrenamiento, Tamaño, Inconsistencias.mn, 
         Inconsistencias.md, Inconsistencias.mi, Inconsistencias.ma)

names(a) <- c("Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño",
              "Media", "Mediana", "Mínimo", "Máximo")
names(b) <- c("Variable", "Ruido", "Conjunto", "Entrenamiento", "Tamaño",
              "Media", "Mediana", "Mínimo", "Máximo")

tema <- theme_bw() +  
  theme(legend.position = "top",legend.margin=margin(0,0,0,0), legend.box.margin=margin(-10,-10,-10,-10),
        panel.grid.minor = element_blank(), panel.grid.major = element_line(linewidth = 0.35),
        axis.title.y = element_blank(), axis.title = element_text(family = "GillSansMT"), 
        axis.text = element_text(family = "GillSansMT"), strip.text = element_text(family = "GillSansMT"),
        strip.placement = "outside", strip.background = element_rect(fill = "#F3F3F3"),
        legend.text = element_text(family = "GillSansMT"), legend.title =element_text(family = "GillSansMT"),
        plot.margin = unit(c(0.3,0,0,0), "cm")) 

rbind(a, b) |> filter (Tamaño %in% c(1000, 5000, 10000, 50000, 100000)) |> 
  mutate(Variable = factor(Variable, levels = c("% de inconsistencias", "Métrica F4"))) |> 
  ggplot(aes(x = Ruido, y = Media, group = Conjunto, color = Conjunto)) + 
  geom_smooth(aes(ymin = Mínimo, ymax = Máximo, fill = Conjunto),
              alpha = 0.3, linewidth = 0.3, stat = "identity") + geom_point(size = 0.4) + 
  geom_errorbar(aes(ymin = Mínimo, ymax = Máximo), width = 1, linewidth = 0.3) + 
  facet_grid(Variable~Entrenamiento,labeller = labeller(Entrenamiento = etiquetas), switch = "y") + 
  xlab("Nivel de ruido") + scale_colour_manual(values = c("#18529D", "#28AD56")) +
  scale_fill_manual(values = c("#18529D", "#28AD56")) + tema

ggsave("Gráficas/E1-GL-MétricasComplejidad.pdf", width = 6, height = 3.5, units = "in")
