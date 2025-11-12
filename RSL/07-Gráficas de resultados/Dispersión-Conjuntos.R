setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
library(sysfonts)
library(ggrepel)
library(ggplot2)
library(dplyr)
library(reshape2)
library(showtext)

# Carga de fuente
font_add("GillSansMT", regular = "GIL_____.TTF")
showtext_auto() 

df <- read.csv("Conjuntos.csv")


df <- df |> group_by(Nombre, Ejemplos, Clases, Atributos, Categoricos, 
                     Numéricos, Faltantes, Ruido, Generados, Clasificacion) |> 
  summarise(ID = list(ID), Conteo = n()) |> 
  mutate(Ejemplos = as.numeric(Ejemplos), 
         Atributos = as.numeric(Atributos),
         Clase = ifelse(Clases == "2", "Binaria", "Multiclase"),
         Faltantes = factor(Faltantes, levels = c("Sí", "Desconocido", "No")),
         Ruido = factor(Ruido, levels = c("Sí", "Desconocido", "No")))

df[146,1] <- "Space shuttle"

df |> filter(Faltantes != "Desconocido") |>  
  ggplot(aes(x = Atributos, y = Ejemplos)) + 
  geom_point(aes(color = Ruido, shape = Faltantes), size = 1) + 
  coord_trans(x = "log10", y = "log10") + 
  geom_text_repel(data = df[c(57,61,78,80,81,90,103,105,113,114,119,148)-4,],
                  aes(label = Nombre), box.padding = 1, size = 2.5, 
                  max.overlaps = 10, max.time = 5, family = "GillSansMT")+
  scale_x_continuous(name = "Número de atributos (log10)", 
                     limits = c(10^0, 10^6.05), 
                     breaks = c(10^0, 10^1, 10^2, 10^3, 10^4, 10^5, 10^6, 10^7)) +
  scale_y_continuous(name = "Número de ejemplos (log10)", 
                     limits = c(10^0, 10^7), 
                     breaks = c(10^0, 10^1, 10^2, 10^3, 10^4, 10^5, 10^6, 10^7)) +
  theme_bw() + theme(panel.grid.minor = element_blank(),
                     panel.grid.major = element_line(color = "#f2f2f2"),
                     axis.title = element_text(family = "GillSansMT"),
                     ) +
  scale_shape_manual(name = "Datos faltantes", values = c(3, 1)) +
  scale_color_manual(values = c("#18529D", "#808080", "#28AD56"))
ggsave("dispersiónConjuntos.pdf", width = 7, height = 3.5)

otros <- c("Otros-vuelos", "Otros-Carros", "Otros", "Other", "Desconocido")
df2 <- df |> mutate(Clasificacion = ifelse(Clasificacion %in% otros, 
                                   "Otros", Clasificacion)) |> 
  group_by(Clasificacion, Generados) |> 
  summarise(Conteo = n()) 

df2 |> group_by(Clasificacion) |> 
  mutate(Conteo2 = sum(Conteo)) |>  ungroup() |> 
  mutate(Generados = factor(ifelse(Generados == "Sí", "Sintético",
                                      ifelse(Generados == "No", "Real", 
                                             "Desconocido")), 
                            levels = c("Real", "Sintético", "Desconocido"))) |> 
  ggplot(aes(x = Conteo, y = reorder(Clasificacion, -Conteo2))) +
  geom_col(aes(fill = Generados)) + theme_bw() + 
  geom_text(aes(x = Conteo2, label = Conteo2), family = "GillSansMT",
            nudge_x = 3, size = 3.5) + xlim(c(0,100)) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major = element_line(color = "#f2f2f2"),
        axis.title = element_text(family = "GillSansMT", size = 10),
        axis.text = element_text(family = "GillSansMT", size = 10),
        legend.text = element_text(family = "GillSansMT", size = 10)) +
  scale_fill_manual(values = c("#18529D", "#28AD56", "gray70")) +
  labs(fill = "Origen") + ylab("") + xlab("Número de conjuntos de datos")
ggsave("distribuciónCategoríaDatos.pdf", width = 7, height = 3.5)

fs <- c("Desconocido\n(80.25%)","Desconocido\n(1.91%)","Desconocido\n(1.27%)","Desconocido\n(0.64%)",
        "Mixtos\n(31.85%)","Continuos\n(43.31%)","Categóricos\n(24.84%)","No\n(70.70%)",
        "No\n(14.01%)","Sí\n(27.39%)","Sí\n(5.73%)","Sintéticos\n(11.46%)","Reales\n(87.90%)",
        "Multiclase\n(46.50%)","Binaria\n(52.23%)") 

label2 <- c("Multiclase\n(46.50%)","Desc.\n(1.27%)","Binaria\n(52.23%)",
            "Mixtos\n(31.85%)","Continuos\n(43.31%)","Categóricos\n(24.84%)",
            "Sintéticos\n(11.46%)","Reales\n(87.90%)","Desc.\n(0.64%)",
            "Sí\n(27.39%)","No\n(70.70%)","Desc.\n(1.91%)",
            "Sí\n(5.7%)","No\n(14.01%)","Desconocido\n(80.25%)") |> rev()

df3 <- df |> mutate(Tatributos = ifelse(Categoricos == "0", "Continuos",
                                 ifelse(Numéricos == "0", "Categóricos", 
                                        "Mixtos")),
             Nclases = ifelse(Clases == "2", "Binaria", 
                              ifelse(Clases != "Desconocido", "Multiclase", "Desconocido")),
             Nclases = factor(Nclases, levels = c("Binaria", "Multiclase", "Desconocido")),
             Faltantes = factor(Faltantes, levels = c("Sí","No","Desconocido")),
             Ruido = factor(Ruido, levels = c("Sí","No","Desconocido")),
             Generados = factor(Generados, levels = c("Sí","No","Desconocido")),
             Generados2 = plyr::revalue(Generados, c("Sí" = "Sintéticos",
                                              "No" = "Reales",
                                              "Desconocido" = "Desconocido")),
             Generados = NULL, Generados = Generados2, Generados2 = NULL) |>
  as.data.frame() |> select(Nombre, Tatributos, Nclases, Faltantes, Ruido, Generados) |> 
  melt(id.vars = c("Nombre")) |> 
  mutate(variable = ifelse(variable == "Tatributos", "Tipos de atributos",
                           ifelse(variable == "Nclases", "Número de clases", 
                                  ifelse(variable == "Faltantes", "Datos faltantes", 
                                         ifelse(variable == "Ruido", "Ruido", "Origen")))),
         variable2 = factor(variable, levels = c("Número de clases", "Tipos de atributos", "Origen", 
                                                "Datos faltantes", "Ruido") |>  rev()),
         ) |>  as.data.frame() |> 
  group_by(variable2, value)  |> 
  summarise(Conteo = n()) |> 
  mutate(value = factor(value, 
                        levels = c("Binaria", "Multiclase",
                                   "Categóricos", "Continuos", "Mixtos",
                                   "Sí", "No","Sintéticos", "Reales", "Desconocido") |> rev()),
         label = paste(value, "\n(", sprintf("%0.2f", (Conteo/157)*100), "%)", sep = ""),
         label = factor(label, levels = fs |> rev())) |> as.data.frame()


 
df3 |>  ggplot(aes(x = Conteo, y = variable2, fill = value, label = label2)) + 
  geom_col() + geom_text(position = position_stack(vjust = 0.5), size = 3.5, 
                         color = c("black", "black", "white", "black", "black", "white",
                                   "black", "black", "white", "white", "black", "black",
                                   "white", "black", "black"), family = "GillSansMT") +
  theme_bw() + theme(legend.position = "none", axis.title = element_blank(),
                     axis.text = element_text(family = "GillSansMT", size = 10),
                     axis.text.x = element_blank(), 
                     axis.ticks.x = element_blank()) +
  scale_fill_manual(values = c("gray70","#28AD56","#18529D","#28AD56",
                      "#18529D","gray70", "#28AD56","#18529D","#28AD56","#18529D")) +
  scale_x_continuous(expand = c(0.05, 0.05))
ggsave("distribuciónCaracterísticasConjuntos.pdf", width = 7, height = 3.5)
