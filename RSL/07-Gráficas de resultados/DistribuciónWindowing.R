library(dplyr)
library(ggplot2)
library(sysfonts)
library(ggsankey)
library(showtext)
library(rstudioapi)
setwd(dirname(getActiveDocumentContext()$path))  

font_add("GillSansMT", regular = "GIL_____.TTF")

showtext_auto() 

df <- read.csv("SeleccionFinal-RSL-83-20.csv") 

names(df) <- c("title", "link", "authors", "venue", "source", "year", "CE-01", "CI-01", 
               "CE-02", "CI-02", "CE-03", "CI-03", "Selección")

df3 <- df |> filter(`CE-03` == "Relación con Quinlan") |> 
  mutate(`CI-03` = factor(`CI-03`, levels = c("Menciones simples","Resultados relevantes"))) 

escala1 <- c("gray70", "#18529D", "#28AD56")
escala2 <-  c("#d9d9d9", "#8ba8ce", "#93d6aa")

(df3 |> group_by(`CI-03`, year) |> summarise(count = n(), .groups = "keep") |> 
    ggplot(aes(x = year, y = count, color = `CI-03`, fill = `CI-03`)) + 
    geom_col(width = 0.7) + theme_bw() + 
    scale_x_continuous(limits = c(1984,2021), expand = c(0,0), breaks = seq(1985, 2020, 5)) +
    scale_y_continuous(limits = c(0,12), expand = c(0.05,0.05), breaks = seq(0, 12, 2)) +
    ylab("Número de estudios") + xlab("Año de publicación") +
    theme(legend.position = "top", text = element_text(family = "GillSansMT"), 
          legend.title = element_blank(), legend.margin = margin(c(0,0,0,0)), 
          panel.grid.minor = element_blank()) + 
    scale_fill_manual(values = escala1) + scale_color_manual(values = escala1)) + 
  annotation_custom( #donut
    grob = (df3 |> group_by(`CI-03`) |> summarise(count = n()) |> 
              ggplot(aes(x = 2, y = count, fill = `CI-03`, color = `CI-03`, 
                         label = paste0(sprintf("%0.1f", count*100/sum(count)),"%") )) + 
              geom_bar(stat = "identity", width = 1) +
              geom_text(position = position_stack(vjust = 0.5), color = c("black", "white"), 
                        size = 2.5, family = "GillSansMT") + 
              coord_polar(theta = "y", direction = -1) + theme_void() + xlim(0, 2.5) +
              theme(legend.position = "none") + scale_fill_manual(values = escala1) + 
              scale_color_manual(values = escala1)) |> 
      ggplotGrob(),  ymin = 3, ymax = 12.5, xmin = 2006, xmax = 2021)
ggsave("distribuciónEstudiosFiltrados.pdf", width = 6.5, height = 3.5)
