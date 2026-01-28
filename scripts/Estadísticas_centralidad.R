#Este script calcula y visualiza índices de centralidad de parches de hábitat
#para evaluar la conectividad del paisaje desde una perspectiva de ecología del
#paisaje. Utiliza Makurhini para estimar métricas de red (Strength y BWC) a
#partir de distancias entre centroides de parches, bajo un umbral de dispersión
#definido, y luego clasifica estos valores mediante cuantiles y Jenks para
#resaltar patrones espaciales. Finalmente, genera mapas temáticos que
#identifican parches clave para el flujo ecológico y la priorización en
#conservación y restauración del paisaje.


#Cálculo de Índices de centralidad

#Instalación del paquete Makurhini:

#install_github("connectscape/Makurhini", dependencies = TRUE, upgrade = "never")

#Librerías
library(Makurhini)
library(ggplot2)
library(sf)
library(RColorBrewer)
library(devtools)
library(remotes)
library(ggthemes)


#Cargar insumos espaciales: Nodos de hábitat y paisaje
habitat_nodes <- read_sf("Clase_insumos/habitat_nodes.shp")
#plot(habitat_nodes)
#nrow(habitat_nodes)
paisaje <- read_sf("Clase_insumos/paisaje.shp")
#plot(paisaje)



ggplot() +  
  geom_sf(data = paisaje, aes(color = "Study area"), fill = NA, color = "black") +
  geom_sf(data = habitat_nodes, aes(color = "Parches"), fill = "forestgreen", linewidth = 0.5) +
  scale_color_manual(name = "", values = "black")+
  theme_minimal() +
  theme(axis.title.x = element_blank(),
        axis.title.y = element_blank())

#Función MK_RMCentrality para calcular índices de centralidad


centrality_test <- MK_RMCentrality(nodes = habitat_nodes,
                                   distance = list(type = "centroid"),
                                   distance_thresholds = 10000,
                                   probability = 0.5,
                                   write = NULL)
centrality_test

library(classInt)
library(dplyr)


# Calcular los intervalos de Jenks para strength
breaks <- classInt::classIntervals(centrality_test$strength, n = 9, style = "quantile")

# Crear una nueva variable categórica con los intervalos
centrality_test <- centrality_test %>%
  mutate(strength_q = cut(strength,
                          breaks = breaks$brks,
                          include.lowest = TRUE,
                          dig.lab = 5))  

# Graficar en ggplot2 usando las clases Jenks
ggplot() +  
  geom_sf(data = paisaje, fill = NA, color = "black") +
  geom_sf(data = centrality_test, aes(fill = strength_q), color = "black", size = 0.1) +
  scale_fill_brewer(palette = "RdYlGn", direction = 1, name = "Fuerza (Jenks)") +
  theme_minimal() +
  labs(
    title = "Centralidad a nivel de parche (Strength)",
    fill = "Strength\n(Jenks)"
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5) 
  ) + theme_bw()

ggsave("images/centralidad_parche.png" , plot=get_last_plot())
#BWC


breaks <- classInt::classIntervals(centrality_test$BWC, n = 9, style = "jenks")
centrality_test <- centrality_test %>%
  mutate(BWC_jenks = cut(BWC,
                         breaks = breaks$brks,
                         include.lowest = TRUE,
                         dig.lab = 5))
ggplot() +  
  geom_sf(data = paisaje, fill = NA, color = "black") +
  geom_sf(data = centrality_test, aes(fill = BWC_jenks), color = "black", size = 0.1) +
  scale_fill_brewer(palette = "RdYlGn", direction = 1, name = "BWC (Jenks)") +
  theme_minimal() +
  labs(
    title = "Centralidad a nivel de parche (BWC)",
    fill = "BWC\n(Jenks)"
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  ) + theme_bw()

ggsave("images/centralidad_parche_BWC.png" , plot=get_last_plot())



