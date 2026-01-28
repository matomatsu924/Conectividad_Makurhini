#Cargar librerias
library(Makurhini)
library(sf)
library(tidyverse)
library(RColorBrewer)
library(classInt)
library(ggthemes)

#Cargar archivos shp de nodos de hábitat y paisaje
habitat_nodes <- read_sf("Datos2/Parches.shp")
paisaje <-  read_sf("Datos2/Paisaje.shp")

#Estimación del área del paisaje de estudo y Cálculo de índices de fragmentación
#(edge_distance = 600)

area_paisaje <- st_area(paisaje) 
area_paisaje <- unit_convert(area_paisaje, "m2", "ha") 
Fragmentacion <- MK_Fragmentation(nodes = habitat_nodes, 
                                  edge_distance = 600,
                                  min_node_area = 100,
                                  landscape_area = area_paisaje,
                                  area_unit = "ha",
                                  perimeter_unit = "km",
                                  plot = FALSE)

#Estadísticos a nivel de parche

Fragmentacion$`Patch statistics shapefile`


#####################################################################
#Índices a nivel de parche

#% de área núcleo

#La mayoría de los parches en el área de estudio tienen un bajo porcentaje
#de área núcleo (colores rojos y amarillos) es decir que tienen una alta
#proporción de efecto borde, lo que se traduce en mayor influencia de
#radiación, calor, impacto de ventiscas entre otras perturbaciones.
#Sólo unos pocos parches al norte del área de estudio presentan un alto %
#de área núcleo (verde). 

#A nivel ecológico esto se traduce en reducción de hábitat
#efectivo de especies, limitación de movimiento de especies
#y mayor vulnerabilidad a extinciones locales y alteraciones
#a procesos ecológicos como polinización, dispersión de semillas
#y demás.

ggplot() +  
  geom_sf(data = paisaje, aes(color = "Study area"), fill = NA, color = "black") +
  geom_sf(data = Fragmentacion$`Patch statistics shapefile`, aes(fill = CAPercent), color = "black", size = 0.1) +
  scale_fill_distiller(
    palette = "RdYlGn",
    direction = 1, 
    name = "% Área Núcleo"
  ) +
  theme_minimal() +
  labs(
    title = "Fragmentación a nivel de parche",
    fill = "% Área Núcleo"
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  ) + theme_bw()

ggsave("images/fragmentacion_parce.png", plot= get_last_plot())

#Índice de forma

#Los valores altos del índice de forma (color magenta) indican
#formas irregulares, es decir alta relación perímetro-área.
#Los valores bajos representan parches más compactos, es decir
#con formás más circulares o cuadradas con menor borde relativo.

#En áreas con mayor índice de forma implica mayor vulnerabilidad
#a disturbios, entrada de especies exóticas, menor movimiento
#de especies dentro del parche.

ggplot() +  
  geom_sf(data = paisaje, aes(color = "Study area"), fill = NA, color = "black") +
  geom_sf(data = Fragmentacion$`Patch statistics shapefile`, aes(fill = ShapeIndex), color = "black", size = 0.1) +
  scale_fill_distiller(
    palette = "PiYG",
    direction = -1, 
    name = "Shape Index"
  ) +
  theme_minimal() +
  labs(
    title = "Fragmentación a nivel de parche",
    fill = "Shape Index"
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  ) + theme_bw()

ggsave("images/indice_forma_2.png", plot=get_last_plot())

################################################################################
#Índices de centralidad

#Los parches en verde oscuro (valores BWC altos) 
#tienen la mayor centralidad, lo que significa que son nodos clave para
#mantener la conectividad del paisaje.

#Se concentran en el centro-sur y suroccidente del área de estudio,
#formando un posible corredor o núcleo de conectividad ecológica.
#En cambio, los parches en rojo (BWC bajo) están en la periferia
#(norte y oriente), y tienen menor rol como conectores, posiblemente aislados
#o marginales dentro de la red.

#Los parches con alto BWC deben ser priorizados para conservación, puesto que son
#fundamentales dentro de la red ecológica, es decir, son clave
#por su rol en el movimiento de fauna, dispersión de semillas y flujo
#genético.

centrality_test <- MK_RMCentrality(nodes = habitat_nodes,
                                   distance = list(type = "centroid"),
                                   distance_thresholds = 10000,
                                   probability = 0.5,
                                   write = NULL)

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
  )

ggsave("images/centralidad_parche_2.png", plot=get_last_plot())
#Membresía por Random Walk

#La agrupación por módulos o comunidades
#funcionales en el paisaje permite identificar
#los parches cercanos a las fronteras entre clusters que son claves
#para interconectar módulos. En este mapa, en la zona central
#convergen tres módulos, por lo tanto son críticos como puentes
#entre metapolbaciones o metacomunidades.


ggplot() +  
  geom_sf(data = paisaje, fill = NA, color = "black") +
  geom_sf(data = centrality_test, aes(fill = as.factor(memb.rw)), color = "black", size = 0.1) +
  scale_fill_brewer(
    palette = "Set3",
    name = "Membership RW"
  ) +
  theme_minimal() +
  labs(
    title = "Agrupación de parches (Random walks)",
    fill = "Membership RW"
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  ) + theme_bw()

ggsave("images/agrupacion_parches.png", plot=get_last_plot())


