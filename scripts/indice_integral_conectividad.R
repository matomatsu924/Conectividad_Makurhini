################################################################################
#Índice integral de conectividad
################################################################################
library(tidyverse)
library(sf)
library(Makurhini)
library(RColorBrewer)
library(ggthemes)

habitat_nodes <- read_sf("Clase_insumos/habitat_nodes.shp")
#plot(habitat_nodes)
#nrow(habitat_nodes)
paisaje <- read_sf("Clase_insumos/paisaje.shp")
#plot(paisaje)


################################################################################
#5.3 IIC
#5.4 Ejemplo 1. Distancia euclidiana
#Sin usar LA
#sin usar attribute
#10 km de mediana de dispersión
#Unidad de área en ha
#Solo índice para todo el paisaje

IIC <- MK_dPCIIC(nodes = habitat_nodes,
                 attribute = NULL,
                 area_unit = "ha",
                 distance = list(type = "centroid"),
                 LA = NULL,
                 onlyoverall = TRUE,
                 metric = "IIC",
                 distance_thresholds = 10000,
                 intern = TRUE) #10 km

IIC

################################################################################
#5.5 Ejemplo 2. Distancia euclidiana
#sin usar attribute
#10 km de mediana de dispersión
#Unidad de área en ha
#Solo índice para todo el paisaje

area_paisaje <- st_area(paisaje) 
area_paisaje <- unit_convert(area_paisaje, "m2", "ha") 

#Se puede  mediante distancia por centroide
#o por distancia de borde

#En este caso, centroide:

IIC <- MK_dPCIIC(nodes = habitat_nodes,
                 attribute = NULL,
                 area_unit = "ha",
                 distance = list(type = "centroid"),
                 LA = area_paisaje,
                 onlyoverall = TRUE,
                 metric = "IIC",
                 distance_thresholds = 10000,
                 intern = TRUE) #10 km
IIC

#O con edge

IIC <- MK_dPCIIC(nodes = habitat_nodes,
                 attribute = NULL,
                 area_unit = "ha",
                 distance = list(type = "edge", keep = 0.5),
                 LA = area_paisaje,
                 onlyoverall = TRUE,
                 metric = "IIC",
                 distance_thresholds = 10000,
                 intern = TRUE) #10 km
IIC


################################################################################
#5.7 Ejemplo 4. Distancia euclidiana: fracciones
#sin usar attribute
#10 km de mediana de dispersión
#Unidad de área en ha
#area_paisaje <- st_area(paisaje) 
#area_paisaje <- unit_convert(area_paisaje, "m2", "ha") 

IIC <- MK_dPCIIC(nodes = habitat_nodes,
                 attribute = NULL,
                 area_unit = "ha",
                 distance = list(type = "edge", keep = 0.1),
                 LA = area_paisaje,
                 onlyoverall = FALSE,
                 metric = "IIC",
                 distance_thresholds = 10000,
                 intern = TRUE) #10 km

IIC
#Exportar el shapefile
write_sf(IIC, "IIC.shp")


#Graficar

library(classInt)

# Calcular los intervalos de Jenks para strength
breaks <- classInt::classIntervals(IIC$dIIC, n = 9, style = "jenks")

# Crear una nueva variable categórica con los intervalos
IIC <- IIC %>%
  mutate(dIIC_q = cut(dIIC,
                      breaks = breaks$brks,
                      include.lowest = TRUE,
                      dig.lab = 5))  

# Graficar en ggplot2 usando las clases Jenks
ggplot() +  
  geom_sf(data = paisaje, fill = NA, color = "black") +
  geom_sf(data = IIC, aes(fill = dIIC_q), color = "black", size = 0.1) +
  scale_fill_brewer(palette = "RdYlGn", direction = 1, name = "dIIC (jenks)") +
  theme_minimal() +
  labs(
    title = "dIIC",
    fill = "dIIC"
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  )
ggsave("images/dIIC.png", plot=get_last_plot())

###############################################################################
#PC

#5.11 PC
#5.12 Ejemplo 1. Distancia euclidiana
#Sin usar LA
#sin usar attribute
#10 km de mediana de dispersión con una probabilidad de 0.5
#Unidad de área en ha
#Solo índice para todo el paisaje

PC <- MK_dPCIIC(nodes = habitat_nodes,
                attribute = NULL,
                area_unit = "ha",
                distance = list(type = "edge", keep = 0.1),
                LA = NULL,
                onlyoverall = TRUE,
                metric = "PC",
                probability = 0.5,
                distance_thresholds = 10000,
                intern = TRUE) #10 km

################################################################################
#5.16 Ejemplo 5. Distancia euclidiana: paralelizar
#sin usar attribute
#10 km de mediana de dispersión con una probabilidad de 0.5
#Unidad de área en ha


#Paralelizar a través del argumento parallel
#detectar nucleos a través de detectCores a través de la función parallel
#Usar sólo la mitad y cuando se tenga más de 2000 parches

parallel::detectCores()
#Tengo 8 núcleos

PC <- MK_dPCIIC(nodes = habitat_nodes,
                attribute = NULL,
                area_unit = "ha",
                distance = list(type = "edge", keep = 0.1),
                LA = area_paisaje,
                onlyoverall = FALSE,
                metric = "PC",
                probability = 0.5,
                distance_thresholds = 10000,
                parallel = 4,
                parallel_mode = 1, #Cuando tienes menos de 4000 parches =1
                intern = TRUE) #10 km
PC

################################################################################
#Distancia costo
#Matriz de Huella espacial humana

library(terra)

data("resistance_matrix", package = "Makurhini")

raster_map <- as(resistance_matrix, "SpatialPixelsDataFrame")
raster_map <- as.data.frame(raster_map)
colnames(raster_map) <- c("value", "x", "y")
ggplot() +  
  geom_tile(data = raster_map, aes(x = x, y = y, fill = value), alpha = 0.8) + 
  geom_sf(data = paisaje, aes(color = "Study area"), fill = NA, color = "black") +
  geom_sf(data = habitat_nodes, aes(color = "Habitat nodes"), fill = "forestgreen", linewidth = 0.5) +
  scale_fill_gradientn(colors = c("#000004FF", "#1B0C42FF", "#4B0C6BFF", "#781C6DFF",
                                  "#A52C60FF", "#CF4446FF", "#ED6925FF", "#FB9A06FF",
                                  "#F7D03CFF", "#FCFFA4FF"))+
  scale_color_manual(name = "", values = "black")+
  theme_minimal() +
  theme(axis.title.x = element_blank(),
        axis.title.y = element_blank()) + theme_bw()

ggsave("images/huella_espacial_humana.png", plot = get_last_plot())




