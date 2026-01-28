#Conectividad dinámica


library(tidyverse)
library(sf)
library(Makurhini)
library(RColorBrewer)
library(classInt)
library(gridExtra)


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


ECA1 <- MK_dPCIIC(nodes = habitat_nodes,
                  attribute = NULL,
                  area_unit = "ha",
                  distance = list(type = "edge", keep = 0.1),
                  LA = NULL,
                  metric = "PC",
                  probability = 0.5,
                  onlyoverall = TRUE,
                  distance_thresholds = 10000,
                  intern = FALSE) #10 km
ECA1


#Valor del ECA
ECA1[2,2]


ECA2 <- ECA1[2,2]

paisaje_area <- st_area(paisaje)
paisaje_area <- unit_convert(paisaje_area, "m2", "ha")

#ECA relativo respecto al área del paisaje
(ECA2*100)/paisaje_area

bosque_area <- st_area(habitat_nodes)
bosque_area <- unit_convert(bosque_area,  "m2", "ha")
bosque_area <- sum(bosque_area)



#ECA relativo respecto al área del bosque
(ECA2*100)/bosque_area


#Ejemplo. Cambios en la conectividad del paisaje en la Reserva de la Biosfera
#Mariposa Monarca.

T_1993 <- read_sf("dECA/parches_T1.shp")
T_2003 <- read_sf("dECA/parches_T2.shp")
T_2007 <- read_sf("dECA/parches_T3.shp")
T_2011 <- read_sf("dECA/parches_T4.shp")

#Creamos una lista, puedes cambiar los nombres, etc.
lista_parches <- list("1993" = T_1993, 
                      "2003" = T_2003, 
                      "2007" = T_2007, 
                      "2011" = T_2011)
length(lista_parches)


names(lista_parches)

par(mfrow=c(2,2))
plot(st_geometry(T_1993), col = "forestgreen", main = "1993")
plot(st_geometry(T_2003), col = "forestgreen", main = "2003")
plot(st_geometry(T_2007), col = "forestgreen", main = "2007")
plot(st_geometry(T_2011), col = "forestgreen", main = "2011")



area_estudio <- read_sf("dECA/area_estudio.shp")
#Atributo máximo 
Max_atributo <- as.numeric(st_area(area_estudio)) * 0.0001 # Hectáreas
Max_atributo

dECA_test <- MK_dECA(nodes= lista_parches, attribute = NULL, area_unit = "ha",
                     distance = list(type= "edge", keep = 0.1), metric = "PC",
                     probability = 0.05, distance_thresholds = 5000,
                     LA = Max_atributo, plot= c("1993", "2003", "2007", "2011"),
                     intern = FALSE)#Puedes cambiar a TRUE para ver el avance

class(dECA_test)
names(dECA_test)
dECA_test$dECA_table
dECA_test$dECA_plot



#####################################
#ECA y dECA sobre un grid
hexagons_dECA <- MK_dECA_grid(nodes = lista_parches,
                              nodes_names = c("T1", "T2", "T3", "T4"),
                              region = area_estudio,
                              area_unit = "ha",
                              metric = "PC",
                              distance_threshold = 5000,
                              probability = 0.5,
                              distance = list(type = "edge", keep = 0.1),
                              grid = list(hexagonal = TRUE,
                                          cellsize = unit_convert(20, "km2", "m2")),
                              parallel = NULL,
                              intern = TRUE)#Cambiar a TRUE para ver el avance
names(hexagons_dECA)


#T1-T2
ggplot() +  
  geom_sf(data = area_estudio, aes(color = "Study area"), fill = NA, color = "black") +
  geom_sf(data = hexagons_dECA$result_T1.T2 , aes(fill = dECA), color = "black", size = 0.1) +
  scale_fill_distiller(
    palette = "RdYlGn",
    direction = -1, 
    name = "% dECA"
  ) +
  theme_minimal() +
  labs(
    title = "GRID dECA",
    fill = "% dECA"
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  )

ggsave("images/grid_deca.png", plot=get_last_plot())

#T2-T3
ggplot() +  
  geom_sf(data = area_estudio, aes(color = "Study area"), fill = NA, color = "black") +
  geom_sf(data = hexagons_dECA$result_T2.T3 , aes(fill = dECA), color = "black", size = 0.1) +
  scale_fill_distiller(
    palette = "RdYlGn",
    direction = -1, 
    name = "% dECA"
  ) +
  theme_minimal() +
  labs(
    title = "GRID dECA",
    fill = "% dECA"
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  )

ggsave("images/grid_deca_2_3.png", plot=get_last_plot())
#T3-T4

ggplot() +  
  geom_sf(data = area_estudio, aes(color = "Study area"), fill = NA, color = "black") +
  geom_sf(data = hexagons_dECA$result_T3.T4 , aes(fill = dECA), color = "black", size = 0.1) +
  scale_fill_distiller(
    palette = "RdYlGn",
    direction = -1, 
    name = "% dECA"
  ) +
  theme_minimal() +
  labs(
    title = "GRID dECA",
    fill = "% dECA"
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  )
ggsave("images/grid_deca_3_4.png", plot=get_last_plot())

