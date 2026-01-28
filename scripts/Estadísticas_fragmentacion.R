################################################################################
#Instalación de Makurhini
################################################################################
#install.packages("igraph")
#install.packages(c("devtools", "remotes"))
#library(devtools) 
#library(remotes)
#install_github("connectscape/Makurhini", dependencies = TRUE,force = TRUE, upgrade = "never")

################################################################################
#Abrir el paquete
library(Makurhini)
library(sf)
library(tidyverse)
library(RColorBrewer)

habitat_nodes <- read_sf("Clase_insumos/habitat_nodes.shp")
#plot(habitat_nodes)
#nrow(habitat_nodes)
paisaje <- read_sf("Clase_insumos/paisaje.shp")
#plot(paisaje)


ggplot() +  
  geom_sf(data = paisaje, aes(color = "Study area"), fill = NA, color = "black")  +
  geom_sf(data = habitat_nodes, aes(color = "Parches"), fill = "forestgreen", linewidth = 0.5) +
  scale_color_manual(name = "", values = "black")+
  theme_minimal() +
  theme(axis.title.x = element_blank(),
        axis.title.y = element_blank())


#Se aplica la función MK_Fragmentation

area_paisaje <- st_area(paisaje) 
area_paisaje <- unit_convert(area_paisaje, "m2", "ha") 

Fragmentacion <- MK_Fragmentation(nodes = habitat_nodes, 
                                  edge_distance = 500,
                                  min_node_area = 100,
                                  landscape_area = area_paisaje,
                                  area_unit = "ha",
                                  perimeter_unit = "km",
                                  plot = TRUE)

ggsave("images/indices_fragmentacion.png", plot=get_last_plot())
#Estadísticos a nivel de parche

Fragmentacion$`Patch statistics shapefile`

#Para exportar el shape, utilizo la función write_sf

write_sf(Fragmentacion$`Patch statistics shapefile`, "Fragmentacion.shp")

#Gráfica del porcentaje de área núcleo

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
  )
ggsave("images/area_nucleo.png", plot=get_last_plot())

#Gráfica del porcentaje de borde

ggplot() +  
  geom_sf(data = paisaje, aes(color = "Study area"), fill = NA, color = "black") +
  geom_sf(data = Fragmentacion$`Patch statistics shapefile`, aes(fill = EdgePercent), color = "black", size = 0.1) +
  scale_fill_distiller(
    palette = "RdYlGn",
    direction = -1, 
    name = "% Borde"
  ) +
  theme_minimal() +
  labs(
    title = "Fragmentación a nivel de parche",
    fill = "% Borde"
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  )
ggsave("images/porcentaje_borde.png", plot = get_last_plot())

#Gráfica de índice de forma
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
  )

ggsave("images/indice_forma.png", plot=get_last_plot())
#Evaluar el otro archivo generado de fragmentación

Fragmentacion$`Summary landscape metrics (Viewer Panel)`



#La densidad de malla efectiva (MESH) es una medida del grado en que
#el movimiento entre diferentes partes del paisaje se ve interrumpido
#por una Fragmentación. El índice MESH se ha popularizado debido a su
#facilidad de interpretación. Si conocemos el área de nuestro paisaje,
#entonces podemos estimar el porcentage de fragmentación:

mesh <- as.data.frame(Fragmentacion[[1]])
mesh <- mesh[13,2]
mesh_porcentage <-  (area_paisaje - mesh) * 100 / area_paisaje 
mesh_porcentage
#> [1] 97.58915

#Hacer un loop 


#Loop edge distance
library(purrr)
Fragmentacion.2 <- map_dfr(seq(100, 1000, 100), function(x){
  x.1 <- MK_Fragmentation(nodes = habitat_nodes, 
                          edge_distance = x, plot = FALSE)[[2]]
  CA <- mean(x.1$CAPercent)
  Edge <- mean(x.1$EdgePercent)
  x.2 <- rbind(data.frame('Edge distance' = x, Type = "Core Area", Percentage = CA),
               data.frame('Edge distance' = x, Type = "Edge", Percentage = Edge))
  return(x.2)
}, .progress = TRUE)


Fragmentacion.2 

#Graficar
ggplot(Fragmentacion.2, aes(x=Edge.distance, y=Percentage, group=Type)) +
  geom_line(aes(color=Type))+
  geom_point(aes(color=Type))+ ylim(0,100)+
  scale_x_continuous("Distancia", labels = as.character(Fragmentacion.2$Edge.distance), breaks = Fragmentacion.2$Edge.distance)+
  scale_color_brewer(palette="Dark2")+
  theme_classic()

#Alcances de MESH sobre un grid de 40 km2

Grid_test <- make_grid(x = paisaje, hexagonal = FALSE,
                       cell_area = unit_convert(40, "km2", "m2"),
                       clip = TRUE)
plot(Grid_test)

#Estimar MESH usando un loop sencillo for()

#Variable dummy
Grid_test$MESH <- 0


for(i in 1:nrow(Grid_test)){
  cat(paste0(i, " de ", nrow(Grid_test)))
  grid.i <- Grid_test[i,]
  nodes.i <- suppressWarnings(st_intersection(habitat_nodes, grid.i))
  
  if(nrow(nodes.i) > 0){
    area_paisaje.i <- st_area(grid.i)
    area_paisaje.i <- unit_convert(area_paisaje.i, "m2", "ha")
    Fragmentacion.i <- MK_Fragmentation(nodes = nodes.i, 
                                        edge_distance = 500,
                                        min_node_area = 100,
                                        landscape_area = ,
                                        area_unit = "ha",
                                        perimeter_unit = "km",
                                        plot = FALSE)
    mesh <- as.data.frame(Fragmentacion.i[[1]])
    mesh <- mesh[13,2]
    mesh_porcentage <-  (area_paisaje.i - mesh)*100/area_paisaje.i 
    Grid_test$MESH[i] <- mesh_porcentage
  } else {
    Grid_test$MESH[i] <- 100
  }
}

#Visualizarlo

ggplot() +  
  geom_sf(data = paisaje, aes(color = "Study area"), fill = NA, color = "black") +
  geom_sf(data = Grid_test, aes(fill = MESH), color = "black", size = 0.1) +
  scale_fill_distiller(
    palette = "RdYlGn",
    direction = -1, 
    name = "% Fragmentación"
  ) +
  theme_minimal() +
  labs(
    title = "GRID fragmentación (MESH)",
    fill = "% Fragmentación"
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  ) + theme_bw()

ggsave("images/fragmentacion_grid_mesh.png", plot=get_last_plot())

