################################################################################
#Índice integral de conectividad
################################################################################
library(tidyverse)
library(sf)
library(Makurhini)
library(RColorBrewer)
library(classInt)
library(gridExtra)
library(ggthemes)
################################################################################
#Análisis

#Los parches con mayor aporte a la conectividad global del paisaje son aquellos
#coloreados en verde oscuro en los mapas de dIIC y dPC, localizados 
#principalmente en el noroeste y centro del área de estudio. Estos parches 
#presentan los valores más altos de cambio relativo en los índices de 
#conectividad al ser removidos, y actúan como núcleos clave o nodos conectores 
#del paisaje.

#Si estos parches desaparecen, habría una pérdida sustancial de conectividad
#funcional y estructural, aumentando la fragmentación, reduciendo los flujos 
#ecológicos (dispersión, migración) y generando el aislamiento de poblaciones,
#lo que amenaza la biodiversidad y estabilidad ecológica del paisaje.

#unque ambos índices identifican patrones similares, el dPC tiende a asignar
#valores más altos a parches en zonas periféricas (sureste), mientras que dIIC
#concentra los valores más altos en áreas centrales y nodales. Esto se debe a 
#que el PC pondera la probabilidad de conexión basada en la distancia y área,
#mientras el IIC considera más la estructura binaria de conexión.

#Un umbral mayor identificaría más conexiones entre parches lejanos, reduciendo
#la cantidad de parches clave individuales, mientras que un umbral menor haría 
#más evidente el rol de conectores estratégicos y aumentaría la fragmentación, 
#resaltando la importancia de corredores específicos.

#Los resultados permiten identificar parches prioritarios para conservación y
#restauración, y sugieren rutas estratégicas para corredores ecológicos. La 
#conservación de parches con alto valor en dIICConnector y dPCConnector es clave
#para mantener el flujo funcional entre núcleos del paisaje. Estos parches 
#deberían guiar la planificación espacial de conectividad ecológica.
################################################################################
#Cargar shapes
################################################################################
habitat_nodes <- read_sf("Datos2/Parches.shp")
#plot(habitat_nodes)
#nrow(habitat_nodes)
paisaje <- read_sf("Datos2/Paisaje.shp")
#plot(paisaje)


area_paisaje <- st_area(paisaje) 
area_paisaje <- unit_convert(area_paisaje, "m2", "ha") 

IIC <- MK_dPCIIC(nodes = habitat_nodes,
                 attribute = NULL,
                 area_unit = "ha",
                 distance = list(type = "edge", keep = 0.1),
                 LA = area_paisaje,
                 onlyoverall = FALSE,
                 metric = "IIC",
                 distance_thresholds = 10000,
                 intern = TRUE) 

#IIC

################################################################################
#dIIC
breaks <- classInt::classIntervals(IIC$dIIC, n = 9, style = "jenks")

IIC <- IIC %>%
  mutate(dIIC_q = cut(dIIC,
                      breaks = breaks$brks,
                      include.lowest = TRUE,
                      dig.lab = 5))  


dIIC_plot <- ggplot() +  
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
  ) + theme_bw()

ggsave("images/diic_plot.png", plot=dIIC_plot)
################################################################################
#dIICIntra

# Calcular los intervalos de Jenks 
breaks <- classInt::classIntervals(IIC$dIICintra, n = 9, style = "jenks")

# Crear una nueva variable categórica con los intervalos
IIC <- IIC %>%
  mutate(dIIC_q = cut(dIICintra,
                      breaks = breaks$brks,
                      include.lowest = TRUE,
                      dig.lab = 5))  

# Graficar en ggplot2 usando las clases Jenks
dIICIntra_plot <- ggplot() +  
  geom_sf(data = paisaje, fill = NA, color = "black") +
  geom_sf(data = IIC, aes(fill = dIIC_q), color = "black", size = 0.1) +
  scale_fill_brewer(palette = "RdYlGn", direction = 1, name = "dIICIntra (jenks)") +
  theme_minimal() +
  labs(
    title = "dIICIntra",
    fill = "dIICIntra"
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  )

ggsave("images/dIICIntra_plot.png", plot=dIICIntra_plot)

################################################################################
#dIICflux
# Calcular los intervalos de Jenks 
breaks <- classInt::classIntervals(IIC$dIICflux, n = 9, style = "jenks")

# Crear una nueva variable categórica con los intervalos
IIC <- IIC %>%
  mutate(dIIC_q = cut(dIICflux,
                      breaks = breaks$brks,
                      include.lowest = TRUE,
                      dig.lab = 5))  

# Graficar en ggplot2 usando las clases Jenks
dIICflux_plot <- ggplot() +  
  geom_sf(data = paisaje, fill = NA, color = "black") +
  geom_sf(data = IIC, aes(fill = dIIC_q), color = "black", size = 0.1) +
  scale_fill_brewer(palette = "RdYlGn", direction = 1, name = "dIICFlux (jenks)") +
  theme_minimal() +
  labs(
    title = "dIICFlux",
    fill = "dIICFlux"
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  )

ggsave("images/dIICflux_plot.png", plot=dIICflux_plot)

################################################################################
#dIICconnector
# Calcular los intervalos de Jenks para strength
breaks <- classInt::classIntervals(IIC$dIICconnector, n = 9, style = "jenks")

# Crear una nueva variable categórica con los intervalos
IIC <- IIC %>%
  mutate(dIIC_q = cut(dIICconnector,
                      breaks = breaks$brks,
                      include.lowest = TRUE,
                      dig.lab = 5))  

# Graficar en ggplot2 usando las clases Jenks
dIICconnector_plot <- ggplot() +  
  geom_sf(data = paisaje, fill = NA, color = "black") +
  geom_sf(data = IIC, aes(fill = dIIC_q), color = "black", size = 0.1) +
  scale_fill_brewer(palette = "RdYlGn", direction = 1, name = "dIICConnector (jenks)") +
  theme_minimal() +
  labs(
    title = "dIICConnector",
    fill = "dIICConnector"
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  )

ggsave("images/dIICconnector_plot.png", plot=dIICconnector_plot)


#Probabilidad de Conectividad

area_paisaje <- st_area(paisaje) 
area_paisaje <- unit_convert(area_paisaje, "m2", "ha") 

PC <- MK_dPCIIC(nodes = habitat_nodes,
                attribute = NULL,
                area_unit = "ha",
                distance = list(type = "edge", keep = 0.1),
                LA = area_paisaje,
                onlyoverall = FALSE,
                metric = "PC",
                probability = 0.5,
                distance_thresholds = 10000,
                intern = TRUE)

#PC

################################################################################
#dPC
# Calcular los intervalos de Jenks 
breaks <- classInt::classIntervals(PC$dPC, n = 9, style = "jenks")

# Crear una nueva variable categórica con los intervalos
PC <- PC %>%
  mutate(dPC_q = cut(dPC,
                     breaks = breaks$brks,
                     include.lowest = TRUE,
                     dig.lab = 5))  

# Graficar en ggplot2 usando las clases Jenks
dPC_plot <- ggplot() +  
  geom_sf(data = paisaje, fill = NA, color = "black") +
  geom_sf(data = PC, aes(fill = dPC_q), color = "black", size = 0.1) +
  scale_fill_brewer(palette = "RdYlGn", direction = 1, name = "dPC (jenks)") +
  theme_minimal() +
  labs(
    title = "dPC",
    fill = "dPC"
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  )

ggsave("images/dPC_plot.png", plot=get_last_plot())

################################################################################
#dPCIntra

breaks <- classInt::classIntervals(PC$dPCintra, n = 9, style = "jenks")

# Crear una nueva variable categórica con los intervalos
PC <- PC %>%
  mutate(dPC_q = cut(dPCintra,
                     breaks = breaks$brks,
                     include.lowest = TRUE,
                     dig.lab = 5))  

# Graficar en ggplot2 usando las clases Jenks
dPCIntra_plot <- ggplot() +  
  geom_sf(data = paisaje, fill = NA, color = "black") +
  geom_sf(data = PC, aes(fill = dPC_q), color = "black", size = 0.1) +
  scale_fill_brewer(palette = "RdYlGn", direction = 1, name = "dPCIntra (jenks)") +
  theme_minimal() +
  labs(
    title = "dPCIntra",
    fill = "dPCIntra"
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  )

dPCIntra_plot

ggsave("images/dPCIntra_plot.png", plot=get_last_plot())


################################################################################
#dPCFlux

breaks <- classInt::classIntervals(PC$dPCflux, n = 9, style = "jenks")

# Crear una nueva variable categórica con los intervalos
PC <- PC %>%
  mutate(dPC_q = cut(dPCflux,
                     breaks = breaks$brks,
                     include.lowest = TRUE,
                     dig.lab = 5))  

# Graficar en ggplot2 usando las clases Jenks
dPCFLux_plot <- ggplot() +  
  geom_sf(data = paisaje, fill = NA, color = "black") +
  geom_sf(data = PC, aes(fill = dPC_q), color = "black", size = 0.1) +
  scale_fill_brewer(palette = "RdYlGn", direction = 1, name = "dPCFlux (jenks)") +
  theme_minimal() +
  labs(
    title = "dPCFlux",
    fill = "dPCFlux"
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  )

dPCFLux_plot

ggsave("images/dPCFLux_plot.png", plot=get_last_plot())

################################################################################
#dPCconnector

breaks <- classInt::classIntervals(PC$dPCconnector, n = 9, style = "jenks")

# Crear una nueva variable categórica con los intervalos
PC <- PC %>%
  mutate(dPC_q = cut(dPCconnector,
                     breaks = breaks$brks,
                     include.lowest = TRUE,
                     dig.lab = 5))  

# Graficar en ggplot2 usando las clases Jenks
dPC_connector_plot <- ggplot() +  
  geom_sf(data = paisaje, fill = NA, color = "black") +
  geom_sf(data = PC, aes(fill = dPC_q), color = "black", size = 0.1) +
  scale_fill_brewer(palette = "RdYlGn", direction = 1, name = "dPCConnector (jenks)") +
  theme_minimal() +
  labs(
    title = "dPCConnector",
    fill = "dPCConnector"
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  )
dPC_connector_plot
ggsave("images/dPC_connector_plot.png", plot=get_last_plot())