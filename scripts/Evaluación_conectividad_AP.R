library(tidyverse)
library(sf)
library(terra)
library(raster)
library(Makurhini)
library(RColorBrewer)


APs <- read_sf("Datos5/Areas_protegidas.shp")
Ecorreg <- read_sf("Datos5/Ecorregiones.shp")


library(rmapshaper)
mask_ecorreg <- ms_dissolve(Ecorreg)
APs_nacionales <- ms_clip(APs, mask_ecorreg)

APs_transnacionales <- ms_erase(APs, mask_ecorreg)
APs_transnacionales$Tipo <- "APs en paises vecinos"


APs_subnacionales <- APs_nacionales[APs_nacionales$ESCALA_2 == "Subnacional",]
APs_subnacionales$Tipo <- "APs Subnacionales"

APs_nacionales <- APs_nacionales[APs_nacionales$ESCALA_2 == "Nacional",]
APs_nacionales$Tipo <- "APs Nacionales"
APs_vis <- rbind(APs_nacionales, APs_subnacionales, APs_transnacionales)
APs_vis$Tipo <- factor(APs_vis$Tipo, levels = c("APs Nacionales", "APs Subnacionales", "APs en paises vecinos"))

ggplot() +
  geom_sf(data = Ecorreg, aes(fill = "Ecorregiones"), color = "black") +
  geom_sf(data = APs_vis, aes(fill=Tipo), color = NA) +
  scale_fill_manual(name = "Tipo", values = c("#1DAB80", "#FF00C5", "#E06936", "#8D8BBE"))+
  theme_minimal() 



#Región: Bosques secos Apuré Villavicencio

#La región Bosques secos de Apuré -Villavicencio se encuentra protegida en un
#4.29% y conectada en un 3.97%. Estos resultados son insuficientes para lograr
#tanto las metas de Aichi como de Kunming -Montreal. El área protegida que más
#contribuye a la conectividad es el Parque Nacional Natural Cordillera de Los
#Picachos

Ecorreg_5 <- Ecorreg[5,] #Selecciono la región Apure Villavicenio

test2 <- MK_ProtConn(nodes = APs, 
                     region = Ecorreg_5,
                     area_unit = "ha",
                     distance = list(type= "edge", keep = 0.1),
                     distance_thresholds = 10000,
                     probability = 0.5, 
                     transboundary = 50000,
                     plot = TRUE, 
                     parallel = NULL,
                     protconn_bound = TRUE,
                     delta = FALSE,
                     write = NULL, 
                     intern = TRUE)

#Contribución individual de cada AP en la ecorregión

test2$`Protected Connected (Viewer Panel)`
test2$`ProtConn Plot`

#Contribución individual de cada AP en la ecorregión

test3 <- MK_ProtConn(nodes = APs, 
                     region = Ecorreg_5,
                     area_unit = "ha",
                     distance = list(type= "edge", keep = 0.1),
                     distance_thresholds = 10000,
                     probability = 0.5, 
                     transboundary = 50000,
                     plot = TRUE, 
                     parallel = NULL,
                     protconn_bound = FALSE,
                     delta = TRUE,
                     write = NULL, 
                     intern = TRUE)
#View(test3$ProtConn_Delta)
ggsave("images/protcon_BS_Apure.png", plot=get_last_plot())

library(classInt)
library(dplyr)

dProtConn <- test3$ProtConn_Delta
# Calcular los intervalos de Jenks para strength
breaks <- classInt::classIntervals(dProtConn$dProt, n = 5, style = "jenks")

# Crear una nueva variable categórica con los intervalos
dProtConn2 <- dProtConn %>%
  mutate(dProt_q = cut(dProt,
                       breaks = breaks$brks,
                       include.lowest = TRUE,
                       dig.lab = 5))  

# Graficar en ggplot2 usando las clases Jenks
ggplot() +  
  geom_sf(data = Ecorreg_5, fill = NA, color = "black") +
  geom_sf(data = dProtConn2, aes(fill = dProt_q), color = "black", size = 0.1) +
  scale_fill_brewer(palette = "RdYlBu", direction = -1, name = "Delta Protegido(jenks)") +
  theme_minimal() +
  labs(
    title = "Delta Prot",
    fill = "Delta Prot"
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  )

ggsave("images/AP_Apure.png", plot=get_last_plot())

#View(dProtConn2)
dProtConn <- test3$ProtConn_Delta
#View(dProtConn)
# Calcular los intervalos de Jenks para strength
breaks <- classInt::classIntervals(dProtConn$dProtConn, n = 5, style = "jenks")

# Crear una nueva variable categórica con los intervalos
dProtConn2 <- dProtConn %>%
  mutate(dProtConn_q = cut(dProtConn,
                           breaks = breaks$brks,
                           include.lowest = TRUE,
                           dig.lab = 5))  

# Graficar en ggplot2 usando las clases Jenks
ggplot() +  
  geom_sf(data = Ecorreg_5, fill = NA, color = "black") +
  geom_sf(data = dProtConn2, aes(fill = dProtConn_q), color = "black", size = 0.1) +
  scale_fill_brewer(palette = "RdYlBu", direction = 1, name = "Delta ProtConn (jenks)") +
  theme_minimal() +
  labs(
    title = "Delta ProtConn",
    fill = "Delta ProtConn"
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  )


#Función MK_ProtConnMult()

test <- MK_ProtConnMult(nodes = APs, 
                        regions = Ecorreg,
                        area_unit = "ha",
                        distance = list(type= "edge", keep = 0.1),
                        distance_thresholds = 10000,
                        probability = 0.5, 
                        transboundary = 50000,
                        plot = TRUE, 
                        parallel = 4,
                        protconn_bound = FALSE,
                        delta = FALSE,
                        CI = "all",
                        write = NULL, 
                        intern = FALSE)


test$ProtConn_10000$ProtConn_10000

dProtConn <- test$ProtConn_10000$ProtConn_10000
# Calcular los intervalos
breaks <- classInt::classIntervals(dProtConn$ProtConn, n = 5, style = "quantile")

# Crear una nueva variable categórica con los intervalos
dProtConn2 <- dProtConn %>%
  mutate(dProtConn_q = cut(ProtConn,
                           breaks = breaks$brks,
                           include.lowest = TRUE,
                           dig.lab = 5))  

# Graficar en ggplot2 usando las clases Jenks
ggplot() +  
  geom_sf(data = dProtConn2, aes(fill = dProtConn_q), color = "black", size = 0.1) +
  scale_fill_brewer(palette = "RdYlGn", direction = 1, name = "ProtConn") +
  theme_minimal() +
  labs(
    title = "ProtConn",
    fill = "ProtConn"
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  )

ggsave("images/proton_ecorregiones.png", plot=get_last_plot())
#La ecorregión con una red de AP mejor conectadas es la de Los Bosques Húmedos
#del Caqutá. Mientras que las ecorregiones Bosques secos de Apuré Villavicencio
#y Bosques Húmedos Negro-Branco, requieren de estrategias para mejorar su 
#protección y conservación en términos de conectividad.