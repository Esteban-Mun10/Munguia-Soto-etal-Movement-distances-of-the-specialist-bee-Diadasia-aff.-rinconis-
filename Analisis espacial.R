### Analisis espacialmente explicito 

#### Libreria
library(secr)
library(sf)
library(MASS)
library(spatstat)

### citar paqueteria
citation("secr")

## Utilizaci?n de coordenadas geogr?ficas (grados decimales) a cordenadas cartesianas 
## esto para poder hacer los graficos y sacar la densidad del analisis espacial con
## el paquete secr

# Longitud antes de latitud en la tabla
# Llamar tabla
df <-  read.csv("/Users/m_s_m/Dropbox/Tesis_doc/Vuelo_abejas/Analisis de datos/coordenadas.csv")
head(df)
# construir el objeto sf
latlon <- st_as_sf(df, coords = 1:2)

# especificar CRS inicial: WGS84 lat-lon
st_crs(latlon) <- 4326
st_coordinates(latlon)

# proyectar al sistema de coordenadas cartesianas, unidades en metros
# EPSG:27200 es el antiguo (anterior a 2001) NZMG (para Mexico EPSG:4485)

trps <- st_transform(latlon, crs = 4485)
st_coordinates(trps)

########
#### Analisis espacialmente explicito 2021
setwd("/Users/m_s_m/Dropbox/Tesis_doc/Vuelo_abejas/Analisis de datos/2021")
getwd()


### sitio 1 2021

# Generar el gr?fico de los puntos de captura y las trayectorias
abejasparch1_21 <- read.capthist(captfile = "parche1XY_21.csv", trapfile = "poly1xy_21.csv",
                                 fmt = "XY", detector = "polygon", skip = 1)
plot(abejasparch1_21, tracks = TRUE, border = 1, varycol = FALSE, lab1cap = FALSE)

# Resumen de la informaci?n de captura-recaptura
summary(abejasparch1_21)

# Estimaci?n de la distancia media de detecci?n
dp1_21<-dbar(abejasparch1_21)
dp1_21
# Estimaci?n de la m?xima distancia de movimiento
dmp1_21<-MMDM(abejasparch1_21)
dmp1_21
# Estimaci?n de la distancia de detecci?n ?ptima
orlp121<-ORL(abejasparch1_21)
orlp121
# An?lisis de los movimientos de los individuos
max(orlp121$ORL)
min(subset(orlp121$ORL, orlp121$ORL > 0))
mp1_21<-moves(abejasparch1_21)
# Ajuste de un modelo de detecci?n a los datos
cuesim.fitparche1_21 <- secr.fit(abejasparch1_21, model = list(D~1, g0~1,sigma~1), buffer = 1.44035)
#Predicci?n del modelo 
p121<-predict(cuesim.fitparche1_21)
p121



 #####sitio 2 2021

abejasparch2_21 <- read.capthist(captfile = "parche2_21XY.csv", trapfile = "poly2xy_21.csv",
                                 fmt = "XY", detector = "polygon", skip = 1)

plot(abejasparch2_21, tracks = TRUE, border = 1, varycol = FALSE, lab1cap = FALSE)

summary(abejasparch2_21)

dp2_21<-dbar(abejasparch2_21)
dp2_21
dmp2_21<-MMDM(abejasparch2_21)
dmp2_21
orlp2_21<-ORL(abejasparch2_21)
orlp2_21
max(orlp2_21$ORL)
min(subset(orlp2_21$ORL, orlp2_21$ORL > 0))
mp2_21<-moves(abejasparch2_21)

cuesim.fitparch2_21<- secr.fit(abejasparch2_21, model = list(D~1, g0~1,sigma~1),buffer = 0.9534)
p2_21<-predict(cuesim.fitparch2_21)
p2_21
diagp221<-sqrt(2 * 09534)

#### Sitio 3 2021

abejasparch3_21 <- read.capthist(captfile = "parche3XY_21.csv", trapfile = "poly3xy_21.csv",
                                 fmt = "XY", detector = "polygon", skip = 1)

plot(abejasparch3_21, tracks = TRUE, border = 1, varycol = FALSE, lab1cap = FALSE)

summary(abejasparch3_21)

dp3_21<-dbar(abejasparch3_21)
dp3_21
dmp3_21<-MMDM(abejasparch3_21)
dmp3_21
orlp3_21<-ORL(abejasparch3_21)
orlp3_21
max(orlp3_21$ORL)
min(subset(orlp3_21$ORL, orlp3_21$ORL > 0))
mp3_21<-moves(abejasparch3_21)

cuesim.fitparch3_21<- secr.fit(abejasparch3_21, model = list(D~1, g0~1,sigma~1),buffer = 1.2383)
p3_21<-predict(cuesim.fitparch3_21)
p3_21

diagp321<-sqrt(2 * 12383)
#### sitio 4 2021

abejasparch4_21 <- read.capthist(captfile = "parche4XY_21.csv", trapfile = "poly4xy_21.csv",
                              fmt = "XY", detector = "polygon", skip = 1)

plot(abejasparch4_21, tracks = TRUE, border = 1, varycol = FALSE, lab1cap = FALSE)

  summary(abejasparch4_21)

dp4_21<-dbar(abejasparch4_21)
dp4_21
dmp4_21<-MMDM(abejasparch4_21)
dmp4_21
orlp4_21<-ORL(abejasparch4_21)
orlp4_21
max(orlp4_21)
min(subset(orlp4_21$ORL, orlp4_21$ORL > 0))
mp4_21<-moves(abejasparch4_21)

cuesim.fitparch4_21<- secr.fit(abejasparch4_21, model = list(D~1, g0~1,sigma~1),buffer=1000)
p4_21<-predict(cuesim.fitparch4_21)
p4_21

diagp421<-sqrt(2*14713)
###  Tabla de resultados 

tabla21<- data.frame(Sitio=c("Sitio 1","Sitio 2", "Sitio 3", "Sitio 4"),
                     dbar= c(dp1_21,dp2_21,dp3_21,dp4_21),
                     MMDM = c(dmp1_21,dmp2_21,dmp3_21,dmp4_21),
                     D= c(p121$estimate[1],p2_21$estimate[1],p3_21$estimate[1],p4_21$estimate[1]),
                     DSE= c(p121$SE.estimate[1],p2_21$SE.estimate[1],p3_21$SE.estimate[1],p4_21$SE.estimate[1]),
                     sigma= c(p121$estimate[3],p2_21$estimate[3],p3_21$estimate[3],p4_21$estimate[3]),
                     sigmaSE= c(p121$SE.estimate[3],p2_21$SE.estimate[3],p3_21$SE.estimate[3],p4_21$SE.estimate[3]))

tabla21
#### Analisis espacialmente explicito 2022

setwd("/Users/m_s_m/Dropbox/Tesis_doc/Vuelo_abejas/Analisis de datos/2022")
getwd()

### leer la matriz para el an?lisis espacial utilizando read.capthist del paquete serc
## para hacer el an?lisis con el detector como poligono necesitas dos archivos, polyxy el cual define el poligono que vas a estudiar
## y capXY el cual tiene datos de captura de los animales

abejassem22 <- read.capthist(captfile = "captXY.csv", trapfile = "polyxy.csv",
                       fmt = "XY", detector = "polygon", skip = 1)

## Graficar los movimientos de los animales 

plot(abejassem22, tracks = TRUE, border = 1, varycol = FALSE)

## Estadistica del an?lisis especial 
summary(abejassem22)

### "dbar" es la distancia media entre lugares de captura consecutivos, agrupada por individuos (p. ej., Efford 2004)
da22<-dbar(abejassem22)
da22
### "MMDM" (para 'Distancia m?xima media movida') es la distancia m?xima promedio entre las detecciones de cada individuo, es decir, la longitud del rango observado promediada entre los individuos (Otis et al. 1978).
dma22<-MMDM(abejassem22)
dma22
### "ORL" informa la longitud del rango observado de cada animal, la distancia m?xima entre dos detecciones.
orla22<-ORL(abejassem22)
orla22
max(orla22)
min(subset(orla22$ORL, orla22$ORL > 0))
### "moves" informa la distancia entre detecciones sucesivas de cada animal.
ma22<-moves(abejassem22)

cuesim.fit1_22 <- secr.fit(abejassem22, model = list(D~1, g0~1,sigma~1),buffer = 3.7316)
a22<-predict(cuesim.fit1_22)
a22

diagp421<-sqrt(2*37316)
### parche 1

abejasparch1_22 <- read.capthist(captfile = "parche1XY.csv", trapfile = "poly1xy.csv",
                           fmt = "XY", detector = "polygon", skip = 1)


plot(abejasparch1_22, tracks = TRUE, border = 1, varycol = FALSE, lab1cap = FALSE)

summary(abejasparch1_22)

dp1_22<-dbar(abejasparch1_22)
dp1_22
dmp1_22<-MMDM(abejasparch1_22)
dmp1_22
orlp122<-ORL(abejasparch1_22)
orlp122
max(orlp122)
min(subset(orlp122$ORL, orlp122$ORL > 0))
mp1_22<-moves(abejasparch1_22)

cuesim.fitparche1.1_22 <- secr.fit(abejasparch1_22, model = list(D~1, g0~1,sigma~1), buffer = 0.9285)
p122<-predict(cuesim.fitparche1.1_22)
p122
### parche 2

abejasparch2_22 <- read.capthist(captfile = "parche2XY.csv", trapfile = "poly2xy.csv",
                              fmt = "XY", detector = "polygon", skip = 1)

plot(abejasparch2_22, tracks = TRUE, border = 1, varycol = FALSE, lab1cap = FALSE)

summary(abejasparch2_22)

dp2_22<-dbar(abejasparch2_22)
dp2_22
dmp2_22<-MMDM(abejasparch2_22)
dmp2_22
orlp2_22<-ORL(abejasparch2_22)
orlp2_22
max(orlp2_22)
min(subset(orlp2_22$ORL, orlp2_22$ORL > 0))
mp2_22<-moves(abejasparch2_22)

cuesim.fitparch2_22<- secr.fit(abejasparch2_22, model = list(D~1, g0~1,sigma~1),buffer = 0.4379)
p2_22<-predict(cuesim.fitparch2_22)
p2_22



### parche 3

abejasparch3_22 <- read.capthist(captfile = "parche3XY.csv", trapfile = "poly3xy.csv",
                              fmt = "XY", detector = "polygon", skip = 1)

plot(abejasparch3_22, tracks = TRUE, border = 1, varycol = FALSE, lab1cap = FALSE)

summary(abejasparch3_22)

dp3_22<-dbar(abejasparch3_22)
dp3_22
dmp3_22<-MMDM(abejasparch3_22)
dmp3_22
orlp3_22<-ORL(abejasparch3_22)
orlp3_22
max(orlp3_22)
min(subset(orlp3_22$ORL, orlp3_22$ORL > 0))
mp3_22<-moves(abejasparch3_22)

cuesim.fitparch3_22<- secr.fit(abejasparch3_22, model = list(D~1, g0~1,sigma~1),buffer = 0.55165)
p3_22<-predict(cuesim.fitparch3_22)
p3_22

#### Tabla 2022

tabla22<- data.frame(Sitio=c("Sitio ","Parche 1", "Parche 2", "Parche 3"),
                     dbar= c(da22,dp1_22,dp2_22,dp3_22),
                     MMDM = c(dma22,dmp1_22,dmp2_22,dmp3_22),
                     D= c(a22$estimate[1],p122$estimate[1], p2_21$estimate[1],p3_22$estimate[1]),
                     DSE= c(a22$SE.estimate[1],p122$SE.estimate[1],p2_22$SE.estimate[1],p3_22$SE.estimate[1]),
                     sigma= c(a22$estimate[3],p122$estimate[3],p2_22$estimate[3],p3_22$estimate[3]),
                     sigmaSE= c(a22$SE.estimate[3],p122$SE.estimate[3],p2_21$SE.estimate[3],p3_22$SE.estimate[3]))

tabla22
tabla21



### parche 4

abejasparch4 <- read.capthist(captfile = "parche4XY.csv", trapfile = "polyxy.csv",
                              fmt = "XY", detector = "polygon", skip = 1)

plot(abejasparch4, tracks = TRUE, border = 1, varycol = FALSE, lab1cap = TRUE)

summary(abejasparch3)
cuesim.fit <- secr.fit(abejasparch2, buffer = 200, trace = FALSE)

