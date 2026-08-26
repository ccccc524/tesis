#######################################################################################
#######################################################################################
################      Taller MCD                  #####################################
################  MCD Carlos Castro Correa        #####################################
#######################################################################################
#######################################################################################

#Paquetes  a utilizar en la lección 8
library(leaflet)
library(sf)
library(readxl)
library(readr)
library(tidyverse)
library(readr)
library(pracma)
library(R.utils)
library(geosphere)
library(leaflet.extras)
library(ggvoronoi)

#######################################################################################
#############     Alcaldias Mapa      #################################################
#######################################################################################

#Cambia la ruta en tu computadora
setwd("~/Desktop/Carlos/cursos/ITAM/Taller_MCD/Nov2024")

#Leemos el archivo con las manzanas de la Cuauhtémoc
cuau <- st_read("cuauhtemoc.shp",stringsAsFactors = F) 

#Este archivo puede visualizarse también como una matriz
View(cuau)

#¿Cuánto mide?
nrow(cuau)
  #¿Qué significa este número?

#Mapa de las manzanas de la alcaldía Cuauhtémoc
leaflet(cuau) %>%
  addPolygons(popup = ~as.character(CVEGEO)) %>% 
  addProviderTiles(providers$CartoDB.VoyagerLabelsUnder)


#Instrucción 1: Puedes darle click a cada manzana y 
    #te aparecerá la "clave de manzana"

#Intrucción 2: Puedes comparar un mapa de la alcaldia, para comprobar su "forma"
  #https://x.com/AlcCuauhtemocMx/status/1084590918584467465


#######################################################################################
#############     Condesa Mapa      #################################################
#######################################################################################

#Podríamos visualizar un área más pequeña (una parte de la Condesa):

#Leemos el archivo con algunas manzanas de la zona Condesa
condesa <- st_read("condesa.shp",stringsAsFactors = F) 

#Tamaño
nrow(condesa) #¿qué significa?

#Observamos sus variables
View(condesa)

#Mapa de algunas manzanas de la Condesa
leaflet(condesa) %>%
  addPolygons(popup = ~as.character(CVEGEO)) %>% 
  addProviderTiles(providers$CartoDB.VoyagerLabelsUnder)

#Al dar click a cada manzana y te aparecerá la "clave de manzana"


#Pregunta:
  #1. Observa el folder, ¿cuántos archivos tienes de cuauhtemoc?
  #2. Observa el folder, ¿cuántos archivos tienes de condesa?
  #3. ¿Qué significa cada uno? ¿por qué necesitas 4 tipos de archivo?...
  














#######################################################################################
#############     Alcaldias     #######################################################
#######################################################################################

#Leemos el archivo con algunas manzanas de la zona Condesa
alcaldias <- st_read("alcaldias.shp",stringsAsFactors = F) 

#Mapa de las alcaldías CDMX
leaflet(alcaldias) %>%
  addPolygons(popup = ~as.character(nomgeo)) %>% 
  addProviderTiles(providers$CartoDB.VoyagerLabelsUnder)


#Observamos los datos asociados
View(alcaldias)

  #¿En qué posición están los datos de Álvaro Obregón?...


#¿Qué significan todos estos números?
alcaldias

########################################################################
#Poligonos y coordenadas

#Geometría asociada a los registros:
alcaldias$geometry

#Elementos del primer polígono
alcaldias$geometry[[1]][1][[1]] #¿Qué elementos contiene?

#Contiene todas las coordenadas del primer polígono (Álvaro Obregón)

#Latitud
alcaldias$geometry[[1]][1][[1]][,2]

#Longitud
alcaldias$geometry[[1]][1][[1]][,1]

#A este par de puntos en latitud,longitud se le conoce como Coordenadas Geográficas ***

#Podemos graficar este conjunto de coordenadas
plot(alcaldias$geometry[[1]][1][[1]][,1],alcaldias$geometry[[1]][1][[1]][,2])
lines(alcaldias$geometry[[1]][1][[1]][,1],alcaldias$geometry[[1]][1][[1]][,2])

#Tal como aparece en Google, los archivos shapefile contienen la información
  #para visualizar polígonos, puntos y líneas...



#Pregunta:
#¿A qué alcaldía crees que correspondan las coordenadas del poligono 10 
  #de la base alcaldias?...

plot(alcaldias$geometry[[10]][1][[1]][,1],alcaldias$geometry[[10]][1][[1]][,2])
lines(alcaldias$geometry[[10]][1][[1]][,1],alcaldias$geometry[[10]][1][[1]][,2])
#https://www.google.com.mx/maps/place/La+Magdalena+Contreras,+CDMX/@19.2754051,-99.4208853,12z/data=!3m1!4b1!4m6!3m5!1s0x85cdff9fd6a04461:0x4c72ca8233c846d4!8m2!3d19.3149641!4d-99.2425886!16zL20vMDI0c2Q2?entry=ttu

#Nota:
#Observa que solo son los líneas y puntos...
















#######################################################################################
#############  Manzanas + Demográficos     ############################################
#######################################################################################

##Microdatos CDMX por manzana Censo INEGI 2020
setwd("~/Desktop/Carlos/cursos/ITAM/Taller_MCD/Nov2024")
cdmx <- read_csv("RESAGEBURB_09CSV20.csv")

#Observo la tabla (Microdatos manzana CDMX)
View(cdmx)

#Clave de manzana
cdmx$CVEGEO <- paste(cdmx$ENTIDAD,cdmx$MUN,cdmx$LOC,cdmx$AGEB,cdmx$MZA,sep='')

cdmx$CVEGEO


#Condesa 
leaflet(condesa) %>%
  addPolygons(popup = ~as.character(CVEGEO)) %>%
  addProviderTiles(providers$CartoDB.VoyagerLabelsUnder)

#Observemos que info teníamos sobre el polígono condesa
View(condesa)


#Unimos solo al Poligono Condesa
aux <- left_join(x = condesa,y = cdmx,by = 'CVEGEO')

#ahora YA TENEMOS TODAS LAS VARIABLES DEMOGRÁFICAS POR CADA MANZANA
View(aux)

#Mapa población total por manzana
leaflet(aux) %>%
  addPolygons(popup = ~as.character(paste("Población:",POBTOT))) %>% 
  addProviderTiles(providers$CartoDB.VoyagerLabelsUnder)













#######################################################################################
#############  Mapa

#Datos sobre cafeterías de la competencia
cafeteria <- read_excel("cafeterias_location.xlsx")

#Primero observamos los datos sobre las cafeterias
leaflet(data = cafeteria) %>% addTiles() %>%
  addMarkers(~longitud, ~latitud) %>% 
  addProviderTiles(providers$CartoDB.VoyagerLabelsUnder)
#Observa que en el parámetros data = debes escribir el nombre de la BD
#Observa que en addMarkers debes poner cómo están escritas las variables de Latitud, Longitud


#Existe una forma más eficiente para visualizar puntos, en lugar de addMarkers
leaflet(data = cafeteria) %>% addTiles() %>%
  addCircles(~longitud, ~latitud) %>% 
  addProviderTiles(providers$CartoDB.VoyagerLabelsUnder) #Además es un formato más "ligero" 
#Observa que en lugar de addMarkers dice addCircles
#¿Cuál es el efecto de cambiar esta línea del código?



#######################################################################################
#############  Pregunta de negocio:

#¿En dónde abrirías tu cafetería en la Condesa, si te interesa estar
  #lejos de la competencia, pero en un lugar en donde vivan muchas personas?...


#El mapa anterior nos mostró la ubicación de las cafeterías de la Competencia...
  #Ahora veamos en DÓNDE VIVEN LAS PERSONAS:
  #...

#Personas por manzana (variable POBTOT según el Censo)
leaflet(aux) %>%
  addPolygons(popup = ~as.character(POBTOT)) %>% 
  addProviderTiles(providers$CartoDB.VoyagerLabelsUnder)
  

#Pregunta...¿Qué sucede al darle click a cada manzana?...
    #¿Qué es este número? ¿Cómo podrías modificarlo?

#Por ejemplo, si nos interesaría saber el número de viviendas con internet
#Viviendas con internet
leaflet(aux) %>%
  addPolygons(popup = ~as.character(VPH_INTER)) %>% 
  addProviderTiles(providers$CartoDB.VoyagerLabelsUnder)
  
  #Así podrías modificar con todas las variables de tu tabla aux...


#Pregunta: ¿En qué manzanas viven más personas?...
leaflet(aux) %>%
  addPolygons(popup = ~as.character(POBTOT)) %>% 
  addProviderTiles(providers$CartoDB.VoyagerLabelsUnder)

#¿Tienes que dar click a todas las manzanas?
  #Eso sería poco práctico y poco preciso...




#Podemos visualizar con un tono de color, entre más personas, más intensidad

#Convertimos en una variable numérica (POBTOT)
aux$POBTOT <- as.numeric(aux$POBTOT)

#Etiquetas y colores
pal <- colorQuantile("YlGn", NULL, n = 5) #Tono de colores

state_popup <- paste0("Total de personas en esta manzana: ", 
                      aux$POBTOT)

#Personas por manzana - clorophet - mapa de calor
leaflet(data = aux) %>%
  addProviderTiles("CartoDB.Positron") %>%
  addPolygons(fillColor = ~pal(POBTOT), 
              fillOpacity = 0.8, 
              color = "#BDBDC3", 
              weight = 1, 
              popup = state_popup) %>% 
  addProviderTiles(providers$CartoDB.VoyagerLabelsUnder)

#Pregunta: ¿En dónde viven más personas?...¿En dónde colocarías tu cafetería?...



#Pero falta visualizar la competencia...
leaflet() %>%
  addProviderTiles("CartoDB.Positron") %>%
  #Agrego los polígonos de las manzanas
  addPolygons(
    data = aux,
    fillColor = ~pal(POBTOT),
    fillOpacity = 0.8,
    color = "#BDBDC3",
    weight = 1,
    popup = state_popup
  ) %>%
  #Agrego la ubicación de las cafeterías competencia
  addCircleMarkers(
    data = cafeteria,
    lng = ~longitud,
    lat = ~latitud,
    radius = 3,
    color = "blue",
    fillColor = "blue",
    fillOpacity = 1,
    stroke = TRUE,
    weight = 2,
    label = ~Nombre
  )





























######################################################################################################
######################################################################################################
########################     Voronoi           #######################################################
######################################################################################################
######################################################################################################

#Haremos una segmentación Voronoi con la ubicación de escuelas...
#Pero podrías hacerlo con la ubicación de algunas sucursales etc...

#Cargamos datos sobre la ubicación de escuelas 

#Escuelas
esc <- read_csv("escuelas.csv")

esc


#Para crear una segmentación Voronoi utilizamos los datos sobre escuelas
leaflet(data = esc) %>% addTiles() %>%
  addCircles(~longitud, ~latitud) %>% 
  addProviderTiles(providers$CartoDB.VoyagerLabelsUnder)

#Ponemos unique() porque hay algunos puntos repetidos y marca error la función de Voronoi
esc_aux <- select(esc,latitud,longitud) %>% unique()

#Partición Voronoi en ggplot() con las escuelas en la CDMX
ggplot(data = esc_aux,aes(latitud,longitud)) +
  stat_voronoi(geom="path") +
  geom_point()
#Nota que las líneas anteriores sólo son una gráfica en ggplot()...


#Para generar un objeto espacial de Voronoi puedes utilizar una funcion de ggvoronoi()
vor_diag <- voronoi_polygon(esc_aux,x="latitud",y="longitud")

#Veamos que se parece a la info cuando recibimos un shapefile...
vor_diag
  #¿Qué la hace falta?
  #¿CRS? ¿Qué significa?

#Y puedes guardarlo como un shapefile
#GRAN FUNCIONALIDAD...



#####################################################################
#####################################################################
#####################################################################
###Imagina el siguiente problema...

#1. Tienes el shapefile de la segmentación Voronoi de las escuelas...

#2. Si además tienes la ubicación del domicilio de los alumnos...

#3. ¿Cómo determinar cuál es la escuela más cercana a su domicilio?
#Reflexiona y concluye que tenemos al menos 2 opciones...
#¿Cuáles son?








######################################################################################################
######################################################################################################
########################     Heatmap           #######################################################
######################################################################################################
######################################################################################################

#Cargamos datos sobre la ubicación de escuelas 


#Escuelas
esc <- read_csv("escuelas.csv")

esc



#Primero observamos los datos sobre las escuelas
leaflet(data = esc) %>% addTiles() %>%
  addCircles(~longitud, ~latitud)  %>% 
  addProviderTiles(providers$CartoDB.VoyagerLabelsUnder)

#¿En dónde se concentra la mayor parte de las escuelas?...
#¿Que observamos?:
#...










#Las escuelas están dispersas pero se nota una concentración sobre el centro y norte de la cdmx
#Forman muchos mini-grupos (de 2 escuelas)
#Estan dispersas desde el punto de vista espacial


#Creamos un heatmap()...

#Utilizamos un radio inicial de 10 metros
esc %>%
  leaflet() %>% 
  addTiles() %>% 
  addProviderTiles(providers$CartoDB.VoyagerLabelsUnder) %>% 
  setView(mean(esc$longitud), mean(esc$latitud), 12) %>%
  addHeatmap(
    lng = ~longitud,
    lat = ~latitud,
    radius = 20,
    blur = 8,
    max = 1
  )

#¿Por qué crees que se ve así?..
#O sea, tan "disperso" o "poco concentrado" espacialmente...

#Modifica los parámetros:
#radius = 35, qué tan grande es cada punto de influencia
#blur = 25, qué tan suavizada queda la concentración
#zoom = 12, acercamos el mapa para que las diferencias espaciales se aprecien mejor














