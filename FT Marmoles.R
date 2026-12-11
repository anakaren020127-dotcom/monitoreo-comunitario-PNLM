Los Marmoles Tesis###############################################################################

# Cargar paquete
library(camtrapR)

#Para verificar que exiftool esta en el directorio correcto se utiliza:

Sys.which("exiftool")
###Organización y manejo de las fotos################################################################################################################################
#Para leer el archivo con la información de ubicación y actividad de las cámaras:

Estaciones <- read.csv ("TPNLM1.csv", header = TRUE)


Estaciones

#Se crea una carpeta principal en la cual estarán todas las fotos clasificadas por número o nombre de cámara, para esto primero se especifica el directorio y el
#nombre de la carpeta:

Tmarmoles <- file.path("Tmarmoles")
#Cada usuario deberá crear la ruta de lectura de datos y directorio de trabajo que más le convenga, una forma fácil de trabajo es creando un proyecto en R. 
#Después se crea la carpeta principal con las subcarpetas de cada cámara con la función:

Tmarmoles <- createStationFolders(inDir = Tmarmoles, stations = as.character(Estaciones$Station), createinDir = TRUE)

#Una vez creada la carpeta principal, se arrastran las fotos de cada memoria SD a las subcarpetas con el número de cámara correspondiente.
#Después de esto se debe verificar que la fecha y hora sean correctos.

# La clasificación de especies se puede hacer de 2 formas, la primera es mediante un editor de imágenes cómo DigiKam.
# La segunda es al crear subcarpetas con los nombres de cada especie o nombres comunes dentro de cada carpeta de estación:
# Crea un objeto con el nombre común de cada especie:

especies_Marmoles <- c("Aves", "Roedor", "Bassariscus astutus", "Bos taurus", "Canis latrans", "Canis lupus familiaris","Conepatus leuconotus", "Dasypus novemcinctus", 
                       "Didelphis virginiana", "Neogale frenata", "Equus caballus", "Felis catus", "Homo sapiens", "Leopardus wiedii", "Lynx rufus", 
                       "Mephitis macroura", " Sciurus deppei", "Odocoileus virginianus", "Panthera onca", "Pecari tajacu", "Puma concolor", "Procyon lotor", 
                       "Sciurus aureogaster", "Spilogale gracilis", "Sylvilagus cunicularius", "Urocyon cinereoargenteus", "Ovis aries", "Sciurus oculatus")

# se crean las subcarpetas con la siguiente función:

createSpeciesFolders(inDir = Tmarmoles, species = especies_Marmoles, hasCameraFolders = FALSE, removeFolders = FALSE)

# Una vez creadas las subcarpetas, las fotos son arrastradas de acuerdo a la especie correspondiente.
####Extracción de metadatos#####################################################################################################################################

# Cuando se trabaja con especies que pueden ser identificadas individualmente es necesario clasificar las fotos a traves de subcarpetas dentro de las carpetas
# de cada especie o etiquetas.Dentro de cada carpeta de estación se deben crear manualmente o en camtrapR subcarpetas con el número de individuos que se han
# identificado y arrastrar las fotos de cada individuo a la carpeta correspondiente.

# Una vez organizadas se pueden crear tablas con la información de cada foto por especie e individuos.
# Para crear las tablas por especie se utiliza la función:

install.packages("exiftoolr")
library("exiftoolr")

system("exiftool -ver")
tabla_Marmoles <- recordTable(inDir = "D:\\Tmarmoles", IDfrom = "directory", timeZone = "America/Mexico_City", writecsv = FALSE)

tabla_Marmoles
# Para obtener la tabla solo con los registros independientes se deben agregar otros datos a la función:

tabla_Marmoles_independientes <- recordTable(inDir = "D:\\Tmarmoles", IDfrom = "directory", minDeltaTime = 60, deltaTimeComparedTo = "lastRecord",
                                             timeZone = "America/Mexico_City")

tabla_Marmoles_independientes
#Las tablas pueden ser guardadas en formato .cvs y leídas posteriormente en camptrapR con las siguientes funciones y se visualiza:

write.csv(tabla_Marmoles, "tabla Marmoles.csv")
write.csv(tabla_Marmoles_independientes, "tabla Marmoles independientes.csv")
read.csv("tabla Marmoles.csv", header = T)
read.csv("tabla Marmoles independientes.csv", header = T)

#Para crear las tablas con la información de cada individuo, se utiliza el objeto creado anteriormente con la dirección de la carpeta "venado" como:

#Con los objetos creados por especie

tabla_Odocoileus_virginianus_individuos <- recordTableIndividual(inDir = Odocoileus_virginianus, IDfrom = "directory", minDeltaTime = 60, 
                                                                 deltaTimeComparedTo = "lastIndependentRecord", metadataIDTag = "individuo", 
                                                                 hasStationFolders = TRUE, timeZone = "America/Mexico_City")

tabla_Panthera_onca_individuos <- recordTableIndividual(inDir = fotos_Panthera_onca_Marmoles, IDfrom = "directory", minDeltaTime = 60, 
                                                        deltaTimeComparedTo = "lastIndependentRecord", metadataIDTag = "individuo", 
                                                        hasStationFolders = TRUE, timeZone = "America/Mexico_City")

tabla_Pecari_tajacu_individuos <- recordTableIndividual(inDir = fotos_Pecari_tajacu_Marmoles, IDfrom = "directory", minDeltaTime = 60, 
                                                        deltaTimeComparedTo = "lastIndependentRecord", metadataIDTag = "individuo", 
                                                        hasStationFolders = TRUE, timeZone = "America/Mexico_City")

tabla_Procyon_lotor_individuos <- recordTableIndividual(inDir = fotos_Procyon_lotor_Marmoles, IDfrom = "directory", minDeltaTime = 60, 
                                                        deltaTimeComparedTo = "lastIndependentRecord", metadataIDTag = "individuo", 
                                                        hasStationFolders = TRUE, timeZone = "America/Mexico_City")

# En "metadataIDTag" se debe poner el nombre que identifica a la carpeta de cada individuo.
# La tabla creada se puede guardar con la siguiente función y se puede visualizar:

write.csv(tabla_Odocoileus_virginianus_individuos, "tabla venado.csv")

write.csv(tabla_Panthera_onca_individuos, "tabla jaguar.csv")

write.csv(tabla_Pecari_tajacu_individuos, "tabla pecari.csv")

write.csv(tabla_Procyon_lotor_individuos, "tabla mapache.csv")

####Exploración y visualización de datos##########################################################################################################################

# Para crear el mapa de riqueza de especies por estación:

mapa_riqueza_estacion <- detectionMaps(CTtable = actividad_de_estaciones, recordTable = tabla_Marmoles_independientes, Xcol = "X", Ycol = "Y", 
                                       stationCol= "Station", speciesCol = "Species", printLabels = TRUE, richnessPlot = TRUE, speciesPlots = FALSE, 
                                       addLegend = TRUE)

# Para conocer el número de registros de una especie por estación:

mapa_venado <- detectionMaps(CTtable = actividad_de_estaciones, recordTable = tabla_Marmoles_independientes, Xcol = "X", Ycol = "Y", 
                             stationCol = "Station", speciesCol = "Species", speciesToShow = "Odocoileus virginianus", printLabels = TRUE, richnessPlot = FALSE,  
                             speciesPlots = TRUE, addLegend = TRUE)

mapa_jaguar <- detectionMaps(CTtable = actividad_de_estaciones, recordTable = tabla_Marmoles_independientes, Xcol = "X", Ycol = "Y", 
                             stationCol = "Station", speciesCol = "Species", speciesToShow = "Panthera onca", printLabels = TRUE, richnessPlot = FALSE,  
                             speciesPlots = TRUE, addLegend = TRUE)

mapa_pecari <- detectionMaps(CTtable = actividad_de_estaciones, recordTable = tabla_Marmoles_independientes, Xcol = "X", Ycol = "Y", 
                             stationCol = "Station", speciesCol = "Species", speciesToShow = "Pecari tajacu", printLabels = TRUE, richnessPlot = FALSE,  
                             speciesPlots = TRUE, addLegend = TRUE)

mapa_mapache <- detectionMaps(CTtable = actividad_de_estaciones, recordTable = tabla_Marmoles_independientes, Xcol = "X", Ycol = "Y", 
                              stationCol = "Station", speciesCol = "Species", speciesToShow = "Procyon lotor", printLabels = TRUE, richnessPlot = FALSE,  
                              speciesPlots = TRUE, addLegend = TRUE)

#Para estimar la actividad de las especies, se emplea la densidad kernel:

activityDensity(recordTable = tabla_Marmoles_independientes, species = Odocoileus_virginianus, extend = NULL, xlab = "Hora", ylab = "Densidad", bty = "L")

activityDensity(recordTable = tabla_Marmoles_independientes, species = Panthera_onca, extend = NULL, xlab = "Hora", ylab = "Densidad", bty = "L")

activityDensity(recordTable = tabla_Marmoles_independientes, species = Pecari_tajacu, extend = NULL, xlab = "Hora", ylab = "Densidad", bty = "L")

activityDensity(recordTable = tabla_Marmoles_independientes, species = Procyon_lotor, extend = NULL, xlab = "Hora", ylab = "Densidad", bty = "L")

# Para comparar la actividad de 2 especies, se puede emplear la función:
install.packages("overlap")
library(overlap)


activityOverlap(recordTable =tabla_Marmoles_independientes, speciesA = Odocoileus_virginianus, speciesB = Panthera_onca, writePNG = FALSE, plotR = TRUE, addLegend = TRUE,
                legendPosition = "topright", linecol = c("black", "gray"), linewidth = c(3,3), add.rug = TRUE, xlab = "Hora", ylab = "Densidad")

activityOverlap(recordTable =tabla_Marmoles_independientes, speciesA = Pecari_tajacu, speciesB = Panthera_onca, writePNG = FALSE, plotR = TRUE, addLegend = TRUE,
                legendPosition = "topright", linecol = c("black", "gray"), linewidth = c(3,3), add.rug = TRUE, xlab = "Hora", ylab = "Densidad")

activityOverlap(recordTable =tabla_Marmoles_independientes, speciesA = Procyon_lotor, speciesB = Panthera_onca, writePNG = FALSE, plotR = TRUE, addLegend = TRUE,
                legendPosition = "topright", linecol = c("black", "gray"), linewidth = c(3,3), add.rug = TRUE, xlab = "Hora", ylab = "Densidad")

activityOverlap(recordTable =tabla_Marmoles_independientes, speciesA = Puma_concolor, speciesB = Panthera_onca, writePNG = FALSE, plotR = TRUE, addLegend = TRUE,
                legendPosition = "topright", linecol = c("black", "gray"), linewidth = c(3,3), add.rug = TRUE, xlab = "Hora", ylab = "Densidad")
