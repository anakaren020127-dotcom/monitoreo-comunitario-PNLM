Nueva tabla
# Cargar paquete
library(camtrapR)

#Para verificar que exiftool esta en el directorio correcto se utiliza:

Sys.which("exiftool")

tabla_Marmoles_mod

library(dplyr)
library(lubridate)
Tmarmoles <- read.csv("tabla Marmoles mod.csv", stringsAsFactors = FALSE)
Tmarmoles <- Tmarmoles %>%
  mutate(
    datetime = as.POSIXct(
      paste(Date, Time),
      format = "%d-%m-%Y %H:%M:%S",
      tz = "America/Mexico_City"
    )
  )

Tmarmoles <- Tmarmoles %>%
  arrange(Station, Species, datetime)
intervalo <- 60 * 60  # segundos
eventos_indep <- Tmarmoles %>%
  group_by(Station, Species) %>%
  mutate(
    dif_tiempo = as.numeric(difftime(datetime, lag(datetime), units = "secs")),
    evento_indep = ifelse(
      is.na(dif_tiempo) | dif_tiempo > intervalo,
      1, 0
    )
  ) %>%
  filter(evento_indep == 1) %>%
  ungroup()
write.csv(eventos_indep, "eventos_independientes_Marmolesmod.csv", row.names = FALSE)
read.csv("eventos_independientes_Marmolesmod.csv", header = T)
*******************************************************************************************
Riqueza de Especies

# Para conocer el número de registros de una especie por estación:
riqueza <- Registros_independientes_RyM %>%
  distinct(Species) %>%
  nrow()
riqueza_Station <- eventos_indep %>%
  group_by(Station) %>%
  summarise(Riqueza = n_distinct(Species))
riqueza_Station
write.csv(riqueza_Station,
          "riqueza_por_estacion.csv",
          row.names = FALSE)


# Para crear el mapa de riqueza de especies por estación:

*****unir riqueza con coodenadas
riqueza_camara <- read.csv("riqueza_por_estacion.csv")
TPNLM1 <- read.csv("TPNLM1.csv")

ls()
library(dplyr)

colSums(is.na(mapa_riqueza))
sum(is.na(mapa_riqueza$UTM_X))
sum(is.na(mapa_riqueza$UTM_Y))
setdiff(riqueza_camara$Station, TPNLM1$Station)
riqueza_camara$Station <- trimws(riqueza_camara$Station)
TPNLM1$Station <- trimws(TPNLM1$Station)
mapa_riqueza <- left_join(
  riqueza_camara,
  TPNLM1,
  by = "Station"
)
mapa_riqueza <- mapa_riqueza %>%
  filter(!is.na(UTM_X) & !is.na(UTM_Y))

mapa_riqueza_sf <- st_as_sf(
  mapa_riqueza,
  coords = c("UTM_X", "UTM_Y"),
  crs = 32614
)
ls()
library(sf)
library(ggplot2)
ggplot(mapa_riqueza_sf) +
  geom_sf(aes(size = Riqueza, color = Riqueza)) +
  labs(
    title = "Mapa de riqueza por estación",
    color = "Riqueza",
    size = "Riqueza"
  ) +
  theme_minimal()


***** Guardar mapa y tabla 
  
mapa_riqueza_sf <- st_transform(mapa_riqueza_sf, crs = 4326)
ggsave("Mapa_riqueza.png", width = 8, height = 6, dpi = 300)
write.csv(st_drop_geometry(mapa_riqueza_sf),
          "tabla_riqueza_con_coord.csv",
          row.names = FALSE)



#Para estimar la actividad de las especies, se emplea la densidad kernel:

activityDensity(recordTable = eventos_independientes_Marmolesmos.cvs, species = Odocoileus_virginianus, extend = NULL, xlab = "Hora", ylab = "Densidad", bty = "L")

activityDensity(recordTable = tabla_Marmoles_independientes, species = Panthera_onca, extend = NULL, xlab = "Hora", ylab = "Densidad", bty = "L")

activityDensity(recordTable = tabla_Marmoles_independientes, species = Pecari_tajacu, extend = NULL, xlab = "Hora", ylab = "Densidad", bty = "L")

activityDensity(recordTable = tabla_Marmoles_independientes, species = Procyon_lotor, extend = NULL, xlab = "Hora", ylab = "Densidad", bty = "L")



# Para comparar la actividad de 2 especies, se puede emplear la función:
getwd()
tabla_overlap <- read.csv("Registros_independientes_RyM.csv")

install.packages("overlap")
library(overlap)
********Unir columnas de fecha y hora 

head(tabla_overlap$Date)
head(tabla_overlap$Time)
tabla_overlap$DateTime <- as.POSIXct(
  paste(tabla_overlap$Date, tabla_overlap$Time),
  format = "%d/%m/%Y %H:%M:%S",
  tz = "UTC"
)
str(tabla_overlap$DateTime)
sum(is.na(tabla_overlap$DateTime))
tabla_overlap$DateTime <- as.POSIXct(
  paste(tabla_overlap$Date, tabla_overlap$Time),
  format = "%d/%m/%Y %H:%M",
  tz = "UTC"
)
activityOverlap(
  recordTable = tabla_overlap,
  speciesA = "Odocoileus virginianus",
  speciesB = "Panthera onca",
  speciesCol = "Species",
  recordDateTimeCol = "DateTime"
)
tabla_overlap$DateTime <- as.POSIXct(
  paste(tabla_overlap$Date, tabla_overlap$Time),
  format = "%d/%m/%Y %H:%M:%S",
  tz = "UTC"
)
sum(is.na(tabla_overlap$DateTime))
tabla_overlap <- tabla_overlap[complete.cases(tabla_overlap$DateTime), ]
sum(is.na(tabla_overlap$DateTime))
sum(is.na(tabla_overlap$Species))
tabla_overlap <- tabla_overlap[complete.cases(tabla_overlap$Species), ]
activityOverlap(
  recordTable = tabla_overlap,
  speciesA = "Odocoileus virginianus",
  speciesB = "Panthera onca",
  speciesCol = "Species",
  recordDateTimeCol = "DateTime",
  writePNG = FALSE,
  plotR = TRUE,
  addLegend = TRUE,
  legendPosition = "topright",
  linecol = c("black", "gray"),
  linewidth = c(3,3),
  add.rug = TRUE,
  xlab = "Hora",
  ylab = "Densidad"
)
png("Overlap_Ov_Po.png", width = 2000, height = 2000, res = 300)

activityOverlap(
  recordTable = tabla_overlap,
  speciesA = "Odocoileus virginianus",
  speciesB = "Panthera onca",
  speciesCol = "Species",
  recordDateTimeCol = "DateTime",
  writePNG = FALSE,
  plotR = TRUE,
  addLegend = TRUE,
  legendPosition = "topright",
  linecol = c("black", "gray"),
  linewidth = c(3,3),
  add.rug = TRUE,
  xlab = "Hora",
  ylab = "Densidad"
)

dev.off()

png("Overlap_Pt_Po.png", width = 2000, height = 2000, res = 300)

Jaguar con pecari 

activityOverlap(
  recordTable = tabla_overlap,
  speciesA = "Pecari tajacu",
  speciesB = "Panthera onca",
  speciesCol = "Species",
  recordDateTimeCol = "DateTime",
  plotR = TRUE,
  addLegend = TRUE,
  legendPosition = "topright",
  xlab = "Hora",
  ylab = "Densidad"
)

dev.off()
delta_Pt_Po <- activityOverlap(
  recordTable = tabla_overlap,
  speciesA = "Pecari tajacu",
  speciesB = "Panthera onca",
  speciesCol = "Species",
  recordDateTimeCol = "DateTime",
  plotR = FALSE
)
Jaguar con mapache
png("Overlap_Pl_Po.png", width = 2000, height = 2000, res = 300)

activityOverlap(
  recordTable = tabla_overlap,
  speciesA = "Procyon lotor",
  speciesB = "Panthera onca",
  speciesCol = "Species",
  recordDateTimeCol = "DateTime",
  plotR = TRUE,
  addLegend = TRUE,
  legendPosition = "topright",
  xlab = "Hora",
  ylab = "Densidad"
)

dev.off()
delta_Pl_Po <- activityOverlap(
  recordTable = tabla_overlap,
  speciesA = "Procyon lotor",
  speciesB = "Panthera onca",
  speciesCol = "Species",
  recordDateTimeCol = "DateTime",
  plotR = FALSE
)


Jaguar con puma 
png("Overlap_Pc_Po.png", width = 2000, height = 2000, res = 300)

activityOverlap(
  recordTable = tabla_overlap,
  speciesA = "Puma concolor",
  speciesB = "Panthera onca",
  speciesCol = "Species",
  recordDateTimeCol = "DateTime",
  plotR = TRUE,
  addLegend = TRUE,
  legendPosition = "topright",
  xlab = "Hora",
  ylab = "Densidad"
)

dev.off()
delta_Pc_Po <- activityOverlap(
  recordTable = tabla_overlap,
  speciesA = "Puma concolor",
  speciesB = "Panthera onca",
  speciesCol = "Species",
  recordDateTimeCol = "DateTime",
  plotR = FALSE
)

Guardar todos
tabla_deltas <- data.frame(
  Comparacion = c(
    "Pecari tajacu vs Panthera onca",
    "Procyon lotor vs Panthera onca",
    "Puma concolor vs Panthera onca"
  ),
  Delta = c(delta_Pt_Po, delta_Pl_Po, delta_Pc_Po)
)

write.csv(tabla_deltas, "Resumen_overlaps.csv", row.names = FALSE)

