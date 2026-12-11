# =====================================================
# 1. PAQUETES
# =====================================================

library(overlap)
library(tidyverse)
library(lubridate)
library(suntools)
library(sp)

# =====================================================
# 2. LEER LA BASE ACTUALIZADA
# =====================================================

datos <- read.csv(
  "Registros_independientes_RyM.csv",
  stringsAsFactors = FALSE
)

# =====================================================
# 3. REVISAR LA ESTRUCTURA
# =====================================================

names(datos)
str(datos)

head(datos[, c("Date", "Time", "Species")])

# Revisar fechas y horas faltantes
sum(is.na(datos$Date))
sum(is.na(datos$Time))
sum(is.na(datos$Species))

# Revisar registros por especie
table(datos$Species)

# Limpiar espacios al inicio y al final
datos <- datos %>%
  mutate(
    Species = trimws(Species),
    Date = trimws(Date),
    Time = trimws(Time)
  )

# Volver a contar las especies
table(datos$Species)

# Revisar los registros sin fecha u hora
datos %>%
  filter(is.na(Date) | is.na(Time)) %>%
  select(Station, Species, Date, Time, FileName)

jaguar <- datos %>%
  filter(Species == "Panthera onca")

nrow(jaguar)

jaguar %>%
  select(Station, Date, Time, DateTime, FileName)

Corregir hora y fecha 

datos <- datos %>%
  mutate(
    DateTime = as.POSIXct(
      paste(Date, Time),
      format = "%d/%m/%Y %H:%M:%S",
      tz = "America/Mexico_City"
    )
  )

# Comprobar fechas y horas
sum(is.na(datos$DateTime))

# Revisar los registros del jaguar
jaguar <- datos %>%
  filter(Species == "Panthera onca")

jaguar %>%
  select(Date, Time, DateTime)

Convertir horas a radianes 

jaguar <- jaguar %>%
  mutate(
    hora_decimal = hour(DateTime) +
      minute(DateTime)/60 +
      second(DateTime)/3600,
    
    time_rad = hora_decimal * 2 * pi / 24
  )
Checar cuales son los 50 registros sin hora y fecha

datos %>%
  filter(is.na(DateTime)) %>%
  count(Species, sort = TRUE)
datos %>%
  filter(is.na(DateTime)) %>%
  select(Station, Species, Date, Time, DateTime, FileName)

Por qué aumentaron

# Registros que tienen fecha y hora, pero no pudieron convertirse
datos %>%
  filter(
    is.na(DateTime),
    !is.na(Date),
    !is.na(Time)
  ) %>%
  select(Station, Species, Date, Time, FileName)

Incorporar las coordenadas a los registros del jaguar

estaciones <- read.csv(
  "TPNLM1.csv",
  stringsAsFactors = FALSE
)

estaciones$Station <- trimws(estaciones$Station)

unique(jaguar$Station)

setdiff(
  unique(jaguar$Station),
  estaciones$Station
)

Convertir utm a wgs84

library(sf)
library(sp)

# Unir las coordenadas con los registros del jaguar
jaguar_geo <- jaguar %>%
  left_join(
    estaciones %>% select(Station, UTM_X, UTM_Y),
    by = "Station"
  )

# Comprobar coordenadas faltantes
sum(is.na(jaguar_geo$UTM_X))
sum(is.na(jaguar_geo$UTM_Y))

# Convertir de UTM 14N a WGS84
jaguar_sf <- st_as_sf(
  jaguar_geo,
  coords = c("UTM_X", "UTM_Y"),
  crs = 32614
)

jaguar_sf <- st_transform(jaguar_sf, 4326)

# Extraer longitud y latitud
coordenadas <- st_coordinates(jaguar_sf)

# Crear objeto SpatialPoints
Coords <- SpatialPoints(
  coordenadas,
  proj4string = CRS("+proj=longlat +datum=WGS84")
)

Aplicar suntime a los registros

# Preparar fechas
Fechas <- as.POSIXct(
  as.Date(jaguar_geo$DateTime, tz = "America/Mexico_City"),
  tz = "America/Mexico_City"
)

# Aplicar sunTime
jaguar_geo$HoraSolar <- overlap::sunTime(
  clockTime = jaguar$time_rad,
  Dates = Fechas,
  Coords = Coords
)

Clasificar los registros como diurnos o nocturnos

jaguar_geo$Periodo <- ifelse(
  jaguar_geo$HoraSolar < pi/2 |
    jaguar_geo$HoraSolar > 3*pi/2,
  "Noche",
  "Día"
)

# Contar registros
table(jaguar_geo$Periodo)

# Calcular porcentajes
prop.table(table(jaguar_geo$Periodo)) * 100

Tabla para revisar cada foto

tabla_jaguar_solar <- jaguar_geo %>%
  st_drop_geometry() %>%
  select(
    Station,
    Date,
    Time,
    HoraSolar,
    Periodo,
    FileName
  )

tabla_jaguar_solar

write.csv(
  tabla_jaguar_solar,
  "Clasificacion_solar_jaguar.csv",
  row.names = FALSE
)


Ahora si los overlap, primero preparar la base para los 4


library(dplyr)
library(lubridate)
library(overlap)

# Normalizar los campos
datos <- datos %>%
  mutate(
    Species = trimws(as.character(Species)),
    Time = trimws(as.character(Time))
  )

# Convertir las horas y expresarlas en radianes
datos <- datos %>%
  mutate(
    hora = hms(Time),
    hora_decimal = hour(hora) +
      minute(hora) / 60 +
      second(hora) / 3600,
    time_rad = hora_decimal * 2 * pi / 24
  )

# Revisar cuántos registros válidos tiene cada especie
datos %>%
  filter(
    !is.na(Species),
    Species != "",
    !is.na(time_rad)
  ) %>%
  count(Species, sort = TRUE)

Comprovar los registros excluidos 


especies_overlap <- c(
  "Panthera onca",
  "Odocoileus virginianus",
  "Pecari tajacu",
  "Procyon lotor",
  "Puma concolor"
)

# Resumen de registros válidos y no válidos
revision_horas <- datos %>%
  filter(Species %in% especies_overlap) %>%
  group_by(Species) %>%
  summarise(
    registros_totales = n(),
    horas_validas = sum(!is.na(time_rad)),
    horas_no_validas = sum(is.na(time_rad)),
    .groups = "drop"
  )

revision_horas


datos %>%
  filter(
    Species %in% especies_overlap,
    is.na(time_rad)
  ) %>%
  select(Station, Species, Date, Time, FileName)


Imágenes, calculos e intervalos


packageVersion("overlap")

args(overlap::bootstrap)

args(overlap::bootCI)

args(overlap::overlapEst)

args(overlap::overlapPlot)

#Primer prueba con venado


# Extraer las horas de ambas especies
jaguar_h <- datos %>%
  filter(
    Species == "Panthera onca",
    !is.na(time_rad)
  ) %>%
  pull(time_rad)

venado_h <- datos %>%
  filter(
    Species == "Odocoileus virginianus",
    !is.na(time_rad)
  ) %>%
  pull(time_rad)

# Calcular Delta
delta_venado <- overlapEst(
  jaguar_h,
  venado_h,
  type = "Dhat1"
)

# Bootstrap suavizado
set.seed(2026)

boots_venado <- bootstrap(
  jaguar_h,
  venado_h,
  nb = 10000,
  smooth = TRUE,
  type = "Dhat1",
  cores = 1
)

# Calcular IC del 95 %
ic_venado <- bootCI(
  t0 = delta_venado,
  bt = boots_venado,
  conf = 0.95
)

# Mostrar resultados
delta_venado
ic_venado

# Extraer el intervalo basic0
ic_venado["basic0", ]


# Ahora si las 4 especies


# ==========================================
# TRASLAPE DE ACTIVIDAD: JAGUAR Y MAMÍFEROS
# ==========================================

# Comparaciones
pares <- list(
  "Jaguar_Venado" = "Odocoileus virginianus",
  "Jaguar_Pecari" = "Pecari tajacu",
  "Jaguar_Mapache" = "Procyon lotor",
  "Jaguar_Puma" = "Puma concolor"
)

# Nombres para las gráficas
nombre_especie <- c(
  "Panthera onca" = "Jaguar",
  "Odocoileus virginianus" = "Venado cola blanca",
  "Pecari tajacu" = "Pecari de collar",
  "Procyon lotor" = "Mapache",
  "Puma concolor" = "Puma"
)

# Crear carpeta
dir.create(
  "Overlaps_actualizados",
  showWarnings = FALSE
)

# Tabla para almacenar resultados
resultados_overlap <- data.frame()

# Fijar semilla
set.seed(2026)

# ==========================================
# CICLO DE LAS CUATRO COMPARACIONES
# ==========================================

for (nombre in names(pares)) {
  
  otra_especie <- pares[[nombre]]
  
  # Extraer registros horarios
  jaguar_h <- datos %>%
    filter(
      Species == "Panthera onca",
      !is.na(time_rad)
    ) %>%
    pull(time_rad)
  
  especie_h <- datos %>%
    filter(
      Species == otra_especie,
      !is.na(time_rad)
    ) %>%
    pull(time_rad)
  
  # Estimador puntual
  delta <- overlapEst(
    jaguar_h,
    especie_h,
    type = "Dhat1"
  )
  
  # Bootstrap suavizado
  boots <- bootstrap(
    jaguar_h,
    especie_h,
    nb = 10000,
    smooth = TRUE,
    type = "Dhat1",
    cores = 1
  )
  
  # Intervalo de confianza del 95 %
  ic <- bootCI(
    t0 = delta,
    bt = boots,
    conf = 0.95
  )
  
  # Extraer límites basic0
  ic_inferior <- ic["basic0", "lower"]
  ic_superior <- ic["basic0", "upper"]
  
  # Valor de Delta
  valor_delta <- as.numeric(delta)
  
  # Anotación
  etiqueta_delta <- sprintf(
    "Δ = %.2f (IC 95%%: %.2f–%.2f)",
    valor_delta,
    ic_inferior,
    ic_superior
  )
  
  # Guardar resultados
  resultados_overlap <- rbind(
    resultados_overlap,
    data.frame(
      Comparacion = nombre,
      n_jaguar = length(jaguar_h),
      n_otra_especie = length(especie_h),
      Delta = valor_delta,
      IC_inferior = as.numeric(ic_inferior),
      IC_superior = as.numeric(ic_superior),
      Bootstrap_validos = sum(is.finite(boots))
    )
  )
  
  # ========================================
  # GENERAR GRÁFICA
  # ========================================
  
  png(
    filename = file.path(
      "Overlaps_actualizados",
      paste0(nombre, ".png")
    ),
    width = 2400,
    height = 1800,
    res = 300
  )
  
  # Márgenes: espacio inferior para leyenda
  par(
    mar = c(8, 5, 5, 2) + 0.1,
    xpd = NA
  )
  
  # Curvas de actividad
  overlapPlot(
    jaguar_h,
    especie_h,
    type = "Dhat1",
    xscale = 24,
    xcenter = "noon",
    linetype = c(1, 2),
    linecol = c("black", "blue"),
    linewidth = c(2, 2),
    olapcol = "grey85",
    main = paste(
      "Traslape de actividad:",
      nombre_especie["Panthera onca"],
      "y",
      nombre_especie[otra_especie]
    ),
    xlab = "Hora del día",
    ylab = "Densidad"
  )
  
  # Anotación de Delta e IC
  mtext(
    etiqueta_delta,
    side = 3,
    line = 1,
    adj = 0,
    cex = 1
  )
  
  # Leyenda fuera del área de las curvas
  legend(
    "bottom",
    inset = c(0, -0.35),
    horiz = TRUE,
    legend = c(
      nombre_especie["Panthera onca"],
      nombre_especie[otra_especie]
    ),
    col = c("black", "blue"),
    lty = c(1, 2),
    lwd = 2,
    bty = "n",
    cex = 1.1
  )
  
  dev.off()
  
  # Mostrar avance
  cat(
    "\nComparación:", nombre,
    "\nDelta:", round(valor_delta, 4),
    "\nIC 95%:",
    round(ic_inferior, 4), "-",
    round(ic_superior, 4),
    "\n"
  )
}

# ==========================================
# EXPORTAR RESULTADOS
# ==========================================

print(resultados_overlap)

write.csv(
  resultados_overlap,
  "Overlaps_actualizados/Resultados_overlap_IC95.csv",
  row.names = FALSE
)
