Overlaps nuevos 


# =====================================================
# PAQUETES
# =====================================================

install.packages(c("overlap", "tidyverse", "lubridate"))

library(overlap)
library(tidyverse)
library(lubridate)

# =====================================================
# LEER ARCHIVO
# =====================================================

datos <- read.csv("Registros_independientes_RyM.csv")

# =====================================================
# PREPARAR HORAS
# =====================================================

datos$Time <- hms(datos$Time)

datos$time_rad <- (
  hour(datos$Time) +
    minute(datos$Time)/60 +
    second(datos$Time)/3600
) * 2 * pi / 24

# =====================================================
# FUNCIÓN PARA CALCULAR Y EXPORTAR OVERLAP
# =====================================================

calcular_overlap <- function(sp1, sp2, nombre_archivo){
  
  especie1 <- datos %>%
    filter(Species == sp1) %>%
    pull(time_rad)
  
  especie2 <- datos %>%
    filter(Species == sp2) %>%
    pull(time_rad)
  
  # Calcular overlap
  overlap <- overlapEst(especie1, especie2)
  
  print(paste("Overlap entre", sp1, "y", sp2))
  print(overlap)
  
  # Exportar imagen
  png(
    filename = nombre_archivo,
    width = 3000,
    height = 3000,
    res = 300
  )
  
  overlapPlot(
    especie1,
    especie2,
    main = paste(sp1, "vs", sp2),
    xscale = 24,
    linecol = c("black", "blue"),
    lwd = 3
  )
  
  legend(
    "topright",
    legend = c(sp1, sp2),
    col = c("black", "blue"),
    lwd = 3,
    bty = "n"
  )
  
  dev.off()
}

# =====================================================
# OVERLAPS
# =====================================================

# Panthera onca / Odocoileus virginianus
calcular_overlap(
  "Panthera onca",
  "Odocoileus virginianus",
  "Overlap_Panthera_Odocoileus.png"
)

# Panthera onca / Pecari tajacu
calcular_overlap(
  "Panthera onca",
  "Pecari tajacu",
  "Overlap_Panthera_Pecari.png"
)

# Panthera onca / Procyon lotor
calcular_overlap(
  "Panthera onca",
  "Procyon lotor",
  "Overlap_Panthera_Procyon.png"
)

# Panthera onca / Puma concolor
calcular_overlap(
  "Panthera onca",
  "Puma concolor",
  "Overlap_Pan_Puma.png"
)

# =====================================================
# VER ARCHIVOS GENERADOS
# =====================================================

list.files(pattern = "Overlap")

solucionar puma


calcular_overlap <- function(sp1, sp2, nombre_archivo){
  
  especie1 <- datos %>%
    filter(Species == sp1) %>%
    pull(time_rad)
  
  especie2 <- datos %>%
    filter(Species == sp2) %>%
    pull(time_rad)
  
  # Eliminar NA
  especie1 <- especie1[!is.na(especie1)]
  especie2 <- especie2[!is.na(especie2)]
  
  # Revisar cantidad mínima
  if(length(especie1) < 5 | length(especie2) < 5){
    
    print(paste(
      "Muy pocos registros para calcular overlap entre",
      sp1, "y", sp2
    ))
    
  } else {
    
    # Calcular overlap
    overlap <- overlapEst(especie1, especie2)
    
    print(paste("Overlap entre", sp1, "y", sp2))
    print(overlap)
    
    # Exportar imagen
    png(
      filename = nombre_archivo,
      width = 3000,
      height = 3000,
      res = 300
    )
    
    overlapPlot(
      especie1,
      especie2,
      main = paste(sp1, "vs", sp2),
      xscale = 24,
      linecol = c("black", "blue"),
      lwd = 3
    )
    
    legend(
      "topright",
      legend = c(sp1, sp2),
      col = c("black", "blue"),
      lwd = 3,
      bty = "n"
    )
    
    dev.off()
  }
}


Actividad alfa

calcular_overlap <- function(sp1, sp2, nombre_archivo){
  
  especie1 <- datos %>%
    filter(Species == sp1) %>%
    pull(time_rad)
  
  especie2 <- datos %>%
    filter(Species == sp2) %>%
    pull(time_rad)
  
  # Eliminar NA
  especie1 <- especie1[!is.na(especie1)]
  especie2 <- especie2[!is.na(especie2)]
  
  # Revisar registros mínimos
  if(length(especie1) < 5 | length(especie2) < 5){
    
    print(paste(
      "Muy pocos registros para calcular overlap entre",
      sp1, "y", sp2
    ))
    
  } else {
    
    # Calcular overlap
    overlap <- overlapEst(
      especie1,
      especie2,
      type = "Dhat1"
    )
    
    print(paste("Overlap entre", sp1, "y", sp2))
    print(overlap)
    
    # Exportar imagen
    png(
      filename = nombre_archivo,
      width = 3000,
      height = 3000,
      res = 300
    )
    
    # Crear gráfico
    overlapPlot(
      especie1,
      especie2,
      main = paste(sp1, "vs", sp2),
      xscale = 24,
      linecol = c("black", "blue"),
      lwd = 3
    )
    
    # Leyenda
    legend(
      "topright",
      legend = c(sp1, sp2),
      col = c("black", "blue"),
      lwd = 3,
      bty = "n"
    )
    
    # Agregar coeficiente Δ
    mtext(
      paste("Δ =", round(overlap, 2)),
      side = 3,
      line = -2,
      adj = 0.1,
      cex = 1.2,
      font = 2
    )
    
    dev.off()
  }
}
