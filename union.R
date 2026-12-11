Unión de tablas R independientes y Manual independientes

library(dplyr)
tabla_R <- read.csv("tabla Marmoles independientes.csv")
tabla_manual <- read.csv("Registros_independientes_msm.csv")
tabla_R <- tabla_R %>%
  rename(DateTime = DateTimeOriginal)
tabla_R$DateTime <- as.POSIXct(tabla_R$DateTime)
tabla_manual$DateTime <- as.POSIXct(tabla_manual$DateTime)
eventos_totales <- bind_rows(tabla_R, tabla_manual)
tabla_R$DateTime <- as.POSIXct(tabla_R$DateTime, format = "%Y/%m/%d %H:%M:%S")
tabla_manual$DateTime <- as.POSIXct(tabla_manual$DateTime, format = "%Y/%m/%d %H:%M:%S")
str(tabla_R$DateTime)
str(tabla_manual$DateTime)
eventos_totales <- bind_rows(tabla_R, tabla_manual)
tabla_R$DateTime <- as.character(tabla_R$DateTime)
tabla_manual$DateTime <- as.character(tabla_manual$DateTime)

tabla_R$DateTime <- as.POSIXct(tabla_R$DateTime, format = "%Y/%m/%d %H:%M:%S")
tabla_manual$DateTime <- as.POSIXct(tabla_manual$DateTime, format = "%Y/%m/%d %H:%M:%S")

write.csv(eventos_totales, "Registros_independientes_RyM.csv", row.names = FALSE)
