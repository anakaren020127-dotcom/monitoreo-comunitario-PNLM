Corrección de tabla 

library(dplyr)
library(lubridate)

# Cargar tu tabla base (la combinada R + Manual)
datos <- read.csv("Registromsm.csv")


datos$DateTime <- ymd_hms(datos$DateTime)
datos <- datos %>%
  arrange(Species, Station, DateTime)
datos <- datos %>%
  distinct()
datos <- datos %>%
  group_by(Species, Station) %>%
  mutate(time_diff = as.numeric(difftime(DateTime, lag(DateTime), units = "mins")))
datos <- datos %>%
  mutate(evento_independiente = ifelse(is.na(time_diff) | time_diff >= 60, 1, 0))
datos <- datos %>%
  group_by(Species, Station) %>%
  mutate(event_id = cumsum(evento_independiente))
eventos_indep <- datos %>%
  filter(evento_independiente == 1)
write.csv(eventos_indep, "Registros_independientes_msm.csv", row.names = FALSE)
eventos_indep %>%
  filter(Species == "Panthera onca") %>%
  summarise(total_eventos = n())
