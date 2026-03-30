
#Pakete laden

library(here)
library(terra)
library(tidyverse)
library(geodata)
library(ggspatial)

#Festlegen des Untersuchungsgebiets

study_ext <- c(12.8, 14.1, 48.1, 48.9)

#Karte vom Untersuchungsgebiet laden

study_map <- crop(
  world(resolution = 2, level = 0),
  study_ext
)

#Untersuchungsgebiet zur Kontrolle darstellen

plot(study_map, main = "Grenzgebiet Niederbayern-Oberösterreich"
)

#Klimadaten laden

bioclim_data <- worldclim_global(
  var = "bio",
  res = 5
)

#Klimadaten auf das Untersuchungsgebiet zuschneiden

bioclim_data <- crop(bioclim_data, study_ext)

#Prüfen, ob Klimadaten vorhanden sind

plot(bioclim_data[[1]], main = "Bioklimatische Variable 1")

#CSV-Datei mit Biberdaten einlesen

biber_data <- read.delim(
  here("data", "biber_freiberger_gbif.csv")
)

#Erste Zeilen anschauen

head(biber_data)

#Datensatz öffnen

View(biber_data)

#Spaltennamen anzeigen

names(biber_data)

#Daten mit Koordinatenbezug suchen

names(biber_data)[grepl("decimal|coordinate", names(biber_data))]

#Auswählen relevanter Variablen

biber_data <- biber_data %>%
  select(
    decimalLongitude,
    decimalLatitude,
    coordinateUncertaintyInMeters
  )

#Herausfiltern unsicherer Punkte

biber_data <- biber_data %>%
  filter(
    is.na(coordinateUncertaintyInMeters) |
      coordinateUncertaintyInMeters < 100
  )

#Beobachtungen auf das Untersuchungsgebiet beschränken

biber_data <- biber_data %>%
  filter(
    decimalLongitude >= 12.8,
    decimalLongitude <= 14.1,
    decimalLatitude >= 48.1,
    decimalLatitude <= 48.9
  )

#Anzahl der verbleibenden Datensätze prüfen

nrow(biber_data)

#Beobachtungspunkte auf der Karte darstellen

plot(study_map, col = "grey90", main = "Biber-Beobachtungen")

points(
  biber_data$decimalLongitude,
  biber_data$decimalLatitude,
  col = "orange",
  pch = 16,
  cex = 0.7
)

#Präsenzdaten vorbereiten

biber_presences <- biber_data[, c("decimalLongitude", "decimalLatitude")]

#Spaltennamen vereinheitlichen

colnames(biber_presences) <- c("longitude", "latitude")

#Präsenzvariable hinzufügen

biber_presences$pa <- 1

#Präsenzdaten kontrollieren

head(biber_presences)

#Pseudo-Absenzen erzeugen

background <- spatSample(
  x = bioclim_data,
  size = nrow(biber_presences),
  values = FALSE,
  na.rm = TRUE,
  xy = TRUE
)

#Zufallspunkte kontrollieren

head(background)

#Zufallspunkte in einen Dataframe umwandeln

biber_absences <- as.data.frame(background)

#Spaltennamen vereinheitlichen

colnames(biber_absences) <- c("longitude", "latitude")

#Absenzvariable hinzufügen

biber_absences$pa <- 0

#Absenzdaten kontrollieren

head(biber_absences)

#Präsenz- und Absenzdaten zusammenführen

biber_pa <- rbind(biber_presences, biber_absences)

#Zusammengeführten Datensatz kontrollieren

head(biber_pa)
tail(biber_pa)

#Umweltvariablen an die Punkte anhängen

bioclim_df <- terra::extract(
  x = bioclim_data,
  y = biber_pa[, c("longitude", "latitude")],
  ID = FALSE
)

#Extrahierte Klimadaten kontrollieren

head(bioclim_df)

#Modell-Datensatz zusammenbauen

biber_complete_df <- cbind(biber_pa, bioclim_df)

#Extrahierte Klimadaten kontrollieren

head(biber_complete_df)

#Fehlende Werte entfernen

biber_complete_df <- na.omit(biber_complete_df)

#Anzahl der vollständigen Datensätze prüfen

nrow(biber_complete_df)

#GLM-Modell berechnen

glm_biber <- glm(
  pa ~ .,
  data = biber_complete_df[,-c(1,2)],
  family = binomial()
)

#Modellergebnis anschauen

summary(glm_biber)

#Vorhersage für das gesamte Gebiet berechnen

predict_biber <- predict(
  bioclim_data,
  glm_biber,
  type = "response"
)

#Vorhersagekarte anzeigen

plot(predict_biber, main = "Habitat-Eignung für Castor fiber")
plot(study_map, add = TRUE)

#Vorhersageraster in Dataframe umwandeln

predict_df <- as.data.frame(predict_biber, xy = TRUE)

#Finale Karte erstellen

ggplot() +
  geom_raster(
    data = predict_df,
    aes(x = x, y = y, fill = lyr1)
  ) +
  annotation_spatial(
    study_map,
    fill = NA,
    colour = "black"
  ) +
  scale_fill_gradient(
    low = "lightyellow",
    high = "darkgreen",
    name = "Habitat-Eignung"
    ) +
  labs(
    title = "Habitat-Eignung des Europäischen Bibers",
    x = "Längengrad",
    y = "Breitengrad"
  ) +
  theme_bw()

#Karte als PNG speichern

ggsave(
  here ("output", "habitat_eignung_biber.png"),
  width = 8,
  height = 6,
  dpi = 300
)


