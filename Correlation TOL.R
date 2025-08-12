#!/usr/bin/env Rscript
# -*- coding: utf-8 -*-
# Created on Tue Feb 11 01:38:37 2025
# Author: Mathiasply

library(tidyverse)
library(reshape2)
library(ggplot2)
library(ggthemes)
library(viridis)
library(mgcv)
library(RColorBrewer)
library(readr)
library(dplyr)
library(stringr)
library(lubridate)
library(rerddap)
library(PBSmapping)
library(ncdf4)
library(parsedate)
library(rerddapXtracto)

############################### CORRELATION TOL SPL/AIS ####################################################

spl_file <- "/Volumes/Extreme SSD/Acoustics results/Spectral Results/Third octave/spl_rms_third_octave_band.csv"
ais_file <- "/Volumes/Extreme SSD/AIS Data/csv final/SPL BOAT /AIS_SPL_type_5min.csv"

#We take 5 min because i don't know why 

# Lire les fichiers CSV
spl_data <- read_csv(spl_file)
ais_data <- read_csv(ais_file)

# Renommer les colonnes de temps pour qu'elles correspondent
names(spl_data)[names(spl_data) == "date"] <- "date"
names(ais_data)[names(ais_data) == "IntervalStart"] <- "date"

# Convertir les colonnes de temps en format POSIXct
spl_data$date <- as.POSIXct(spl_data$date, format="%Y-%m-%d %H:%M:%S")
ais_data$date <- as.POSIXct(ais_data$date, format="%Y-%m-%d %H:%M:%S")

# Fusionner les données
merged_data_SPL_AIS <- full_join(spl_data, ais_data, by = "date")

#On filtre un peu les NA etc
merged_data_SPL_AIS <- merged_data_SPL_AIS[!is.na(merged_data_SPL_AIS$`12.5`), ]

end_date <- as.POSIXct("2024-12-31 23:55:00") #--> Enlever que si bateaux
merged_data_SPL_AIS <- subset(merged_data_SPL_AIS, date <= end_date)
merged_data_SPL_AIS <- subset(merged_data_SPL_AIS, date >= as.POSIXct("2024-04-24 00:00:00"))

for (col in names(merged_data_SPL_AIS)) {
  if (!inherits(merged_data_SPL_AIS[[col]], "POSIXct")) {
    merged_data_SPL_AIS[[col]][is.na(merged_data_SPL_AIS[[col]])] <- 0
  }
}

# Enlever les préfixes "L_p,sum_" des noms de colonnes
names(merged_data_SPL_AIS) <- gsub("^L_p,sum_", "", names(merged_data_SPL_AIS))

############################ CORRELATION SPEARMAN (SPL/AIS)

frequency_cols <- setdiff(names(spl_data), "date")
variable_cols <- setdiff(names(merged_data_SPL_AIS), c("date", frequency_cols, "IntervalEnd", "Mois", "NA", "Heure_de_la_journee", "Saison", "Jour_ou_Nuit", "Periode_Management", "Count_Small Passenger Ships", "Count_Large Passenger Ships", "Count_Cargo Ships", "Count_Tanker Ships", "Count_Fishing", "Count_Tugboats", "Count_Pleasure", "Count_Sailing"))

# Calculer les coefficients de corrélation de Spearman pour chaque bande de fréquence
correlation_results_SPL_AIS <- data.frame()

for (freq in frequency_cols) {
  for (var in variable_cols) {
    if (is.numeric(merged_data_SPL_AIS[[var]])) {
      corr <- cor.test(merged_data_SPL_AIS[[freq]], merged_data_SPL_AIS[[var]], method = "spearman", exact = FALSE)
      # Extraire la fréquence numérique du nom de la colonne
      freq_numeric <- as.numeric(gsub("[^0-9.]", "", freq))
      correlation_results_SPL_AIS <- rbind(correlation_results_SPL_AIS, data.frame(Frequency = freq_numeric, Variable = var, Correlation = corr$estimate))
    }
  }
}

# Créer une heatmap pour visualiser les coefficients de corrélation
correlation_matrix_SPL_AIS <- dcast(correlation_results_SPL_AIS, Frequency ~ Variable, value.var = "Correlation")
correlation_matrix_melted_SPL_AIS <- melt(correlation_matrix_SPL_AIS, id.vars = "Frequency", variable.name = "Variable", value.name = "Correlation")

#Plot
heatmap_spearman_SPL_AIS = ggplot(correlation_matrix_melted_SPL_AIS, aes(y = Variable, x = Frequency, fill = Correlation)) +
  geom_tile(color = "white", size = 0.3, height = 0.8) + # Ajuster la hauteur des tuiles pour des rectangles horizontaux
  scale_x_continuous(trans = 'log10') + # Utilisation d'une échelle logarithmique pour les fréquences
  scale_fill_distiller(palette = "RdBu", name = "Spearman\nCorrelation", limits = c(-1, 1)) + # Utilisation de la palette RdBu
  theme_minimal(base_size = 15) + # Augmenter la taille de base pour améliorer la lisibilité
  theme(
    axis.text.y = element_text(angle = 0, hjust = 1, size = 9), # Rotation et taille des textes de l'axe y
    axis.text.x = element_text(size = 9), # Taille des textes de l'axe x
    axis.title.y = element_text(size = 10, face = "bold"), # Taille et style du titre de l'axe y
    axis.title.x = element_text(size = 10, face = "bold"), # Taille et style du titre de l'axe x
    plot.title = element_text(hjust = 0.5, size = 12, face = "bold"), # Centrer et styliser le titre du graphique
    legend.position = "right", # Position de la légende
    legend.title = element_text(size = 10, face = "bold"), # Taille et style du titre de la légende
    legend.text = element_text(size = 9), # Taille du texte de la légende
    plot.background = element_rect(fill = "white"), # Fond du graphique
    panel.grid.major = element_line(color = "gray80", size = 0.3) # Grille principale
  ) +
  labs(
    title = "",
    x = "Frequency Bands", # Étiquette de l'axe x
    y = "Variables" # Étiquette de l'axe y
  ) +
  theme() +
  coord_fixed(ratio = 1/3) # Ajuster le ratio pour des rectangles horizontaux

print(heatmap_spearman_SPL_AIS)




##Test autocorrelation 

library(ggplot2)
library(tseries)
library(lmtest)

# Sélectionner une variable SPL pour analyse (ex: 125 Hz)
spl_var <- "12.5"
ais_var <- "All"  # Exemple avec la variable des bateaux passagers

# Vérifier si la variable existe
if (spl_var %in% names(merged_data_SPL_AIS)) {
  
  # ACF & PACF
  par(mfrow = c(2, 1))
  acf(merged_data_SPL_AIS[[spl_var]], main = paste("ACF de", spl_var), lag.max = 50)
  pacf(merged_data_SPL_AIS[[spl_var]], main = paste("PACF de", spl_var), lag.max = 50)
  
  # Durbin-Watson test pour autocorrélation des résidus
  model <- lm(as.formula(paste(spl_var, "~", ais_var)), data = merged_data_SPL_AIS)
  dw_test <- dwtest(model)
  print(dw_test)
  
  # Ljung-Box test pour vérifier autocorrélation sur plusieurs lags
  ljung_test <- Box.test(merged_data_SPL_AIS[[spl_var]], type = "Ljung-Box", lag = 20)
  print(ljung_test)
  
} else {
  print(paste("La variable", spl_var, "n'existe pas dans le dataset."))
}











############################### CORRELATION TOL SPL/Nb Boats ####################################################

############################### CORRELATION TOL SPL/WIND/RAIN ####################################################

# --- Chemins des fichiers ---
spl_file     <- "/Volumes/Extreme SSD/Acoustics results/Spectral Results/Third octave/spl_rms_third_octave_band.csv"
weather_file <- "/Volumes/Extreme SSD/Environmental Data/Wind/wind_speed_only.csv"
rain_file    <- "/Volumes/Extreme SSD/Environmental Data/Rain/rain.csv"

# --- Lecture des fichiers CSV ---
spl_data     <- read_csv(spl_file)
weather_data <- read_csv(weather_file)
rain_data    <- read_csv(rain_file)

# --- SPL en heure ---
spl_data <- spl_data %>%
  mutate(date_hour = cut(date, breaks = "hour")) %>%
  group_by(date_hour) %>%
  summarize(across(everything(), mean, na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(date = as.POSIXct(date_hour)) %>%
  dplyr::select(-date_hour)

# --- Renommer les colonnes de temps pour qu'elles correspondent ---
names(spl_data)[names(spl_data) == "date"] <- "date"
names(weather_data)[names(weather_data) == "time"] <- "date"
names(rain_data)[names(rain_data) == "valid_time"] <- "date"

# --- Convertir les colonnes de temps en format POSIXct ---
spl_data$date      <- as.POSIXct(spl_data$date, format="%Y-%m-%d %H:%M:%S")
weather_data$date  <- as.POSIXct(weather_data$date, format="%Y-%m-%d %H:%M:%S")
rain_data$date     <- as.POSIXct(rain_data$date, format="%Y-%m-%d %H:%M:%S")

# --- Trier les dataframes ---
rain_data_selected <- rain_data %>% dplyr::select(date, tp)

# --- Fusionner les données (sans current_data) ---
merged_data_SPL_WEATHER <- full_join(spl_data, weather_data, by = "date") %>%
  full_join(rain_data_selected, by = "date")

# --- Filtrer NA et période d'intérêt ---
merged_data_SPL_WEATHER <- merged_data_SPL_WEATHER[!is.na(merged_data_SPL_WEATHER$`12.5`), ]
merged_data_SPL_WEATHER <- subset(
  merged_data_SPL_WEATHER,
  date >= as.POSIXct("2024-12-01 00:00:00") & date <= as.POSIXct("2025-02-01 23:59:59")
)
for (col in names(merged_data_SPL_WEATHER)) {
  if (!inherits(merged_data_SPL_WEATHER[[col]], "POSIXct")) {
    merged_data_SPL_WEATHER[[col]][is.na(merged_data_SPL_WEATHER[[col]])] <- 0
  }
}

names(merged_data_SPL_WEATHER) <- names(merged_data_SPL_WEATHER) %>% 
  str_replace("wind_speed", "Wind speed (m/s)") %>% 
  str_replace("tp", "Precipitation") 

# --- BATHYMETRIE ET GRILLE ERDDAP ---
download.file(
  url = "https://salishsea.eos.ubc.ca/erddap/griddap/ubcSSnBathymetryV21-08.nc?bathymetry%5B(0.0):1:(897.0)%5D%5B(0.0):1:(397.0)%5D,latitude%5B(0.0):1:(897.0)%5D%5B(0.0):1:(397.0)%5D,longitude%5B(0.0):1:(897.0)%5D%5B(0.0):1:(397.0)%5D", 
  destfile = "/Volumes/Extreme SSD/Environmental Data/Covariates/bathy.nc"
)
nc_bath <- nc_open('/Volumes/Extreme SSD/Environmental Data/Covariates/bathy.nc')
lon <- ncvar_get(nc_bath, "longitude")
lat <- ncvar_get(nc_bath, "latitude")
bath <- ncvar_get(nc_bath, "bathymetry")
gridx <- ncvar_get(nc_bath, "gridX")
gridy <- ncvar_get(nc_bath, "gridY")
nc_close(nc_bath)

temp = NULL
for (i in 1:length(gridy)) {
  temp = rbind(temp, data.frame(gridx=gridx, gridy=gridy[i], bath=bath[,i]))
  if(i%%10==0) print(i)
}

ntemp = data.frame(lon=c(lon), lat=c(lat), temp) 

# --- Localisation désirée pour chaque ligne ---
xy.pos <- data.frame(
  xlon = rep(-123.27438109, nrow(merged_data_SPL_WEATHER)),
  ylat = rep(48.66299863, nrow(merged_data_SPL_WEATHER))
)

# --- Trouver l'indice du grid le plus proche pour chaque localisation ---
index <- rep(NA, nrow(xy.pos))
for (loc in 1:nrow(xy.pos)) {
  index[loc] <- which.min( (ntemp$lon - xy.pos$xlon[loc])^2 + (ntemp$lat - xy.pos$ylat[loc])^2 )
}

# --- Ajouter gridx/gridy à merged_data_SPL_WEATHER ---
merged_data_SPL_WEATHER$gridx <- ntemp$gridx[index]
merged_data_SPL_WEATHER$gridy <- ntemp$gridy[index]

# --- Préparation des timestamps ERDDAP ---
merged_data_SPL_WEATHER$datetime <- format(as.POSIXct(merged_data_SPL_WEATHER$date, tz = "UTC"), "%Y-%m-%d %H:%M:%S")
merged_data_SPL_WEATHER$UTC_time <- format(as.POSIXct(merged_data_SPL_WEATHER$datetime, tz = "UTC"), "%H:%M:%S")
merged_data_SPL_WEATHER$UTC_date <- format(as.POSIXct(merged_data_SPL_WEATHER$datetime, tz = "UTC"), "%Y-%m-%d")
res.tpos <- paste0(merged_data_SPL_WEATHER$UTC_date, 'T', merged_data_SPL_WEATHER$UTC_time, 'Z')

# --- uVelocity ---
url <- "https://salishsea.eos.ubc.ca/erddap/"
dataset_id <- "ubcSSg3DuGridFields1hV21-11"
outInfo <- info(dataset_id, url = url)

merged_data_SPL_WEATHER$uVelocity <- NA
for (i in 1:nrow(merged_data_SPL_WEATHER)) {
  tryCatch({
    res <- griddap(
      outInfo,
      time = res.tpos[c(i, i)],
      depth = c(0, 2),
      gridX = merged_data_SPL_WEATHER$gridx[c(i, i)],
      gridY = merged_data_SPL_WEATHER$gridy[c(i, i)]
    )
    if ("uVelocity" %in% names(res$data)) {
      merged_data_SPL_WEATHER$uVelocity[i] <- mean(res$data$uVelocity[1], na.rm = TRUE)
    } else {
      warning(paste("uVelocity non trouvé pour la ligne :", i))
    }
    if (i %% 50 == 0) print(paste("Processed row:", i))
  }, error = function(e) {
    print(paste("Erreur à la ligne :", i, "->", e$message))
  })
}

# --- vVelocity ---
dataset_id <- "ubcSSg3DvGridFields1hV21-11"
outInfo <- info(dataset_id, url = url)

merged_data_SPL_WEATHER$vVelocity <- NA
for (i in 1:nrow(merged_data_SPL_WEATHER)) {
  tryCatch({
    res <- griddap(
      outInfo,
      time = res.tpos[c(i, i)],
      depth = c(0, 2),
      gridX = merged_data_SPL_WEATHER$gridx[c(i, i)],
      gridY = merged_data_SPL_WEATHER$gridy[c(i, i)]
    )
    if ("vVelocity" %in% names(res$data)) {
      merged_data_SPL_WEATHER$vVelocity[i] <- mean(res$data$vVelocity[1], na.rm = TRUE)
    } else {
      warning(paste("vVelocity non trouvé pour la ligne :", i))
    }
    if (i %% 50 == 0) print(paste("Processed row:", i))
  }, error = function(e) {
    print(paste("Erreur à la ligne :", i, "->", e$message))
  })
}

# --- CurrentSpeed ---
merged_data_SPL_WEATHER$CurrentSpeed <- sqrt(merged_data_SPL_WEATHER$uVelocity^2 + merged_data_SPL_WEATHER$vVelocity^2)

names(merged_data_SPL_WEATHER) <- names(merged_data_SPL_WEATHER) %>% 
  str_replace("wind_speed", "Wind speed (m/s)") %>% 
  str_replace("tp", "Precipitation") %>% 
  str_replace("CurrentSpeed", "Current speed (m/s)")

############################ CORRELATION SPEARMAN (SPL/WIND/RAIN)

frequency_cols <- setdiff(names(spl_data), "date")
variable_cols <- setdiff(names(merged_data_SPL_WEATHER), c("date", frequency_cols, "uVelocity","vVelocity","gridy", "gridx","IntervalEnd", "Mois", "NA", "Heure_de_la_journee", "Saison", "Jour_ou_Nuit", "Periode_Management", "Unknown (All Other", "Tug", "Tender", "Tanker", "Rescue Vessel", "Passenger", "Fishing Vessel", "Cargo"))

# Calculer les coefficients de corrélation de Spearman pour chaque bande de fréquence
correlation_results_SPL_WEATHER <- data.frame()

for (freq in frequency_cols) {
  for (var in variable_cols) {
    if (is.numeric(merged_data_SPL_WEATHER[[var]])) {
      corr <- cor.test(merged_data_SPL_WEATHER[[freq]], merged_data_SPL_WEATHER[[var]], method = "spearman", exact = FALSE)
      # Extraire la fréquence numérique du nom de la colonne
      freq_numeric <- as.numeric(gsub("[^0-9.]", "", freq))
      correlation_results_SPL_WEATHER <- rbind(correlation_results_SPL_WEATHER, data.frame(Frequency = freq_numeric, Variable = var, Correlation = corr$estimate))
    }
  }
}

# Créer une heatmap pour visualiser les coefficients de corrélation
correlation_matrix_SPL_WEATHER <- dcast(correlation_results_SPL_WEATHER, Frequency ~ Variable, value.var = "Correlation")
correlation_matrix_melted_SPL_WEATHER <- melt(correlation_matrix_SPL_WEATHER, id.vars = "Frequency", variable.name = "Variable", value.name = "Correlation")

#Plot
heatmap_spearman_SPL_WEATHER = ggplot(correlation_matrix_melted_SPL_WEATHER, aes(y = Variable, x = Frequency, fill = Correlation)) +
  geom_tile(color = "white", size = 0.3, height = 0.8) + # Ajuster la hauteur des tuiles pour des rectangles horizontaux
  scale_x_continuous(trans = 'log10') + # Utilisation d'une échelle logarithmique pour les fréquences
  scale_fill_distiller(palette = "RdBu", name = "Spearman\nCorrelation", limits = c(-1, 1)) + # Utilisation de la palette RdBu
  theme_minimal(base_size = 15) + # Augmenter la taille de base pour améliorer la lisibilité
  theme(
    axis.text.y = element_text(angle = 0, hjust = 1, size = 9), # Rotation et taille des textes de l'axe y
    axis.text.x = element_text(size = 9), # Taille des textes de l'axe x
    axis.title.y = element_text(size = 10, face = "bold"), # Taille et style du titre de l'axe y
    axis.title.x = element_text(size = 10, face = "bold"), # Taille et style du titre de l'axe x
    plot.title = element_text(hjust = 0.5, size = 12, face = "bold"), # Centrer et styliser le titre du graphique
    legend.position = "right", # Position de la légende
    legend.title = element_text(size = 10, face = "bold"), # Taille et style du titre de la légende
    legend.text = element_text(size = 9), # Taille du texte de la légende
    plot.background = element_rect(fill = "white"), # Fond du graphique
    panel.grid.major = element_line(color = "gray80", size = 0.3) # Grille principale
  ) +
  labs(
    title = "",
    x = "Frequency Bands", # Étiquette de l'axe x
    y = "Variables" # Étiquette de l'axe y
  ) +
  theme() +
  coord_fixed(ratio = 1/3) # Ajuster le ratio pour des rectangles horizontaux

print(heatmap_spearman_SPL_WEATHER)

############################### Plot classes discrètes pour SPL/AIS ##################################################################

# Définition des classes discrètes (-1 à 1 par pas de 0.1)
breaks <- seq(-1, 1.1, by = 0.1)
labels <- head(breaks, -1)

# Génération des couleurs dynamiquement
colors <- colorRampPalette(c("#053061", "#2166AC", "#4393C3", "#92C5DE", "#D1E5F0",
                             "#F7F7F7", 
                             "#FDDBC7", "#F4A582", "#D6604D", "#B2182B", "#67001F"))(length(breaks) - 1)

# Ajout des classes discrètes
correlation_matrix_melted_SPL_AIS <- correlation_matrix_melted_SPL_AIS %>%
  mutate(Correlation_discrete = cut(Correlation, breaks = breaks, labels = labels, include.lowest = TRUE))

# Forcer l'ordre des classes
correlation_matrix_melted_SPL_AIS$Correlation_discrete <- factor(correlation_matrix_melted_SPL_AIS$Correlation_discrete, levels = labels)

# Astuce pour forcer la légende à afficher toutes les classes
dummy_data_SPL_AIS <- data.frame(
  Frequency = rep(min(correlation_matrix_melted_SPL_AIS$Frequency), length(labels)), 
  Variable = rep(correlation_matrix_melted_SPL_AIS$Variable[1], length(labels)), 
  Correlation_discrete = factor(labels, levels = labels)
)

# Fusion des données
correlation_matrix_melted_SPL_AIS <- bind_rows(correlation_matrix_melted_SPL_AIS, dummy_data_SPL_AIS)

# Remplacer les NA par 0 dans les colonnes 'Correlation' et 'Correlation_discrete'
correlation_matrix_melted_SPL_AIS$Correlation[is.na(correlation_matrix_melted_SPL_AIS$Correlation)] <- 0
correlation_matrix_melted_SPL_AIS$Correlation_discrete[is.na(correlation_matrix_melted_SPL_AIS$Correlation_discrete)] <- "0"

# Créer un vecteur d'étiquettes avec une étiquette sur deux
label_texts_SPL_AIS <- as.character(labels)

# Création du heatmap avec légende améliorée et taille ajustée
heatmap_spearman_SPL_AIS <- ggplot(correlation_matrix_melted_SPL_AIS, aes(y = Variable, x = Frequency, fill = Correlation_discrete)) +
  geom_tile(color = "gray30", size = 0.2, height = 0.5) +
  scale_x_continuous(trans = 'log10') +
  scale_fill_manual(
    values = colors,
    name = "Spearman\nCorrelation",
    labels = label_texts_SPL_AIS,  # Utilisation des labels modifiés
    drop = FALSE,  # Garde les valeurs absentes dans la légende
    guide = guide_legend(
      title.position = "top",  # Titre centré en haut
      title.hjust = 0.5,       # Centre le titre de la légende
      ncol = 1                 # Légende en colonne unique (verticale)
    )
  ) +
  theme_bw(base_size = 13) +
  theme(
    panel.border = element_rect(color = "black", size = 0.6),
    panel.grid.major = element_line(color = "grey80"),
    panel.grid.minor = element_blank(),
    axis.title = element_text(size = 13, face = "bold"),
    axis.text = element_text(size = 11),
    plot.title = element_text(size = 15, face = "bold", hjust = 0.5),
    strip.background = element_rect(fill = "grey85", color = "black"),
    strip.text = element_text(face = "bold", size = 12),
    legend.position = "right",  
    legend.key.size = unit(0.4, "cm"), 
    legend.text = element_text(size = 8),  
    legend.title = element_text(size = 9)  
  )

print(heatmap_spearman_SPL_AIS)

save_path <- "/Volumes/Extreme SSD/Acoustics results/Heatmap"
dir.create(save_path, recursive = TRUE, showWarnings = FALSE)
file_name <- file.path(save_path, "heatmap_spearman_SPL_AIS.png")
ggsave(file_name, plot = heatmap_spearman_SPL_AIS, width = 8, height = 5, dpi = 300)

############################### Plot classes discrètes pour SPL/WIND/RAIN ##################################################################

# Définition des classes discrètes (-1 à 1 par pas de 0.1)
breaks <- seq(-1, 1.1, by = 0.1)
labels <- head(breaks, -1)

# Génération des couleurs dynamiquement
colors <- colorRampPalette(c("#053061", "#2166AC", "#4393C3", "#92C5DE", "#D1E5F0",
                             "#F7F7F7", 
                             "#FDDBC7", "#F4A582", "#D6604D", "#B2182B", "#67001F"))(length(breaks) - 1)

# Ajout des classes discrètes
correlation_matrix_melted_SPL_WEATHER <- correlation_matrix_melted_SPL_WEATHER %>%
  mutate(Correlation_discrete = cut(Correlation, breaks = breaks, labels = labels, include.lowest = TRUE))

# Forcer l'ordre des classes
correlation_matrix_melted_SPL_WEATHER$Correlation_discrete <- factor(correlation_matrix_melted_SPL_WEATHER$Correlation_discrete, levels = labels)

# Astuce pour forcer la légende à afficher toutes les classes
dummy_data_SPL_WEATHER <- data.frame(
  Frequency = rep(min(correlation_matrix_melted_SPL_WEATHER$Frequency), length(labels)), 
  Variable = rep(correlation_matrix_melted_SPL_WEATHER$Variable[1], length(labels)), 
  Correlation_discrete = factor(labels, levels = labels)
)

# Fusion des données
correlation_matrix_melted_SPL_WEATHER <- bind_rows(correlation_matrix_melted_SPL_WEATHER, dummy_data_SPL_WEATHER)

# Remplacer les NA par 0 dans les colonnes 'Correlation' et 'Correlation_discrete'
correlation_matrix_melted_SPL_WEATHER$Correlation[is.na(correlation_matrix_melted_SPL_WEATHER$Correlation)] <- 0
correlation_matrix_melted_SPL_WEATHER$Correlation_discrete[is.na(correlation_matrix_melted_SPL_WEATHER$Correlation_discrete)] <- "0"

# Créer un vecteur d'étiquettes avec une étiquette sur deux
label_texts_SPL_WEATHER <- as.character(labels)

# Création du heatmap avec légende améliorée et taille ajustée
heatmap_spearman_SPL_WEATHER <- ggplot(correlation_matrix_melted_SPL_WEATHER, aes(y = Variable, x = Frequency, fill = Correlation_discrete)) +
  geom_tile(color = "gray30", size = 0.2, height = 0.3) +
  scale_x_continuous(trans = 'log10') +
  scale_fill_manual(
    values = colors,
    name = "Spearman\nCorrelation",
    labels = label_texts_SPL_WEATHER,  # Utilisation des labels modifiés
    drop = FALSE,  # Garde les valeurs absentes dans la légende
    guide = guide_legend(
      title.position = "top",  # Titre centré en haut
      title.hjust = 0.5,       # Centre le titre de la légende
      ncol = 1                 # Légende en colonne unique (verticale)
    )
  ) +
  theme_bw(base_size = 13) +
  theme(
    panel.border = element_rect(color = "black", size = 0.6),
    panel.grid.major = element_line(color = "grey80"),
    panel.grid.minor = element_blank(),
    axis.title = element_text(size = 13, face = "bold"),
    axis.text = element_text(size = 11),
    plot.title = element_text(size = 15, face = "bold", hjust = 0.5),
    strip.background = element_rect(fill = "grey85", color = "black"),
    strip.text = element_text(face = "bold", size = 12),
    legend.position = "right",  
    legend.key.size = unit(0.4, "cm"), 
    legend.text = element_text(size = 8),  
    legend.title = element_text(size = 9)  
  )

print(heatmap_spearman_SPL_WEATHER)

save_path <- "/Volumes/Extreme SSD/Acoustics results/Heatmap"
dir.create(save_path, recursive = TRUE, showWarnings = FALSE)
file_name <- file.path(save_path, "heatmap_spearman_SPL_WEATHER.png")
ggsave(file_name, plot = heatmap_spearman_SPL_WEATHER, width = 9, height = 3, dpi = 300)
