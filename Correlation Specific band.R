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

############################ CREER merged_data_specific ####################################################

spl_csv_path <- "/Volumes/Extreme SSD/Acoustics results/Spectral Results/Specific band/spl_broadband.csv"
spl_data <- read_csv(spl_csv_path)
spl_data <- spl_data %>%
  mutate(date = as.POSIXct(date, format = "%Y-%m-%d %H:%M:%S"))

#5 min
merged_data_specific <- spl_data 

#1 hour
merged_data_specific$date <- as.POSIXct(merged_data_specific$date, format = "%Y-%m-%d %H:%M:%S")
merged_data_specific$hour <- format(merged_data_specific$date, "%Y-%m-%d %H:00:00")
merged_data_specific_hourly <- merged_data_specific %>%
  group_by(hour) %>%
  summarize(across(where(is.numeric), mean, na.rm = TRUE), .groups = "drop")

merged_data_specific_hourly <- merged_data_specific_hourly %>%
  mutate(hour = as.POSIXct(hour, format = "%Y-%m-%d %H:%M:%S"))


############################ Rajouter les variations temporelles ####################################

library(dplyr)
library(lubridate)
library(suncalc)
library(purrr)
library(readr)

lunar_data <- read_csv('/Volumes/Extreme SSD/Environmental Data/lunar month/lunar_month.csv')
lunar_data$Date <- as.Date(lunar_data$Date, format = "%Y-%m-%d")

# Table des dates des saisons pour chaque année
seasons_dates <- data.frame(
  Year = c(2023, 2024, 2025),
  Spring_start = as.Date(c("2023-03-20", "2024-03-20", "2025-03-20")),
  Summer_start = as.Date(c("2023-06-21", "2024-06-21", "2025-06-21")),
  Fall_start = as.Date(c("2023-09-23", "2024-09-22", "2025-09-22")),
  Winter_start = as.Date(c("2023-12-21", "2024-12-21", "2025-12-21"))
)

merged_data_specific <- merged_data_specific %>%
  mutate(
    Year = year(date), # Extraire l'année de la colonne "hour" (POSIXct)
    Month = month(date),
    Hour = hour(date)
  ) %>%
  left_join(seasons_dates, by = c("Year")) %>%
  mutate(
    Season = case_when(
      as.Date(date) >= Winter_start | as.Date(date) < Spring_start ~ "Winter",
      as.Date(date) >= Spring_start & as.Date(date) < Summer_start ~ "Spring",
      as.Date(date) >= Summer_start & as.Date(date) < Fall_start ~ "Summer",
      as.Date(date) >= Fall_start & as.Date(date) < Winter_start ~ "Fall"
    ),
    datetime_pdt = with_tz(ymd_hms(date, tz = "UTC"), tzone = "America/Los_Angeles")
  ) %>%
  rowwise() %>%
  mutate(
    sunlight_times = list(getSunlightTimes(
      date = as.Date(datetime_pdt),
      lat = 48.66299863,
      lon = -123.27438109,
      keep = c("sunrise", "sunset")
    )),
    sunrise_pdt = as.POSIXct(sunlight_times$sunrise, tz = "America/Los_Angeles"),
    sunset_pdt = as.POSIXct(sunlight_times$sunset, tz = "America/Los_Angeles"),
    Day_night = ifelse(
      datetime_pdt >= sunrise_pdt & datetime_pdt <= sunset_pdt,
      "Day",
      "Night"
    )
  ) %>%
  ungroup() %>%
  mutate(
    Slow_down = ifelse(
      as.Date(date) >= as.Date(paste0(Year, "-06-01")) & as.Date(date) <= as.Date(paste0(Year, "-11-30")),
      "Slow-down period",
      "Non slow-down period"
    )
  ) %>%
  dplyr::select(-sunlight_times, -sunrise_pdt, -sunset_pdt, -Spring_start, -Summer_start, -Fall_start, -Winter_start)

# Joindre les données lunaires
merged_data_specific <- merged_data_specific %>%
  mutate(date_only = as.Date(date)) %>%
  left_join(lunar_data %>% dplyr::select(Date, "Lunar Month"), by = c("date_only" = "Date")) %>%
  dplyr::select(-date_only)

write.csv(merged_data_specific, '/Volumes/Extreme SSD/Var temporelle/broadband.csv', row.names = FALSE)

#___________________#

library(dplyr)
library(lubridate)
library(suncalc)
library(purrr)
library(readr)

lunar_data <- read_csv('/Volumes/Extreme SSD/Environmental Data/lunar month/lunar_month.csv')
lunar_data$Date <- as.Date(lunar_data$Date, format = "%Y-%m-%d")
merged_data_specific_hourly$date <- merged_data_specific_hourly$hour

# Table des dates des saisons pour chaque année
seasons_dates <- data.frame(
  Year = c(2023, 2024, 2025),
  Spring_start = as.Date(c("2023-03-20", "2024-03-20", "2025-03-20")),
  Summer_start = as.Date(c("2023-06-21", "2024-06-21", "2025-06-21")),
  Fall_start = as.Date(c("2023-09-23", "2024-09-22", "2025-09-22")),
  Winter_start = as.Date(c("2023-12-21", "2024-12-21", "2025-12-21"))
)

merged_data_specific_hourly <- merged_data_specific_hourly %>%
  mutate(
    Year = year(date), # Extraire l'année de la colonne "hour" (POSIXct)
    Month = month(date),
    Hour = hour(date)
  ) %>%
  left_join(seasons_dates, by = c("Year")) %>%
  mutate(
    Season = case_when(
      as.Date(date) >= Winter_start | as.Date(date) < Spring_start ~ "Winter",
      as.Date(date) >= Spring_start & as.Date(date) < Summer_start ~ "Spring",
      as.Date(date) >= Summer_start & as.Date(date) < Fall_start ~ "Summer",
      as.Date(date) >= Fall_start & as.Date(date) < Winter_start ~ "Fall"
    ),
    datetime_pdt = with_tz(ymd_hms(date, tz = "UTC"), tzone = "America/Los_Angeles")
  ) %>%
  rowwise() %>%
  mutate(
    sunlight_times = list(getSunlightTimes(
      date = as.Date(datetime_pdt),
      lat = 48.66299863,
      lon = -123.27438109,
      keep = c("sunrise", "sunset")
    )),
    sunrise_pdt = as.POSIXct(sunlight_times$sunrise, tz = "America/Los_Angeles"),
    sunset_pdt = as.POSIXct(sunlight_times$sunset, tz = "America/Los_Angeles"),
    Day_night = ifelse(
      datetime_pdt >= sunrise_pdt & datetime_pdt <= sunset_pdt,
      "Day",
      "Night"
    )
  ) %>%
  ungroup() %>%
  mutate(
    Slow_down = ifelse(
      as.Date(date) >= as.Date(paste0(Year, "-06-01")) & as.Date(date) <= as.Date(paste0(Year, "-11-30")),
      "Slow-down period",
      "Non slow-down period"
    )
  ) %>%
  dplyr::select(-sunlight_times, -sunrise_pdt, -sunset_pdt, -Spring_start, -Summer_start, -Fall_start, -Winter_start)

# Joindre les données lunaires
merged_data_specific_hourly <- merged_data_specific_hourly %>%
  mutate(date_only = as.Date(date)) %>%
  left_join(lunar_data %>% dplyr::select(Date, "Lunar Month"), by = c("date_only" = "Date")) %>%
  dplyr::select(-date_only)

write.csv(merged_data_specific_hourly, '/Volumes/Extreme SSD/Var temporelle/specific_variables_hourly.csv', row.names = FALSE)


############################ PLOT VAR TEMPORELLE lunar month ####################################################
    
# Charger les bibliothèques nécessaires
library(ggplot2)
library(dplyr)
library(tidyr)
library(reshape2)

# Charger les données
df <- read.csv("/Volumes/Extreme SSD/Var temporelle/specific_variables.csv")

df$date <- as.Date(df$date, format = "%Y-%m-%d")
df <- df %>% dplyr::filter(date >= as.Date("2023-09-15"))
df <- df %>% dplyr::select(-c("X500.15000", "X10.25000","X15000.25000"))
df <- df %>% dplyr::select("date","X10.100", "X7500.8500", "X19500.20500", "X100.1000", "X57.71", "X113.141", everything())
df <- df %>% rename_with(~ gsub("^X(\\d+)\\.(\\d+)$", "\\1-\\2 Hz", .), starts_with("X"))

# Ajout des noms de saisons spécifiques aux périodes
df <- df %>%
  mutate(
    Season = case_when(
      date >= as.POSIXct("2023-12-21") & date < as.POSIXct("2024-03-20") ~ "Winter2024",
      date >= as.POSIXct("2024-12-21") & date < as.POSIXct("2025-03-20") ~ "Winter2025",
      date >= as.POSIXct("2024-03-20") & date < as.POSIXct("2024-06-21") ~ "Spring2024",
      date >= as.POSIXct("2025-03-20") & date < as.POSIXct("2025-06-21") ~ "Spring2025",
      date >= as.POSIXct("2024-06-21") & date < as.POSIXct("2024-09-23") ~ "Summer2024",
      date >= as.POSIXct("2025-06-21") & date < as.POSIXct("2025-09-23") ~ "Summer2025",
      date >= as.POSIXct("2023-09-23") & date < as.POSIXct("2023-12-21") ~ "Fall2023",
      date >= as.POSIXct("2024-09-23") & date < as.POSIXct("2024-12-21") ~ "Fall2024",
      TRUE ~ NA_character_
    )
  )

# Création des couleurs uniformes par type de saison
season_colors <- c(
  "Winter2024" = "#BCE8FF", "Winter2025" = "#BCE8FF",
  "Spring2024" = "#C1FFBC", "Spring2025" = "#C1FFBC",
  "Summer2024" = "#FFF8BC", "Summer2025" = "#FFF8BC",
  "Fall2023" = "#FFE0BC", "Fall2024" = "#FFE0BC"
)

# Identifier les colonnes à exclure et les colonnes de fréquences
excluded_cols <- c("Year", "nombre_de_bateaux", "Lunar.Month", "Lunar.Month.1", "wind_speed", "date", "Month", "Hour", "X500_15000_Hz", "X15000_25000_Hz")
freq_cols <- setdiff(colnames(df)[sapply(df, is.numeric)], excluded_cols)

# Déterminer les limites en y
y_limits <- range(df[, freq_cols], na.rm = TRUE)

# Fonction pour tracer le graphique
plot_lunar_month <- function(data) {
  data_long <- data %>% 
    dplyr::select(date, Season, all_of(freq_cols)) %>% 
    pivot_longer(cols = -c(date, Season), names_to = "Frequency", values_to = "Value")
  
  ggplot(data_long, aes(x = date, y = Value)) +
    # Ajouter des rectangles colorés pour chaque période spécifique de saison
    geom_rect(data = data_long %>% dplyr::filter(Season == "Winter2024"), 
              aes(xmin = min(date), xmax = max(date), ymin = y_limits[1], ymax = -Inf), 
              fill = season_colors["Winter2024"], alpha = 0.2) +
    geom_rect(data = data_long %>% dplyr::filter(Season == "Winter2025"), 
              aes(xmin = min(date), xmax = max(date), ymin = y_limits[1], ymax = -Inf), 
              fill = season_colors["Winter2025"], alpha = 0.2) +
    geom_rect(data = data_long %>% dplyr::filter(Season == "Spring2024"), 
              aes(xmin = min(date), xmax = max(date), ymin = y_limits[1], ymax = -Inf), 
              fill = season_colors["Spring2024"], alpha = 0.2) +
    geom_rect(data = data_long %>% dplyr::filter(Season == "Spring2025"), 
              aes(xmin = min(date), xmax = max(date), ymin = y_limits[1], ymax = -Inf), 
              fill = season_colors["Spring2025"], alpha = 0.2) +
    geom_rect(data = data_long %>% dplyr::filter(Season == "Summer2024"), 
              aes(xmin = min(date), xmax = max(date), ymin = y_limits[1], ymax = -Inf), 
              fill = season_colors["Summer2024"], alpha = 0.2) +
    geom_rect(data = data_long %>% dplyr::filter(Season == "Summer2025"), 
              aes(xmin = min(date), xmax = max(date), ymin = y_limits[1], ymax = -Inf), 
              fill = season_colors["Summer2025"], alpha = 0.2) +
    geom_rect(data = data_long %>% dplyr::filter(Season == "Fall2023"), 
              aes(xmin = min(date), xmax = max(date), ymin = y_limits[1], ymax = -Inf), 
              fill = season_colors["Fall2023"], alpha = 0.2) +
    geom_rect(data = data_long %>% dplyr::filter(Season == "Fall2024"), 
              aes(xmin = min(date), xmax = max(date), ymin = y_limits[1], ymax = -Inf), 
              fill = season_colors["Fall2024"], alpha = 0.2) +
    geom_boxplot(aes(group = cut_width(date, width = 30)), alpha = 0.7) +
    labs(x = "Date",
         y = "Sound pressure level (dB re 1µPa)") +
    theme_minimal() +
    theme(
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      axis.line = element_line(color = "black", size = 0.4), 
      axis.text = element_text(size = 14, face = "bold"), 
      axis.text.x = element_text(size = 12, face = "bold", angle = 0, hjust = 0.5), 
      axis.text.y = element_text(size = 12, face = "bold"), 
      axis.title.x = element_text(size = 14, face = "bold"),
      axis.title.y = element_text(size = 14, face = "bold"),
      legend.position = "top",
      legend.title = element_text(size = 12, face = "bold"),
      legend.text = element_text(size = 11)
    ) +
    guides(fill = guide_legend(override.aes = list(shape = 22, size = 5, color = NA))) +
    scale_x_date(date_labels = "%Y-%m-%d", date_breaks = "2 month", expand = c(0, 0)) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1)) + 
    facet_wrap(~ paste0(gsub("^X", "", Frequency)), scales = "free_y") + 
    ylim(range(df[, freq_cols], na.rm = TRUE)) 
}

# Chemin pour sauvegarder les graphiques
save_path <- "/Volumes/Extreme SSD/Var temporelle/plot_lunar_month"
dir.create(save_path, recursive = TRUE, showWarnings = FALSE)

p <- plot_lunar_month(df)
file_name <- file.path(save_path, "boxplot_lunar_month_all.png")
ggsave(file_name, plot = p, width = 12, height = 8, dpi = 300)

############################ PLOT VAR TEMPORELLE BROADBAND ###########################
# Charger les bibliothèques nécessaires
library(ggplot2)
library(dplyr)
library(tidyr)

# Charger les données
df <- read.csv("/Volumes/Extreme SSD/Var temporelle/specific_variables.csv")

base_theme <- theme_bw(base_size = 13) +
  theme(
    panel.border = element_rect(color = "black", size = 0.6),
    panel.grid.major = element_line(color = "grey80"),
    panel.grid.minor = element_blank(),
    axis.title = element_text(size = 13, face = "bold"),
    axis.text = element_text(size = 11),
    plot.title = element_text(size = 15, face = "bold", hjust = 0.5),
    strip.background = element_rect(fill = "grey85", color = "black"),
    strip.text = element_text(face = "bold", size = 12),
    legend.position = "bottom"
  )

# Supprimer les lignes où X10.100 > 100
#df <- df[!(df$X10.100 > 101 & as.Date(df$date) < as.Date("2024-04-24")), ]

# Conversion de la colonne date
df$date <- as.Date(df$date, format = "%Y-%m-%d")

# On retire les colonnes inutiles (dont X10.100)
df <- df %>% dplyr::filter(date >= as.Date("2023-09-15"))
df <- df %>% dplyr::select(-c("X500.15000", "X15000.25000", "X10.100", "X7500.8500", "X19500.20500", "X100.1000", "X57.71", "X113.141"))
df <- df %>% dplyr::select("date","X10.25000", everything())
df <- df %>% rename_with(~ gsub("^X(\\d+)\\.(\\d+)$", "\\1-\\2 Hz", .), starts_with("X"))

# Colonnes à exclure et colonnes de fréquences numériques
excluded_cols <- c("Year", "nombre_de_bateaux", "Lunar.Month", "Lunar.Month.1", "wind_speed", "date", "Month", "Hour", "X500_15000_Hz", "X15000_25000_Hz")
freq_cols <- setdiff(colnames(df)[sapply(df, is.numeric)], excluded_cols)

# Ajout des noms de saisons spécifiques aux périodes
df <- df %>%
  mutate(
    Season = case_when(
      date >= as.POSIXct("2023-12-21") & date < as.POSIXct("2024-03-20") ~ "Winter2024",
      date >= as.POSIXct("2024-12-21") & date < as.POSIXct("2025-03-20") ~ "Winter2025",
      date >= as.POSIXct("2024-03-20") & date < as.POSIXct("2024-06-21") ~ "Spring2024",
      date >= as.POSIXct("2025-03-20") & date < as.POSIXct("2025-06-21") ~ "Spring2025",
      date >= as.POSIXct("2023-06-21") & date < as.POSIXct("2023-09-23") ~ "Summer2023",
      date >= as.POSIXct("2024-06-21") & date < as.POSIXct("2024-09-23") ~ "Summer2024",
      date >= as.POSIXct("2025-06-21") & date < as.POSIXct("2025-09-23") ~ "Summer2025",
      date >= as.POSIXct("2023-09-23") & date < as.POSIXct("2023-12-21") ~ "Fall2023",
      date >= as.POSIXct("2024-09-23") & date < as.POSIXct("2024-12-21") ~ "Fall2024",
      TRUE ~ NA_character_
    )
  )

# Couleurs des saisons (pour la bande uniquement)
season_colors <- c(
  "Winter2024" = "#BCE8FF", "Winter2025" = "#BCE8FF",
  "Spring2024" = "#C1FFBC", "Spring2025" = "#C1FFBC",
  "Summer2023" = "#FFF8BC", "Summer2024" = "#FFF8BC", "Summer2025" = "#FFF8BC",
  "Fall2023" = "#FFE0BC", "Fall2024" = "#FFE0BC"
)

# Limites Y
y_limits <- range(df[, freq_cols], na.rm = TRUE)
season_band_height <- 0.06 * (y_limits[2] - y_limits[1])  # 6% du plot (plus fin, bien collé)

plot_lunar_month <- function(data) {
  data_long <- data %>%
    dplyr::select(date, Season, all_of(freq_cols)) %>%
    pivot_longer(cols = -c(date, Season), names_to = "Frequency", values_to = "Value")
  
  # On travaille par mois pour le boxplot (adapt si tu veux par semaine ou autre)
  data_long$month <- format(data_long$date, "%Y-%m")
  data_long_summary <- data_long %>%
    group_by(Frequency, month) %>%
    summarise(
      date_centre = as.Date(paste0(first(month), "-15")),
      q05 = quantile(Value, 0.05, na.rm=TRUE),
      q25 = quantile(Value, 0.25, na.rm=TRUE),
      q50 = quantile(Value, 0.50, na.rm=TRUE),
      q75 = quantile(Value, 0.75, na.rm=TRUE),
      q95 = quantile(Value, 0.95, na.rm=TRUE),
      .groups = "drop"
    )
  
  cap_width <- 8 # Largeur des "caps" (en jours sur l'axe x, ajuste si tu veux)
  
  # Rectangles pour chaque saison, collés à l'axe X
  rects <- data %>%
    dplyr::filter(!is.na(Season)) %>%
    group_by(Season) %>%
    summarise(
      xmin = min(date),
      xmax = max(date),
      .groups = "drop"
    )
  season_band_height <- 0.06 * (y_limits[2] - y_limits[1])
  rects$ymin <- y_limits[1]
  rects$ymax <- -Inf
  
  ggplot() +
    # Bande colorée saisonnière en bas
    geom_rect(
      data = rects,
      aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = Season),
      alpha = 0.8, inherit.aes = FALSE
    ) +
    # Boxplots custom en blanc, bord noir
    geom_boxplot(
      data = data_long_summary,
      aes(
        x = date_centre, lower = q25, upper = q75, middle = q50,
        ymin = q05, ymax = q95, group = month
      ),
      stat = "identity",
      fill = "white",
      color = "black",
      alpha = 1,
      width = 20
    ) +
    # Ajout des petites barres horizontales au bout des moustaches
    geom_segment(
      data = data_long_summary,
      aes(
        x = date_centre - cap_width,
        xend = date_centre + cap_width,
        y = q05,
        yend = q05
      ),
      color = "black",
      size = 0.7
    ) +
    geom_segment(
      data = data_long_summary,
      aes(
        x = date_centre - cap_width,
        xend = date_centre + cap_width,
        y = q95,
        yend = q95
      ),
      color = "black",
      size = 0.7
    ) +
    scale_fill_manual(values = season_colors, drop = FALSE, name = "Season") +
    labs(x = "Date", y = "Sound pressure level (dB re 1µPa)") +
    theme_minimal() +
    base_theme +
    guides(fill = "none") +
    scale_x_date(date_labels = "%Y-%m", date_breaks = "2 month", expand = c(0, 0)) +
    facet_wrap(~ Frequency, scales = "free_y") +
    ylim(y_limits[1], 120)
}

# Chemin pour sauvegarder les graphiques
save_path <- "/Volumes/Extreme SSD/Var temporelle/plot_lunar_month"
dir.create(save_path, recursive = TRUE, showWarnings = FALSE)

# Générer et sauvegarder le plot
p <- plot_lunar_month(df)
file_name <- file.path(save_path, "boxplot_lunar_month_broadband_2.png")
ggsave(file_name, plot = p, width = 9, height = 4, dpi = 300)

############################ SLOW DOWN TEST ####################################################
    
    library(dplyr)
    library(tidyr)
    library(ggplot2)
    library(lubridate)
    library(gghalves)
    library(rstatix)
    
    # Charger les données
    df_commercial <- read.csv("/Volumes/Extreme SSD/AIS Data/csv final/Commercial_for_slowdown.csv")
    df <- read.csv("/Volumes/Extreme SSD/Var temporelle/specific_variables.csv")

    # Sélection des colonnes et nettoyage
    df <- df %>% select(-c("X15000.25000", "X10.25000"))
    df <- df %>% select("date", "X100.1000", "X57.71", "X113.141", "X7500.8500", "X10.100", "X19500.20500", everything())
    df <- df %>% rename_with(~ gsub("^X(\\d+)\\.(\\d+)$", "\\1-\\2 Hz", .), starts_with("X"))
    
    selected_freq <- c("100-1000 Hz", "113-141 Hz", "57-71 Hz")
    
    # Conversion des dates
    df$date <- as.POSIXct(df$date, format="%Y-%m-%d %H:%M:%S")
    df_commercial$IntervalStart <- as.POSIXct(df_commercial$IntervalStart, format="%Y-%m-%d %H:%M:%S")
    
    # Filtrer les dates correspondant à la présence de navires commerciaux
    df <- df %>% filter(date %in% df_commercial$IntervalStart[df_commercial$CommercialVesselPresent == 1])
    
    # Définir les périodes de slowdown et non-slowdown
    nonslowdown_start_1 <- as.POSIXct("2024-05-23 00:00:00")
    nonslowdown_end_1 <- as.POSIXct("2024-05-30 23:55:00")
    
    slowdown_start_1 <- as.POSIXct("2024-06-22 00:00:00")
    slowdown_end_1 <- as.POSIXct("2024-06-30 23:55:00")
    
    #nonslowdown_start_3 <- as.POSIXct("2024-12-16 00:00:00")
    #nonslowdown_end_3 <- as.POSIXct("2024-12-31 23:55:00")
    
    #slowdown_start_3 <- as.POSIXct("2024-11-16 00:00:00")
    #slowdown_end_3 <- as.POSIXct("2024-11-30 23:55:00")
    
    # Filtrer les données pour chaque période
    df_slowdown_1 <- df %>%
      filter(date >= slowdown_start_1 & date <= slowdown_end_1 & Slow_down == "Slow-down period") %>%
      select(Slow_down, all_of(selected_freq))
    
    df_non_slowdown_1 <- df %>%
      filter(date >= nonslowdown_start_1 & date <= nonslowdown_end_1 & Slow_down == "Non slow-down period") %>%
      select(Slow_down, all_of(selected_freq))
    
    #df_slowdown_3 <- df %>%
      #filter(date >= slowdown_start_3 & date <= slowdown_end_3 & Slow_down == "Slow-down period") %>%
      #select(Slow_down, all_of(selected_freq))
    
    #df_non_slowdown_3 <- df %>%
      #filter(date >= nonslowdown_start_3 & date <= nonslowdown_end_3 & Slow_down == "Non slow-down period") %>%
      #select(Slow_down, all_of(selected_freq))
    
    # Combiner les données des différentes périodes
    df_selected <- bind_rows(df_slowdown_1, df_non_slowdown_1)
    
    # Restructurer les données en format long
    df_long <- df_selected %>% pivot_longer(cols = -Slow_down, names_to = "Frequency", values_to = "Value")
    df_long$Frequency <- factor(df_long$Frequency, levels = selected_freq)
    
    # Effectuer le test de Kruskal-Wallis
    kruskal_test <- df_long %>%
      group_by(Frequency) %>%
      kruskal_test(Value ~ Slow_down)
    
    print(kruskal_test)
    
    # Créer le graphique
    plot_Slow_down <- ggplot(df_long, aes(x = Frequency, y = Value, fill = Slow_down)) +
      geom_half_violin(
        aes(x = Frequency, y = Value, split = Slow_down, fill = Slow_down), 
        trim = FALSE, scale = "width", alpha = 0.6, color = NA, position = "identity"
      ) +
      stat_summary(
        fun.data = function(x) {
          return(data.frame(
            y = median(x),
            ymin = quantile(x, 0.05),
            lower = quantile(x, 0.25),
            middle = median(x),
            upper = quantile(x, 0.75),
            ymax = quantile(x, 0.95)
          ))
        },
        geom = "boxplot",
        width = 0.1, 
        position = position_dodge(0.2),
        outlier.shape = 19,
        outlier.size = 1
      ) +
      scale_fill_manual(values = c("Slow-down period" = "skyblue", "Non slow-down period" = "salmon")) +
      labs(x = "frequency band", y = "Sound pressure level (dB re 1µPa)", fill = "Slow_down") +
      theme_minimal() +
      theme(
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(color = "black", size = 0.4), 
        axis.text = element_text(size = 14, face = "bold"), 
        axis.text.x = element_text(size = 12, face = "bold", angle = 0, hjust = 0.5), 
        axis.text.y = element_text(size = 12, face = "bold"), 
        axis.title.x = element_text(size = 14, face = "bold"),
        axis.title.y = element_text(size = 14, face = "bold"),
        legend.position = "top",
        legend.title = element_text(size = 12, face = "bold"),
        legend.text = element_text(size = 11)
      ) +
      guides(fill = guide_legend(override.aes = list(shape = 22, size = 5, color = NA)))
    
    # Sauvegarder le graphique
    save_path <- "/Volumes/Extreme SSD/Var temporelle/kruskal-wallis-tests"
    ggsave(paste0(save_path, "boxplot_SD_vs_NSD.png"), plot = plot_Slow_down, width = 9, height = 6, dpi = 300)
    
############################ TEST + PLOT KRUSKALL WALLIS ##########################################################################
    
    library(dplyr)
    library(ggpubr)
    library(broom)
    library(ggplot2)
    library(tidyr)
    library(gghalves)
    
    df <- read.csv("/Volumes/Extreme SSD/Var temporelle/specific_variables_hourly.csv")
    df <- df %>% dplyr::select(-c("X500.15000", "X15000.25000", "X10.25000"))
    df <- df %>% dplyr::filter(hour >= as.Date("2024-04-24"))
    df <- df %>% dplyr::select("hour","X100.1000", "X57.71", "X113.141", "X7500.8500", "X10.100", "X19500.20500", everything())
    df <- df %>% rename_with(~ gsub("^X(\\d+)\\.(\\d+)$", "\\1-\\2 Hz", .), starts_with("X"))
    
    df$Season <- factor(df$Season, levels = c("Winter", "Summer"))
    df$Day_night <- as.factor(df$Day_night)
    df$Slow_down <- as.factor(df$Slow_down)
    
    excluded_cols <- c("Year","nombre_de_bateaux", "wind_speed", "date", '500-15000', '15000-25000', "Month", "Hour", "Lunar.Month","Lunar.Month.1")
    freq_cols <- setdiff(colnames(df)[sapply(df, is.numeric)], excluded_cols)
    
    perform_kruskal_tests <- function(data, group_var) {
      results <- list()
      
      for (freq in freq_cols) {
        kruskal_test <- kruskal.test(data[[freq]] ~ data[[group_var]])
        result <- tidy(kruskal_test)
        result$Frequency <- freq
        result$Significance <- ifelse(result$p.value < 0.001, "***",
                                      ifelse(result$p.value < 0.01, "**",
                                             ifelse(result$p.value < 0.05, "*", "ns")))
        medians <- data %>%
          group_by(!!sym(group_var)) %>%
          summarize(median_value = median(!!sym(freq), na.rm = TRUE)) %>%
          arrange(desc(median_value))
        
        result$Highest_Median_Class <- medians[[group_var]][1]
        results[[freq]] <- result
      }
      
      return(results)
    }
    
    kruskal_tests_season <- perform_kruskal_tests(df %>% filter(Season %in% c("Winter", "Summer")), "Season")
    kruskal_tests_day_night <- perform_kruskal_tests(df, "Day_night")
    kruskal_tests_slow_down <- perform_kruskal_tests(df, "Slow_down")
    
    convert_to_df <- function(results, comparison) {
      df <- do.call(rbind, results)
      df$Comparison <- comparison
      return(df)
    }
    
    df_kruskal_tests_season <- convert_to_df(kruskal_tests_season, "Winter vs Summer")
    df_kruskal_tests_day_night <- convert_to_df(kruskal_tests_day_night, "Day vs Night")
    df_kruskal_tests_slow_down <- convert_to_df(kruskal_tests_slow_down, "Slow-down vs Non Slow-down")
    
    all_kruskal_tests <- bind_rows(df_kruskal_tests_season, df_kruskal_tests_day_night, df_kruskal_tests_slow_down)
    
    all_kruskal_tests <- all_kruskal_tests %>%
      dplyr::select(Frequency, Comparison, statistic, parameter, p.value, Significance, Highest_Median_Class)
    
    save_path <- "/Volumes/Extreme SSD/Acoustics results/Var temporelle/kruskal-wallis-tests/"
    
    if (!dir.exists(save_path)) {
      dir.create(save_path, recursive = TRUE)
    }
    
    write.csv(all_kruskal_tests, paste0(save_path, "summary_kruskal_wallis_tests.csv"), row.names = FALSE)
    
    
    #BOXPLOT 
    create_plot <- function(data, filter_column, filter_values, plot_title, save_filename, fill_colors, selected_freq) {
      df_selected <- data %>%
        filter(!!sym(filter_column) %in% filter_values) %>%
        dplyr::select(!!sym(filter_column), all_of(selected_freq))
      df_long <- df_selected %>%
        pivot_longer(cols = -!!sym(filter_column), names_to = "Frequency", values_to = "Value")
      df_long$Frequency <- factor(df_long$Frequency, levels = selected_freq)
      
      plot <- ggplot(df_long, aes(x = Frequency, y = Value, fill = !!sym(filter_column))) +
        geom_half_violin(
          aes(x = Frequency, y = Value, split = !!sym(filter_column), fill = !!sym(filter_column)), 
          trim = FALSE, scale = "width", alpha = 0.6, color = NA, position = "identity"
        ) +
        geom_boxplot(aes(x = Frequency, y = Value, fill = !!sym(filter_column)), width = 0.1, position = position_dodge(0.2), outlier.shape = 19, outlier.size = 1) +
        scale_fill_manual(values = fill_colors) +
        labs(x = "frequency band", y = "Sound pressure level (dB re 1µPa)", fill = plot_title) +
        theme_minimal() +
        theme(
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          axis.line = element_line(color = "black", size = 0.4), 
          axis.text = element_text(size = 14, face = "bold"), 
          axis.text.x = element_text(size = 12, face = "bold", angle = 0, hjust = 0.5), 
          axis.text.y = element_text(size = 12, face = "bold"), 
          axis.title.x = element_text(size = 14, face = "bold"),
          axis.title.y = element_text(size = 14, face = "bold"),
          legend.position = "top",
          legend.title = element_text(size = 12, face = "bold"),
          legend.text = element_text(size = 11)
        ) +
        guides(fill = guide_legend(override.aes = list(shape = 22, size = 5, color = NA)))
      
      save_path <- "/Users/mathiaspouly/Desktop/SOUNDSCAPE RESULTS/Var temporelle/kruskal-wallis-tests"
      ggsave(paste0(save_path, save_filename), plot = plot, width = 6, height = 4, dpi = 300)
    }
    
    df <- df %>% dplyr::select("hour","100-1000 Hz", "57-71 Hz", "113-141 Hz", "7500-8500 Hz", "10-100 Hz", "19500-20500 Hz", everything())
    
    create_plot(df, "Season", c("Winter", "Summer"), "Season", "boxplot_winter_vs_summer.png", c("Winter" = "#A9E9FF", "Summer" = "#FFE1A9"), c("100-1000 Hz", "57-71 Hz", "113-141 Hz", "7500-8500 Hz", "10-100 Hz", "19500-20500 Hz"))
    create_plot(df, "Day_night", c("Day", "Night"), "Day_night", "boxplot_day_vs_night.png", c("Day" = "#FFE993", "Night" = "#6B8EC2"), c("100-1000 Hz", "57-71 Hz", "113-141 Hz", "7500-8500 Hz", "10-100 Hz", "19500-20500 Hz"))

    
############################ TEST MONTH WITH PERCENTILE WITHOUT OUTLIERS ####
    
    library(dplyr)
    library(ggpubr)
    library(broom)
    library(ggplot2)
    library(tidyr)
    library(gghalves)

    # BOXPLOT
    create_plot <- function(data, filter_column, filter_values, plot_title, save_filename, fill_colors, selected_freq) {
      df_selected <- data %>%
        filter(!!sym(filter_column) %in% filter_values) %>%
        select(!!sym(filter_column), all_of(selected_freq))
      df_long <- df_selected %>%
        pivot_longer(cols = -!!sym(filter_column), names_to = "Frequency", values_to = "Value")
      df_long$Frequency <- factor(df_long$Frequency, levels = selected_freq)
      
      plot <- ggplot(df_long, aes(x = Frequency, y = Value, fill = !!sym(filter_column))) +
        geom_half_violin(
          aes(x = Frequency, y = Value, split = !!sym(filter_column), fill = !!sym(filter_column)), 
          trim = FALSE, scale = "width", alpha = 0.6, color = NA, position = "identity"
        ) +
        stat_summary(
          fun.data = function(x) {
            return(data.frame(
              y = median(x),
              ymin = quantile(x, 0.05),
              lower = quantile(x, 0.25),
              middle = median(x),
              upper = quantile(x, 0.75),
              ymax = quantile(x, 0.95)
            ))
          },
          geom = "boxplot",
          width = 0.1, 
          position = position_dodge(0.2),
          outlier.shape = 19,
          outlier.size = 1
        ) +
        scale_fill_manual(values = fill_colors) +
        labs(x = "frequency band", y = "Sound pressure level (dB re 1µPa)", fill = plot_title) +
        theme_minimal() +
        theme(
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          axis.line = element_line(color = "black", size = 0.4), 
          axis.text = element_text(size = 14, face = "bold"), 
          axis.text.x = element_text(size = 12, face = "bold", angle = 0, hjust = 0.5), 
          axis.text.y = element_text(size = 12, face = "bold"), 
          axis.title.x = element_text(size = 14, face = "bold"),
          axis.title.y = element_text(size = 14, face = "bold"),
          legend.position = "top",
          legend.title = element_text(size = 12, face = "bold"),
          legend.text = element_text(size = 11)
        ) +
        guides(fill = guide_legend(override.aes = list(shape = 22, size = 5, color = NA)))
      
      save_path <- "/Users/mathiaspouly/Desktop/SOUNDSCAPE RESULTS/Var temporelle/kruskal-wallis-tests"
      ggsave(paste0(save_path, save_filename), plot = plot, width = 9, height = 6, dpi = 300)
    }
    
    create_plot(df, "Season", c("Winter", "Summer"), "Season", "boxplot_winter_vs_summer.png", c("Winter" = "#A9E9FF", "Summer" = "#FFE1A9"), c("100-1000 Hz", "57-71 Hz", "113-141 Hz", "7500-8500 Hz", "10-100 Hz", "19500-20500 Hz"))
    create_plot(df, "Day_night", c("Day", "Night"), "Day_night", "boxplot_day_vs_night.png", c("Day" = "#FFE993", "Night" = "#6B8EC2"), c("100-1000 Hz", "57-71 Hz", "113-141 Hz", "7500-8500 Hz", "10-100 Hz", "19500-20500 Hz"))
    
    
######### tout les diff #####
    
    percentiles_by_class <- function(data, group_var) {
  data_long <- data %>%
    pivot_longer(cols = all_of(freq_cols), names_to = "Frequency", values_to = "Value")
  
  percentiles <- data_long %>%
    group_by(Frequency, !!sym(group_var)) %>%
    summarise(
      L5 = quantile(Value, 0.05, na.rm=TRUE),
      L25 = quantile(Value, 0.25, na.rm=TRUE),
      L50 = quantile(Value, 0.50, na.rm=TRUE),
      L75 = quantile(Value, 0.75, na.rm=TRUE),
      L95 = quantile(Value, 0.95, na.rm=TRUE),
      .groups = "drop"
    )
  colnames(percentiles)[2] <- "Class"
  return(percentiles)
}

# Exemples d'utilisation :
percentiles_season <- percentiles_by_class(df %>% filter(Season %in% c("Winter", "Summer")), "Season")
percentiles_daynight <- percentiles_by_class(df, "Day_night")
percentiles_slowdown <- percentiles_by_class(df, "Slow_down")

# Fonction pour calculer les différences entre deux classes
diff_percentiles <- function(percentile_df, class1, class2) {
  df_wide <- percentile_df %>%
    filter(Class %in% c(class1, class2)) %>%
    pivot_wider(names_from = Class, values_from = c(L5, L25, L50, L75, L95))
  
  # Calcul des différences (class2 - class1)
  df_wide <- df_wide %>%
    mutate(
      Diff_L5 = !!sym(paste0("L5_", class2)) - !!sym(paste0("L5_", class1)),
      Diff_L25 = !!sym(paste0("L25_", class2)) - !!sym(paste0("L25_", class1)),
      Diff_L50 = !!sym(paste0("L50_", class2)) - !!sym(paste0("L50_", class1)),
      Diff_L75 = !!sym(paste0("L75_", class2)) - !!sym(paste0("L75_", class1)),
      Diff_L95 = !!sym(paste0("L95_", class2)) - !!sym(paste0("L95_", class1))
    ) %>%
    select(Frequency, starts_with("Diff_"))
  return(df_wide)
}

# Exemples pour tes comparaisons
diffs_season <- diff_percentiles(percentiles_season, "Winter", "Summer")
diffs_daynight <- diff_percentiles(percentiles_daynight, "Day", "Night")



############################ LAST PLOT abiotic ########

library(dplyr)
library(tidyr)
library(ggplot2)
library(gghalves)
library(ggpubr)

df <- read.csv("/Volumes/Extreme SSD/Var temporelle/specific_variables_hourly.csv")
df <- df %>% dplyr::filter(hour >= as.Date("2024-04-24"))
df <- df %>% rename_with(~ gsub("^X(\\d+)\\.(\\d+)$", "\\1-\\2 Hz", .), starts_with("X"))
selected_freq <- c("10-100 Hz", "7500-8500 Hz", "19500-20500 Hz") #"X100.1000", "X57.71", "X113.141"

base_theme <- theme_bw(base_size = 13) +
  theme(
    panel.border = element_rect(color = "black", size = 0.6),
    panel.grid.major = element_line(color = "grey80"),
    panel.grid.minor = element_blank(),
    axis.title = element_text(size = 13, face = "bold"),
    axis.text = element_text(size = 11),
    plot.title = element_text(size = 15, face = "bold", hjust = 0.5),
    strip.background = element_rect(fill = "grey85", color = "black"),
    strip.text = element_text(face = "bold", size = 12),
    legend.position = "bottom"
  )

# ---- Préparer données Season
df_season <- df %>%
  dplyr::filter(Season %in% c("Winter", "Summer")) %>%
  dplyr::select(Season, dplyr::all_of(selected_freq)) %>%
  tidyr::pivot_longer(cols = dplyr::all_of(selected_freq), names_to = "Frequency", values_to = "Value")
df_season$Frequency <- factor(df_season$Frequency, levels = selected_freq)
df_season$Season <- factor(df_season$Season, levels = c("Winter", "Summer"))

# ---- Préparer données Day/Night
df_dn <- df %>%
  dplyr::filter(Day_night %in% c("Day", "Night")) %>%
  dplyr::select(Day_night, dplyr::all_of(selected_freq)) %>%
  tidyr::pivot_longer(cols = dplyr::all_of(selected_freq), names_to = "Frequency", values_to = "Value")
df_dn$Frequency <- factor(df_dn$Frequency, levels = selected_freq)
df_dn$Day_night <- factor(df_dn$Day_night, levels = c("Day", "Night"))

# ---- Fonction quantile pour stat_summary
my_quantiles <- function(x) {
  data.frame(
    y = median(x, na.rm = TRUE),
    ymin = quantile(x, 0.05, na.rm = TRUE),
    lower = quantile(x, 0.25, na.rm = TRUE),
    middle = median(x, na.rm = TRUE),
    upper = quantile(x, 0.75, na.rm = TRUE),
    ymax = quantile(x, 0.95, na.rm = TRUE)
  )
}


library(ggnewscale)

# ---- Plot Season (Winter à gauche, Summer à droite)
p1 <- ggplot() +
  gghalves::geom_half_violin(
    data = dplyr::filter(df_season, Season == "Winter"),
    aes(x = Frequency, y = Value, fill = Season),
    side = "l", trim = FALSE, scale = "width", alpha = 0.6, color = NA
  ) +
  gghalves::geom_half_violin(
    data = dplyr::filter(df_season, Season == "Summer"),
    aes(x = Frequency, y = Value, fill = Season),
    side = "r", trim = FALSE, scale = "width", alpha = 0.6, color = NA
  ) +
  stat_summary(
    data = df_season,
    fun.data = my_quantiles,
    geom = "boxplot",
    aes(x = Frequency, y = Value, fill = Season),
    width = 0.1, position = position_dodge(0.2),
    outlier.shape = 19, outlier.size = 1
  ) +
  scale_x_discrete(limits = selected_freq) +  # Fixe l'ordre et l'échelle x
  scale_fill_manual(values = c("Winter" = "#A9E9FF", "Summer" = "#FFE1A9")) +
  labs(title = "Winter vs Summer", x = "Frequency band", y = "SPL (dB re 1µPa)", fill = "Season") +
  base_theme +
  guides(fill = guide_legend(override.aes = list(shape = 22, size = 5, color = NA)))

# ---- Plot Day/Night (Day à gauche, Night à droite)
p2 <- ggplot() +
  gghalves::geom_half_violin(
    data = dplyr::filter(df_dn, Day_night == "Day"),
    aes(x = Frequency, y = Value, fill = Day_night),
    side = "l", trim = FALSE, scale = "width", alpha = 0.6, color = NA
  ) +
  gghalves::geom_half_violin(
    data = dplyr::filter(df_dn, Day_night == "Night"),
    aes(x = Frequency, y = Value, fill = Day_night),
    side = "r", trim = FALSE, scale = "width", alpha = 0.6, color = NA
  ) +
  stat_summary(
    data = df_dn,
    fun.data = my_quantiles,
    geom = "boxplot",
    aes(x = Frequency, y = Value, fill = Day_night),
    width = 0.1, position = position_dodge(0.2),
    outlier.shape = 19, outlier.size = 1
  ) +
  scale_x_discrete(limits = selected_freq) +  # Fixe l'ordre et l'échelle x
  scale_fill_manual(values = c("Day" = "#FFE913", "Night" = "#6B8EC2")) +
  labs(title = "Day vs Night", x = "Frequency band", y = NULL, fill = "Day/Night") +
  base_theme +
  # On masque l'axe y ici :
  theme(axis.title.y = element_blank()) +
  guides(fill = guide_legend(override.aes = list(shape = 22, size = 5, color = NA)))

# ---- Combine plots
final_plot <- ggpubr::ggarrange(
  p1, p2,
  ncol = 2, nrow = 1,
  common.legend = FALSE, align = "v"
)

# ---- Sauvegarde (optionnel)
ggplot2::ggsave("/Volumes/Extreme SSD/Var temporelle/kruskal-wallis-tests/abiotic.png", plot = final_plot, width = 11, height = 6, dpi = 300)

# ---- Affiche dans R
print(final_plot)



############################ LAST PLOT traffic ########

library(dplyr)
library(tidyr)
library(ggplot2)
library(gghalves)
library(ggpubr)

df <- read.csv("/Volumes/Extreme SSD/Var temporelle/specific_variables_hourly.csv")
df <- df %>% dplyr::filter(hour >= as.Date("2024-04-24"))
df <- df %>% rename_with(~ gsub("^X(\\d+)\\.(\\d+)$", "\\1-\\2 Hz", .), starts_with("X"))
selected_freq <- c("100-1000 Hz", "57-71 Hz", "113-141 Hz") 

base_theme <- theme_bw(base_size = 13) +
  theme(
    panel.border = element_rect(color = "black", size = 0.6),
    panel.grid.major = element_line(color = "grey80"),
    panel.grid.minor = element_blank(),
    axis.title = element_text(size = 13, face = "bold"),
    axis.text = element_text(size = 11),
    plot.title = element_text(size = 15, face = "bold", hjust = 0.5),
    strip.background = element_rect(fill = "grey85", color = "black"),
    strip.text = element_text(face = "bold", size = 12),
    legend.position = "bottom"
  )

# ---- Préparer données Season
df_season <- df %>%
  dplyr::filter(Season %in% c("Winter", "Summer")) %>%
  dplyr::select(Season, dplyr::all_of(selected_freq)) %>%
  tidyr::pivot_longer(cols = dplyr::all_of(selected_freq), names_to = "Frequency", values_to = "Value")
df_season$Frequency <- factor(df_season$Frequency, levels = selected_freq)
df_season$Season <- factor(df_season$Season, levels = c("Winter", "Summer"))

# ---- Préparer données Day/Night
df_dn <- df %>%
  dplyr::filter(Day_night %in% c("Day", "Night")) %>%
  dplyr::select(Day_night, dplyr::all_of(selected_freq)) %>%
  tidyr::pivot_longer(cols = dplyr::all_of(selected_freq), names_to = "Frequency", values_to = "Value")
df_dn$Frequency <- factor(df_dn$Frequency, levels = selected_freq)
df_dn$Day_night <- factor(df_dn$Day_night, levels = c("Day", "Night"))

# ---- Fonction quantile pour stat_summary
my_quantiles <- function(x) {
  data.frame(
    y = median(x, na.rm = TRUE),
    ymin = quantile(x, 0.05, na.rm = TRUE),
    lower = quantile(x, 0.25, na.rm = TRUE),
    middle = median(x, na.rm = TRUE),
    upper = quantile(x, 0.75, na.rm = TRUE),
    ymax = quantile(x, 0.95, na.rm = TRUE)
  )
}



library(ggnewscale)

# ---- Plot Season (Winter à gauche, Summer à droite)
p1 <- ggplot() +
  gghalves::geom_half_violin(
    data = dplyr::filter(df_season, Season == "Winter"),
    aes(x = Frequency, y = Value, fill = Season),
    side = "l", trim = FALSE, scale = "width", alpha = 0.6, color = NA
  ) +
  gghalves::geom_half_violin(
    data = dplyr::filter(df_season, Season == "Summer"),
    aes(x = Frequency, y = Value, fill = Season),
    side = "r", trim = FALSE, scale = "width", alpha = 0.6, color = NA
  ) +
  stat_summary(
    data = df_season,
    fun.data = my_quantiles,
    geom = "boxplot",
    aes(x = Frequency, y = Value, fill = Season),
    width = 0.1, position = position_dodge(0.2),
    outlier.shape = 19, outlier.size = 1
  ) +
  scale_x_discrete(limits = selected_freq) +  # Fixe l'ordre et l'échelle x
  scale_fill_manual(values = c("Winter" = "#A9E9FF", "Summer" = "#FFE1A9")) +
  labs(title = "Winter vs Summer", x = "Frequency band", y = "SPL (dB re 1µPa)", fill = "Season") +
  base_theme +
  guides(fill = guide_legend(override.aes = list(shape = 22, size = 5, color = NA)))

# ---- Plot Day/Night (Day à gauche, Night à droite)
p2 <- ggplot() +
  gghalves::geom_half_violin(
    data = dplyr::filter(df_dn, Day_night == "Day"),
    aes(x = Frequency, y = Value, fill = Day_night),
    side = "l", trim = FALSE, scale = "width", alpha = 0.6, color = NA
  ) +
  gghalves::geom_half_violin(
    data = dplyr::filter(df_dn, Day_night == "Night"),
    aes(x = Frequency, y = Value, fill = Day_night),
    side = "r", trim = FALSE, scale = "width", alpha = 0.6, color = NA
  ) +
  stat_summary(
    data = df_dn,
    fun.data = my_quantiles,
    geom = "boxplot",
    aes(x = Frequency, y = Value, fill = Day_night),
    width = 0.1, position = position_dodge(0.2),
    outlier.shape = 19, outlier.size = 1
  ) +
  scale_x_discrete(limits = selected_freq) +  # Fixe l'ordre et l'échelle x
  scale_fill_manual(values = c("Day" = "#FFE913", "Night" = "#6B8EC2")) +
  labs(title = "Day vs Night", x = "Frequency band", y = NULL, fill = "Day/Night") +
  base_theme +
  # On masque l'axe y ici :
  theme(axis.title.y = element_blank()) +
  guides(fill = guide_legend(override.aes = list(shape = 22, size = 5, color = NA)))



df_commercial <- read.csv("/Volumes/Extreme SSD/AIS Data/csv final/Commercial_for_slowdown.csv")
df <- read.csv("/Volumes/Extreme SSD/Var temporelle/specific_variables.csv")

df <- df %>% select(-c("X15000.25000", "X10.25000"))
df <- df %>% select("date", "X100.1000", "X57.71", "X113.141", "X7500.8500", "X10.100", "X19500.20500", everything())
df <- df %>% rename_with(~ gsub("^X(\\d+)\\.(\\d+)$", "\\1-\\2 Hz", .), starts_with("X"))

selected_freq <- c("100-1000 Hz", "113-141 Hz", "57-71 Hz")

df$date <- as.POSIXct(df$date, format="%Y-%m-%d %H:%M:%S")
df_commercial$IntervalStart <- as.POSIXct(df_commercial$IntervalStart, format="%Y-%m-%d %H:%M:%S")

df <- df %>% filter(date %in% df_commercial$IntervalStart[df_commercial$CommercialVesselPresent == 1])

nonslowdown_start_1 <- as.POSIXct("2024-05-23 00:00:00")
nonslowdown_end_1 <- as.POSIXct("2024-05-30 23:55:00")

slowdown_start_1 <- as.POSIXct("2024-06-22 00:00:00")
slowdown_end_1 <- as.POSIXct("2024-06-30 23:55:00")

# Filtrer les données pour chaque période
df_slowdown_1 <- df %>%
  filter(date >= slowdown_start_1 & date <= slowdown_end_1 & Slow_down == "Slow-down period") %>%
  select(Slow_down, all_of(selected_freq))

df_non_slowdown_1 <- df %>%
  filter(date >= nonslowdown_start_1 & date <= nonslowdown_end_1 & Slow_down == "Non slow-down period") %>%
  select(Slow_down, all_of(selected_freq))

df_selected <- bind_rows(df_slowdown_1, df_non_slowdown_1)

df_long <- df_selected %>% pivot_longer(cols = -Slow_down, names_to = "Frequency", values_to = "Value")
df_long$Frequency <- factor(df_long$Frequency, levels = selected_freq)
df_long$Slow_down <- factor(df_long$Slow_down, levels = c("Slow-down period", "Non slow-down period"))

p3 <- ggplot() +
  gghalves::geom_half_violin(
    data = dplyr::filter(df_long, Slow_down == "Slow-down period"),
    aes(x = Frequency, y = Value, fill = Slow_down),
    side = "l", trim = FALSE, scale = "width", alpha = 0.6, color = NA
  ) +
  gghalves::geom_half_violin(
    data = dplyr::filter(df_long, Slow_down == "Non slow-down period"),
    aes(x = Frequency, y = Value, fill = Slow_down),
    side = "r", trim = FALSE, scale = "width", alpha = 0.6, color = NA
  ) +
  stat_summary(
    data = df_long,
    fun.data = my_quantiles,
    geom = "boxplot",
    aes(x = Frequency, y = Value, fill = Slow_down),
    width = 0.1,
    position = position_dodge(0.2),
    outlier.shape = 19,
    outlier.size = 1
  ) +
  scale_x_discrete(limits = selected_freq) +
  scale_fill_manual(values = c("Slow-down period" = "skyblue", "Non slow-down period" = "salmon")) +
  labs(title = "Slow-down vs Non slow-down", x = "Frequency band", y = NULL, fill = "Mandatory period") +
  base_theme +
  theme(axis.title.y = element_blank()) +
  guides(fill = guide_legend(override.aes = list(shape = 22, size = 5, color = NA)))

# ---- Combine plots
final_plot <- ggpubr::ggarrange(
  p1, p2, p3,
  ncol = 2, nrow = 2,
  common.legend = FALSE, align = "v"
)

# ---- Sauvegarde (optionnel)
ggplot2::ggsave("/Volumes/Extreme SSD/Var temporelle/kruskal-wallis-tests/traffic.png", plot = final_plot, width = 11, height = 9, dpi = 300)

# ---- Affiche dans R
print(final_plot)







