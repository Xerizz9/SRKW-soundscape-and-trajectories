#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""
Created on Thu Feb 20 13:51:47 2025

@author: mathiaspouly
"""

""" 

RI hydrophone detection :
    
    Coordonnées (48.73531, -123.16499) -> gridX: 267.0, gridY: 346.0
    Coordonnées (48.59059, -123.38346) -> gridX: 217.0, gridY: 334.0


RI hydrophone location : 
    
    Coordonnées (48.66299863, -123.27438109) -> gridX: 242.0, gridY: 340.0


RI, HS, SC, BP all:
    
    Coordonnées (48.875455, -123.4528) -> gridX: 242.0, gridY: 394.0
    Coordonnées (48.412482, -122.933933) -> gridX: 260.0, gridY: 267.0
    
    Coordonnées (48.875455, -123.4528) -> gridX: 205.0, gridY: 405.0
    Coordonnées (48.412482, -122.933933) -> gridX: 300.0, gridY: 250.0

"""


#%% Salish sea cast --> Coordinates

import pandas as pd
from geopy.distance import geodesic

def load_csv(file_path):
    """Load the CSV file and return a DataFrame."""
    return pd.read_csv(file_path)

def clean_data(data):
    """Clean the data by converting latitude and longitude to numeric, coercing errors."""
    data['latitude'] = pd.to_numeric(data['latitude'], errors='coerce')
    data['longitude'] = pd.to_numeric(data['longitude'], errors='coerce')
    # Drop rows with NaN values in latitude or longitude
    data = data.dropna(subset=['latitude', 'longitude'])
    return data

def find_closest_grid_coordinates(data, lat, lon):
    """Find the closest grid coordinates (gridX, gridY) for the given latitude and longitude."""
    # Calculate the distance between the given point and all points in the DataFrame
    data['distance'] = data.apply(lambda row: geodesic((lat, lon), (row['latitude'], row['longitude'])).meters, axis=1)
    # Find the row with the minimum distance
    closest_row = data.loc[data['distance'].idxmin()]
    return closest_row['gridX'], closest_row['gridY']

# Chemin du fichier CSV
file_path = '/Volumes/Extreme SSD/Environmental Data/Salishseacast coordinates.csv'

# Charger le fichier CSV
data = load_csv(file_path)

# Nettoyer les données
data = clean_data(data)

# Coordonnées fournies
coordinates = [
    (48.875455, -123.452800),
    (48.412482, -122.933933)
]

# Convertir les coordonnées en gridX et gridY
for lat, lon in coordinates:
    gridX, gridY = find_closest_grid_coordinates(data, lat, lon)
    print(f'Coordonnées ({lat}, {lon}) -> gridX: {gridX}, gridY: {gridY}')
    


#%%



""" FOR SOUNDSCAPE """

#%%%#################################### Current speed ######################################################################################################
""" TOUT DES TRUCS DE CHUNK CAR TROP BIG COMME DATASET CA UTILISE TROP DE MÉMOIRE """

import pandas as pd
import numpy as np

# Définir la taille des morceaux
chunksize = 10**6  # Par exemple, 1 million de lignes par morceau

# Lire le fichier en morceaux
df_v_chunks = pd.read_csv('/Volumes/Extreme SSD/Environmental Data/Current/ubcSSg3DvGridFields1hV21-11_4c24_039f_648f.csv', chunksize=chunksize, low_memory=False)
df_u_chunks = pd.read_csv('/Volumes/Extreme SSD/Environmental Data/Current/ubcSSg3DuGridFields1hV21-11_6bdd_6ed6_e25d.csv', chunksize=chunksize, low_memory=False)

# Initialiser des DataFrames vides pour stocker les résultats
df_v_15m_all = pd.DataFrame()
df_u_15m_all = pd.DataFrame()

# Traiter chaque morceau pour df_v
for chunk in df_v_chunks:
    # Vérifier si la deuxième ligne existe avant de la supprimer
    if len(chunk) > 1:
        chunk = chunk.drop(chunk.index[1]).reset_index(drop=True)
    # Filtrer les données pour obtenir uniquement celles à 15m de profondeur
    df_v_15m_chunk = chunk[chunk['depth'] == 15.634288]
    # Concaténer les résultats
    df_v_15m_all = pd.concat([df_v_15m_all, df_v_15m_chunk], ignore_index=True)

# Traiter chaque morceau pour df_u
for chunk in df_u_chunks:
    # Vérifier si la deuxième ligne existe avant de la supprimer
    if len(chunk) > 1:
        chunk = chunk.drop(chunk.index[1]).reset_index(drop=True)
    # Filtrer les données pour obtenir uniquement celles à 15m de profondeur
    df_u_15m_chunk = chunk[chunk['depth'] == 15.634288]
    # Concaténer les résultats
    df_u_15m_all = pd.concat([df_u_15m_all, df_u_15m_chunk], ignore_index=True)

# Fusionner les deux DataFrames sur les colonnes 'time', 'gridX', et 'gridY'
df_merged = pd.merge(df_v_15m_all, df_u_15m_all, on=['time', 'gridX', 'gridY'])

# Calculer la vitesse du courant
df_merged['current_speed'] = np.sqrt(df_merged['uVelocity']**2 + df_merged['vVelocity']**2)

# Moyenne des vitesses du courant pour chaque heure
df_hourly_avg = df_merged.groupby('time')['current_speed'].mean().reset_index()

# Avancer la colonne 'time' de 30 minutes
df_hourly_avg['time'] = pd.to_datetime(df_hourly_avg['time'])
df_hourly_avg['time'] = df_hourly_avg['time'] - pd.Timedelta(minutes=30)

# Afficher les premières lignes du DataFrame final
print(df_hourly_avg.head())

# Enregistrer le DataFrame final dans un fichier CSV
df_hourly_avg.to_csv('/Volumes/Extreme SSD/Environmental Data/Current/current_speed_SSC.csv', index=False)


#%%#################################### WIND and Precipitation Salishseacast ######################################################################################################

import cdsapi
import pandas as pd
import xarray as xr
import numpy as np


csv_path = "/Volumes/Extreme SSD/Environmental Data/Wind/wind_SSC.csv"

df = pd.read_csv(csv_path)

print(df.head())

if "time" in df.columns and "u_wind" in df.columns and "v_wind" in df.columns:
    df["wind_speed"] = np.sqrt(df["u_wind"]**2 + df["v_wind"]**2)
    df = df[["time", "wind_speed", "precip"]]
    output_path = "/Volumes/Extreme SSD/Environmental Data/Wind/wind_precip_SSC.csv"
    df.to_csv(output_path, index=False)

    print(f"Fichier sauvegardé avec succès : {output_path}")
else:
    print("Les colonnes 'time', 'u10' et 'v10' ne sont pas trouvées dans le fichier CSV.")
   
    
#%%#################################### WIND and Precipitation Salishseacast ######################################################################################################

import cdsapi
import pandas as pd
import xarray as xr
import numpy as np


csv_path = "/Volumes/Extreme SSD/Environmental Data/Wind/wind_SSC.csv"

df = pd.read_csv(csv_path)

print(df.head())

if "time" in df.columns and "u_wind" in df.columns and "v_wind" in df.columns:
    df["wind_speed"] = np.sqrt(df["u_wind"]**2 + df["v_wind"]**2)
    df = df[["time", "wind_speed", "precip"]]
    output_path = "/Volumes/Extreme SSD/Environmental Data/Wind/wind_precip_SSC.csv"
    df.to_csv(output_path, index=False)

    print(f"Fichier sauvegardé avec succès : {output_path}")
else:
    print("Les colonnes 'time', 'u10' et 'v10' ne sont pas trouvées dans le fichier CSV.")
   


#%%#################################### WIND ######################################################################################################
    
import cdsapi
import pandas as pd
import xarray as xr
import numpy as np


dataset = "reanalysis-era5-single-levels"
request = {
    "product_type": ["reanalysis"],
    "variable": [
        "10m_u_component_of_wind",
        "10m_v_component_of_wind"
    ],
    "year": ["2023","2024", "2025"],
    "month": [
        "01", "02", "03",
        "04", "05","06", 
        "07", "08", "09", 
        "10","11", "12"
    ],
    "day": [
        "01", "02", "03",
        "04", "05", "06",
        "07", "08", "09",
        "10", "11", "12",
        "13", "14", "15",
        "16", "17", "18",
        "19", "20", "21",
        "22", "23", "24",
        "25", "26", "27",
        "28", "29", "30",
        "31"
    ],
    "time": [
        "00:00", "01:00", "02:00",
        "03:00", "04:00", "05:00",
        "06:00", "07:00", "08:00",
        "09:00", "10:00", "11:00",
        "12:00", "13:00", "14:00",
        "15:00", "16:00", "17:00",
        "18:00", "19:00", "20:00",
        "21:00", "22:00", "23:00"
    ],
    "data_format": "grib",
    "download_format": "unarchived",
    "area": [48.735, -123.375, 48.591, -123.173]
}

client = cdsapi.Client()
client.retrieve(dataset, request).download()

# Initialize the CDS API client and download the data
grib_file = "/Users/mathiaspouly/Downloads/wind.grib" #METTRE LE GRIB FILE TELECHARGÉ

# Convert the GRIB file to a pandas DataFrame
ds = xr.open_dataset(grib_file, engine='cfgrib')
df = ds.to_dataframe().reset_index()

# Define the CSV output path
csv_output_path = "/Volumes/Extreme SSD/Environmental Data/Wind/wind.csv"

# Save the DataFrame to a CSV file
df.to_csv(csv_output_path, index=False)

print(f"Data has been successfully saved to {csv_output_path}")


# Chemin du fichier CSV
csv_path = "/Volumes/Extreme SSD/Environmental Data/Wind/wind.csv"

# Charger les données
df = pd.read_csv(csv_path)

# Vérifier les premières lignes du fichier
print(df.head())

# Vérifier que les colonnes nécessaires existent
if "time" in df.columns and "u10" in df.columns and "v10" in df.columns:
    # Calcul de la vitesse du vent
    df["wind_speed"] = np.sqrt(df["u10"]**2 + df["v10"]**2)
    
    # Sélectionner uniquement les colonnes "date" et "wind_speed"
    df = df[["time", "wind_speed"]]
    
    # Sauvegarde dans un nouveau fichier CSV
    output_path = "/Volumes/Extreme SSD/Environmental Data/Wind/wind_speed_only.csv"
    df.to_csv(output_path, index=False)

    print(f"Fichier sauvegardé avec succès : {output_path}")
else:
    print("Les colonnes 'time', 'u10' et 'v10' ne sont pas trouvées dans le fichier CSV.")
    


#%%#################################### Precipitation ######################################################################################################

import cdsapi

dataset = "reanalysis-era5-single-levels"
request = {
    "product_type": ["reanalysis"],
    "variable": ["total_precipitation"],
    "year": ["2023","2024", "2025"],
    "month": [
        "01", "02", "03",
        "04", "05","06", 
        "07", "08", "09", 
        "10","11", "12"
    ],
    "day": [
        "01", "02", "03",
        "04", "05", "06",
        "07", "08", "09",
        "10", "11", "12",
        "13", "14", "15",
        "16", "17", "18",
        "19", "20", "21",
        "22", "23", "24",
        "25", "26", "27",
        "28", "29", "30",
        "31"
    ],
    "time": [
        "00:00", "01:00", "02:00",
        "03:00", "04:00", "05:00",
        "06:00", "07:00", "08:00",
        "09:00", "10:00", "11:00",
        "12:00", "13:00", "14:00",
        "15:00", "16:00", "17:00",
        "18:00", "19:00", "20:00",
        "21:00", "22:00", "23:00"
    ],
    "data_format": "grib",
    "download_format": "unarchived",
    "area": [48.735, -123.375, 48.591, -123.173]
}

client = cdsapi.Client()
client.retrieve(dataset, request).download()

# Initialize the CDS API client and download the data
grib_file = "/Users/mathiaspouly/Downloads/rain.grib"

# Convert the GRIB file to a pandas DataFrame
ds = xr.open_dataset(grib_file, engine='cfgrib')
df = ds.to_dataframe().reset_index()

# Define the CSV output path
csv_output_path = "/Volumes/Extreme SSD/Environmental Data/Rain/rain.csv"

# Save the DataFrame to a CSV file
df.to_csv(csv_output_path, index=False)

print(f"Data has been successfully saved to {csv_output_path}")

#%%#################################### Tidal variation aggregation from Canada gov ##################################################################################################

import os
import pandas as pd
import chardet

# Chemin des fichiers CSV hebdomadaires
weekly_csv_path = '/Volumes/Extreme SSD/Environmental Data/tidal variation/WEEKLY'
# Chemin de sortie pour le fichier CSV agrégé
aggregated_csv_path = '/Volumes/Extreme SSD/Environmental Data/tidal variation/tidal_data.csv'

# Lire tous les fichiers CSV dans le dossier spécifié
csv_files = [f for f in os.listdir(weekly_csv_path) if f.endswith('.csv')]

# Liste pour stocker les DataFrames
data_frames = []

# Fonction pour détecter l'encodage d'un fichier
def detect_encoding(file_path):
    with open(file_path, 'rb') as f:
        raw_data = f.read(10000)  # Lire les premiers 10000 octets
    result = chardet.detect(raw_data)
    return result['encoding']

# Lire chaque fichier CSV et l'ajouter à la liste des DataFrames
for csv_file in csv_files:
    file_path = os.path.join(weekly_csv_path, csv_file)
    encoding = detect_encoding(file_path)
    try:
        df = pd.read_csv(file_path, parse_dates=['Date'], encoding=encoding)
        data_frames.append(df)
    except Exception as e:
        print(f"Erreur lors de la lecture du fichier {file_path} avec l'encodage {encoding}: {e}")

# Concaténer tous les DataFrames en un seul DataFrame
all_data = pd.concat(data_frames, ignore_index=True)

# Trier les données par date
all_data.sort_values(by='Date', inplace=True)

# Enregistrer le DataFrame agrégé dans un fichier CSV
all_data.to_csv(aggregated_csv_path, index=False, encoding='utf-8')

print(f"Les données ont été agrégées et enregistrées dans {aggregated_csv_path}")




################## Per hour 

# Chemin du fichier CSV agrégé
aggregated_csv_path = '/Volumes/Extreme SSD/Environmental Data/tidal variation/tidal_data.csv'
# Chemin de sortie pour le fichier CSV agrégé par heure
hourly_aggregated_csv_path = '/Volumes/Extreme SSD/Environmental Data/tidal variation/5min_tidal_data.csv'

# Lire le fichier CSV agrégé
df = pd.read_csv(aggregated_csv_path, parse_dates=['Date'])

# S'assurer que la colonne 'Date' est bien en index
df.set_index('Date', inplace=True)

# Agréger les données en moyenne par heure
hourly_df = df.resample('5T').mean()

# Enregistrer le DataFrame agrégé par heure dans un fichier CSV
hourly_df.to_csv(hourly_aggregated_csv_path, encoding='utf-8')

print(f"Les données ont été agrégées par heure et enregistrées dans {hourly_aggregated_csv_path}")













#%%#################################### Moon phase ####################################################################################################################################

import pandas as pd
from datetime import datetime, timedelta
import ephem

# Localisation
latitude = 48.66299863
longitude = -123.27438109

# Dates de début et de fin
start_date = datetime(2023, 9, 1)
end_date = datetime(2025, 4, 24)

# Générer la liste des dates
dates = [start_date + timedelta(days=x) for x in range((end_date - start_date).days + 1)]

# Fonction pour obtenir la phase lunaire
def get_moon_phase(date):
    moon = ephem.Moon(date)
    phase = moon.phase  # Phase de la Lune en pourcentage
    return phase

# Fonction pour obtenir le nom de la phase lunaire
def get_phase_name(phase):
    if phase < 1:
        return "Nouvelle Lune"
    elif 1 <= phase < 50:
        return "Premier Croissant"
    elif 50 <= phase < 99:
        return "Pleine Lune"
    else:
        return "Dernier Croissant"

# Fonction pour créer les phases lunaires avec les mois lunaires
def get_lunar_months(phase_names):
    lunar_month = 1
    lunar_months = []
    for phase_name in phase_names:
        if phase_name == "Nouvelle Lune":
            lunar_month = (lunar_month % 12) + 1  # Increment lunar month and reset after 12
        lunar_months.append(lunar_month)
    
    return lunar_months

# Liste pour stocker les résultats
results = []

# Calculer les phases lunaires pour chaque date
for date in dates:
    phase = get_moon_phase(date)
    phase_name = get_phase_name(phase)
    results.append({
        'Date': date.strftime('%Y-%m-%d'),
        'Phase': phase,
        'Phase Name': phase_name
    })

# Créer un dataframe pandas
df = pd.DataFrame(results)

# Ajouter la colonne des mois lunaires
df['Lunar Month'] = get_lunar_months(df['Phase Name'].values)

# Exporter le dataframe en fichier CSV
df.to_csv('/Volumes/Extreme SSD/Environmental Data/lunar month/lunar_month.csv', index=False)

print("Phases lunaires calculées et exportées dans 'phases_lunaires_avec_mois.csv'")



#%%



""" FOR HABITAT USE : Only Salish sea cast MEAN by DEPTH """

#%%#################################### SST + Salinity #########################################################################################################

import dask.dataframe as dd

# Chemin d'entrée et de sortie
input_file = "/Volumes/Extreme SSD/Environmental Data/Covariates/sst_salinity_SSC.csv"
output_file = "/Volumes/Extreme SSD/Environmental Data/Covariates/sst_SSC_mean.csv"

# Étape 1 : Chargement du fichier CSV avec Dask
# Ignorer la première ligne après les en-têtes contenant les unités
df = dd.read_csv(
    input_file,
    skiprows=[1],  # Ignorer la ligne contenant les unités
    encoding='latin1',  # Ajuster l'encodage si nécessaire
    assume_missing=True  # Traiter les colonnes avec des valeurs manquantes
)

# Étape 2 : Normalisation des colonnes
# Vérifier et renommer les colonnes pour enlever les espaces ou caractères spéciaux
df = df.rename(columns=lambda x: x.strip())

# Convertir les colonnes importantes au bon type (si nécessaire)
df['temperature'] = dd.to_numeric(df['temperature'], errors='coerce')
df['salinity'] = dd.to_numeric(df['salinity'], errors='coerce')
df['time'] = dd.to_datetime(df['time'], errors='coerce')

# Étape 3 : Suppression des lignes avec des valeurs manquantes
df = df.dropna(subset=['gridX', 'gridY', 'time', 'temperature', 'salinity'])

# Étape 4 : Calcul des moyennes
# Grouper par gridX, gridY et time pour calculer les moyennes
grouped = df.groupby(['gridX', 'gridY', 'time']).agg({
    'temperature': 'mean',
    'salinity': 'mean'
}).reset_index()

# Étape 5 : Sauvegarder le résultat dans un fichier CSV
grouped.to_csv(output_file, single_file=True, index=False)

print("Fichier de sortie généré :", output_file)

#%%#################################### SSH #########################################################################################################



#%%#################################### Chl.A ##############################################################################################################################


#%%#################################### ZOO ##############################################################################################################################

import pandas as pd

# Définir la taille des morceaux
chunksize = 10**6  # Par exemple, 1 million de lignes par morceau

# Initialiser un DataFrame vide pour stocker les résultats
df_all = pd.DataFrame()

# Lire le fichier en morceaux en sautant la première ligne
file_path = "/Volumes/Extreme SSD/Environmental Data/Covariates/zoo_SSC.csv"
df_chunks = pd.read_csv(file_path, chunksize=chunksize, skiprows=0)

# Traiter chaque morceau
for chunk in df_chunks:
    # Convertir la colonne 'time' en datetime
    try:
        chunk['time'] = pd.to_datetime(chunk['time'])
    except ValueError as e:
        print(f"Erreur de conversion de la date : {e}")
        continue

    # Avancer la colonne 'time' de 30 minutes
    chunk['time'] = chunk['time'] - pd.Timedelta(minutes=30)

    # Arrondir la colonne 'time' à l'heure la plus proche
    chunk['time'] = chunk['time'].dt.round('H')

    # Concaténer les résultats
    df_all = pd.concat([df_all, chunk], ignore_index=True)

# Calculer les moyennes de salinity et temperature pour chaque heure
average_df = df_all.groupby('time')[['z2_zooplankton', 'z1_zooplankton']].mean().reset_index()

# Sauvegarder le nouveau DataFrame dans un fichier CSV
output_path = "/Volumes/Extreme SSD/Environmental Data/Covariates/mean/zoo_final.csv"
average_df.to_csv(output_path, index=False)

print("Le DataFrame avec les moyennes a été créé et sauvegardé.")


#%%#################################### CURRENT SPEED  ############################################################################################################
import dask.dataframe as dd

# Chemins des fichiers d'entrée et de sortie
u_speed_file = "/Volumes/Extreme SSD/Environmental Data/Covariates/u_speed_SSC.csv"
v_speed_file = "/Volumes/Extreme SSD/Environmental Data/Covariates/v_speed_SSC.csv"
output_file = "/Volumes/Extreme SSD/Environmental Data/Covariates/mean/velocity_SSC_mean.csv"

u_df = dd.read_csv(
    u_speed_file,
    skiprows=[1],  
    encoding='latin1', 
    assume_missing=True,  
    blocksize="64MB"  
)

v_df = dd.read_csv(
    v_speed_file,
    skiprows=[1],
    encoding='latin1',
    assume_missing=True,
    blocksize="64MB"
)


u_df = u_df.rename(columns=lambda x: x.strip())
v_df = v_df.rename(columns=lambda x: x.strip())

u_df['uVelocity'] = dd.to_numeric(u_df['uVelocity'], errors='coerce')
v_df['vVelocity'] = dd.to_numeric(v_df['vVelocity'], errors='coerce')

u_df['time'] = dd.to_datetime(u_df['time'], errors='coerce')
v_df['time'] = dd.to_datetime(v_df['time'], errors='coerce')

u_df = u_df.dropna(subset=['gridX', 'gridY', 'time', 'uVelocity'])
v_df = v_df.dropna(subset=['gridX', 'gridY', 'time', 'vVelocity'])

merged_df = dd.merge(
    u_df, v_df,
    on=['gridX', 'gridY', 'time'],
    how='inner' 
)

grouped = merged_df.groupby(['gridX', 'gridY', 'time']).agg({
    'uVelocity': 'mean',
    'vVelocity': 'mean'
}).reset_index()

grouped.to_csv(output_file, single_file=True, index=False)

print("Fichier de sortie généré :", output_file)


#%%



""" FOR SRKW VARIABLE """
""" Objectif is to have MEAN covariates pour each point of observation """

#%% TRUC POUR AVOIR QUE LES OBS
import pandas as pd
from tqdm import tqdm
import os

with open("/Volumes/Extreme SSD/SRKW Rum Island/Visual detection/SRKW_trajectories_2.csv", "r", encoding="ascii", errors="ignore") as f:
    srkw_trajectories = pd.read_csv(f, on_bad_lines="skip")  # Lire le contenu en ignorant les erreurs d'encodage

srkw_trajectories['datetime'] = pd.to_datetime(srkw_trajectories['datetime'], errors='coerce').dt.tz_localize(None)
srkw_trajectories['gridX'] = srkw_trajectories['gridX'].astype(str)
srkw_trajectories['gridY'] = srkw_trajectories['gridY'].astype(str)

if srkw_trajectories['datetime'].isna().any():
    print("Certaines dates dans SRKW_trajectories sont invalides :")
    print(srkw_trajectories[srkw_trajectories['datetime'].isna()])
    raise ValueError("Corrigez les dates invalides dans SRKW_trajectories avant de continuer.")

searched_data = srkw_trajectories[['gridX', 'gridY', 'datetime']]

searched_data['observation_number'] = range(1, len(searched_data) + 1)

output_file = "/Volumes/Extreme SSD/SRKW Rum Island/Visual detection/searched_data_half_hour.csv"
searched_data.to_csv(output_file, index=False, encoding='ascii')  # Sauvegarder en ASCII


#%%#################################### SST FOR SRKW ######################################################################################################################################

import pandas as pd
from datetime import datetime
import csv

# Définir les fichiers
srkw_file = "/Volumes/Extreme SSD/SRKW Rum Island/Visual detection/SRKW_trajectories.csv"
temp_file = "/Volumes/Extreme SSD/Environmental Data/Covariates/sst_salinity_SSC.csv"
output_file = "/Volumes/Extreme SSD/Environmental Data/Covariates/obs + cov/srkw_temperature.csv"

# Initialiser le fichier de sortie
with open(output_file, mode='w', newline='') as f:
    writer = csv.writer(f)
    writer.writerow([
        'gridX_observation', 'gridY_observation', 'datetime_observation',
        'gridX_temp', 'gridY_temp', 'datetime_temp', 'temperature_value', 'time_difference'
    ])

# Charger les données de température
temp_data = pd.read_csv(temp_file, skiprows=[1], low_memory=True, dtype={'gridX': int, 'gridY': int, 'temperature': float})
temp_data['time'] = pd.to_datetime(temp_data['time'], format='%Y-%m-%dT%H:%M:%SZ', errors='coerce')

# Fonction pour trouver les valeurs de température les plus proches
def find_closest_temp(observation, temp_df):
    # Filtrer pour conserver uniquement les mêmes coordonnées gridX et gridY
    filtered_temp = temp_df[(temp_df['gridX'] == observation['gridX']) & (temp_df['gridY'] == observation['gridY'])].copy()
    
    if filtered_temp.empty:
        return None, None, None, None

    # Calculer la différence de temps absolue
    filtered_temp['time_diff'] = (filtered_temp['time'] - observation['datetime']).abs()
    # Trouver la ligne avec la différence minimale
    closest_temp = filtered_temp.loc[filtered_temp['time_diff'].idxmin()]
    
    return closest_temp['time'], closest_temp['temperature'], closest_temp['time_diff']

# Traiter les observations par chunks
chunk_size = 1000
for srkw_chunk in pd.read_csv(srkw_file, chunksize=chunk_size, dtype={'gridX': int, 'gridY': int}):
    srkw_chunk['datetime'] = pd.to_datetime(srkw_chunk['datetime'], errors='coerce')

    results = []
    for index, row in srkw_chunk.iterrows():
        closest_time, closest_temperature, time_diff = find_closest_temp(row, temp_data)
        results.append([
            row['gridX'], row['gridY'], row['datetime'],
            row['gridX'], row['gridY'], closest_time, closest_temperature, time_diff
        ])
    
    # Ajouter les résultats au fichier CSV
    with open(output_file, mode='a', newline='') as f:
        writer = csv.writer(f)
        writer.writerows(results)
    
    print(f"Chunk traité. {len(srkw_chunk)} observations ajoutées.")

print("Association terminée. Résultats enregistrés ligne par ligne dans 'srkw_temperature.csv'.")

#%%#################################### SALINITY FOR SRKW ######################################################################################################################################

import pandas as pd
from datetime import datetime
import csv

# Définir les fichiers
srkw_file = "/Volumes/Extreme SSD/SRKW Rum Island/Visual detection/SRKW_trajectories.csv"
salinity_file = "/Volumes/Extreme SSD/Environmental Data/Covariates/sst_salinity_SSC.csv"
output_file = "/Volumes/Extreme SSD/Environmental Data/Covariates/obs + cov/srkw_salinity.csv"

# Initialiser le fichier de sortie
with open(output_file, mode='w', newline='') as f:
    writer = csv.writer(f)
    writer.writerow([
        'gridX_observation', 'gridY_observation', 'datetime_observation',
        'gridX_salinity', 'gridY_salinity', 'datetime_salinity', 'salinity_value', 'time_difference'
    ])

# Charger les données de salinité
salinity_data = pd.read_csv(salinity_file, skiprows=[1], low_memory=True, dtype={'gridX': int, 'gridY': int, 'salinity': float})
salinity_data['time'] = pd.to_datetime(salinity_data['time'], format='%Y-%m-%dT%H:%M:%SZ', errors='coerce')

# Fonction pour trouver les valeurs de salinité les plus proches
def find_closest_salinity(observation, salinity_df):
    # Filtrer pour conserver uniquement les mêmes coordonnées gridX et gridY
    filtered_salinity = salinity_df[(salinity_df['gridX'] == observation['gridX']) & (salinity_df['gridY'] == observation['gridY'])].copy()
    
    if filtered_salinity.empty:
        return None, None, None, None

    # Calculer la différence de temps absolue
    filtered_salinity['time_diff'] = (filtered_salinity['time'] - observation['datetime']).abs()
    # Trouver la ligne avec la différence minimale
    closest_salinity = filtered_salinity.loc[filtered_salinity['time_diff'].idxmin()]
    
    return closest_salinity['time'], closest_salinity['salinity'], closest_salinity['time_diff']

# Traiter les observations par chunks
chunk_size = 1000
for srkw_chunk in pd.read_csv(srkw_file, chunksize=chunk_size, dtype={'gridX': int, 'gridY': int}):
    srkw_chunk['datetime'] = pd.to_datetime(srkw_chunk['datetime'], errors='coerce')

    results = []
    for index, row in srkw_chunk.iterrows():
        closest_time, closest_salinity, time_diff = find_closest_salinity(row, salinity_data)
        results.append([
            row['gridX'], row['gridY'], row['datetime'],
            row['gridX'], row['gridY'], closest_time, closest_salinity, time_diff
        ])
    
    # Ajouter les résultats au fichier CSV
    with open(output_file, mode='a', newline='') as f:
        writer = csv.writer(f)
        writer.writerows(results)
    
    print(f"Chunk traité. {len(srkw_chunk)} observations ajoutées.")

print("Association terminée. Résultats enregistrés ligne par ligne dans 'srkw_salinity.csv'.")

#%%#################################### SSH FOR SRKW ######################################################################################################################################

import pandas as pd
from datetime import datetime
import csv

# Charger les fichiers CSV
srkw_file = "/Volumes/Extreme SSD/SRKW Rum Island/Visual detection/SRKW_trajectories.csv"
ssh_file = "/Volumes/Extreme SSD/Environmental Data/Covariates/ssh_SSC.csv"

# Charger les données dans des DataFrames
# Ignorer la première ligne après l'en-tête dans le fichier SSH
srkw_data = pd.read_csv(srkw_file)
ssh_data = pd.read_csv(ssh_file, skiprows=[1], low_memory=False, dtype={'gridX': int, 'gridY': int, 'ssh': float})

# Convertir les colonnes datetime en format datetime pour comparaison
srkw_data['datetime'] = pd.to_datetime(srkw_data['datetime'], errors='coerce')  # Format arbitraire
ssh_data['time'] = pd.to_datetime(ssh_data['time'], format='%Y-%m-%dT%H:%M:%SZ', errors='coerce')  # Format SSH

# Initialiser le fichier de sortie
output_file = "/Volumes/Extreme SSD/Environmental Data/Covariates/obs + cov/srkw_ssh.csv"

# Écrire les en-têtes du fichier
with open(output_file, mode='w', newline='') as f:
    writer = csv.writer(f)
    writer.writerow([
        'gridX_observation', 'gridY_observation', 'datetime_observation',
        'gridX_ssh', 'gridY_ssh', 'datetime_ssh', 'ssh_value', 'time_difference'
    ])

# Fonction pour trouver la valeur SSH la plus proche
def find_closest_ssh(observation, ssh_df):
    # Filtrer pour conserver uniquement les mêmes coordonnées gridX et gridY
    filtered_ssh = ssh_df[(ssh_df['gridX'] == observation['gridX']) & (ssh_df['gridY'] == observation['gridY'])].copy()
    
    if filtered_ssh.empty:
        return None, None, None

    # Calculer la différence de temps absolue
    filtered_ssh['time_diff'] = (filtered_ssh['time'] - observation['datetime']).abs()
    # Trouver la ligne avec la différence minimale
    closest_ssh = filtered_ssh.loc[filtered_ssh['time_diff'].idxmin()]
    
    return closest_ssh['time'], closest_ssh['ssh'], closest_ssh['time_diff']

# Construire le fichier progressivement
for index, row in srkw_data.iterrows():
    closest_time, closest_ssh, time_diff = find_closest_ssh(row, ssh_data)
    result = [
        row['gridX'], row['gridY'], row['datetime'],
        row['gridX'], row['gridY'], closest_time, closest_ssh, time_diff
    ]
    
    # Ajouter la ligne au fichier CSV
    with open(output_file, mode='a', newline='') as f:
        writer = csv.writer(f)
        writer.writerow(result)
    
    # Afficher la progression
    print(f"Observation {index + 1}/{len(srkw_data)} traitée.")

print("Association terminée. Résultats enregistrés ligne par ligne dans 'associated_data_incremental.csv'.")

#%%#################################### ZOO FOR SRKW ######################################################################################################################################
#%%#################################### CURRENT SPEED ######################################################################################################################################



#%%#


#%% Bathy for fun 

import pandas as pd
import matplotlib.pyplot as plt

# Charger les données
file_path = "/Volumes/Extreme SSD/Environmental Data/Salishseacast coordinates.csv"
data = pd.read_csv(file_path)

# Point central
center_lat = 48.66299863
center_lon = -123.27438109
distance_km = 20

# 1 degré de latitude correspond approximativement à 111 km
degree_distance = distance_km / 111

# Limites du carré
lat_min = center_lat - degree_distance
lat_max = center_lat + degree_distance
lon_min = center_lon - degree_distance
lon_max = center_lon + degree_distance

# Filtrer les données pour ne conserver que celles dans les limites du carré
data_filtered = data[(data['latitude'] >= lat_min) & (data['latitude'] <= lat_max) & (data['longitude'] >= lon_min) & (data['longitude'] <= lon_max)]

# Afficher les premières lignes du dataframe filtré pour vérifier le chargement des données
print(data_filtered.head())

# Créer le graphique de profondeur
plt.figure(figsize=(10, 8))
scatter = plt.scatter(x=data_filtered['longitude'], y=data_filtered['latitude'], c=data_filtered['bathymetry'], cmap='viridis')

# Ajouter des titres et labels
plt.title('Profondeur de la Zone d\'Étude (Carré de 40 km)')
plt.xlabel('Longitude')
plt.ylabel('Latitude')

# Ajouter une barre de couleur pour la profondeur
colorbar = plt.colorbar(scatter)
colorbar.set_label('Profondeur (m)')

# Sauvegarder le graphique
plt.savefig('/Volumes/Extreme SSD/Environmental Data/bathymetry_plot_square.png')

# Afficher le graphique
plt.show()















