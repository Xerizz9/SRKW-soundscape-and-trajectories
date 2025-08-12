#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""
Created on Thu Feb 20 13:51:47 2025

@author: mathiaspouly
"""


"""

Important information : 
    
    1) First calibration value
    
            cal = pd.DataFrame({
                'cal_freq': np.linspace(10000, 200000, 20),
                'cal_val': np.array([-200.3, -198.5, -197.2, -199.6, -201.8, -210.4, -205.0, -205.6, -205.4, -209.2, 
                                      -207.0, -210.8, -201.6, -202.1, -194.8, -189.5, -189.1, -186.6, -195.4, -203.3])})


"""


#%%################################ PSD RMS HYBRIDMILLIDECADE #%%################################

import numpy as np
import soundfile as sf
import pandas as pd
import scipy
import matplotlib.pyplot as plt
import os
import re
from datetime import datetime
from tqdm import tqdm

def wavtoSPL(audioIn, fs, cal):
    df = 1
    NFFT = int(fs / float(df))
    noverlap_par = int(NFFT * 0.5)
    
    # Ensure NFFT is not larger than the length of the input signal
    if NFFT > len(audioIn):
        NFFT = len(audioIn)
        
    # Ensure noverlap_par is less than NFFT
    if noverlap_par >= NFFT:
        noverlap_par = NFFT - 1
    
    window_par = scipy.signal.get_window('hann', Nx=NFFT, fftbins=True)
    
    f_vals, _, psdArr = scipy.signal.spectrogram(audioIn, fs=fs, nperseg=NFFT, nfft=NFFT, 
                                                 window=window_par, noverlap=noverlap_par, 
                                                 return_onesided=True, scaling='density', mode='psd')
    
    psd = np.mean(psdArr, axis=1)
    psdRMS = psd / np.sqrt(2)
    
    if not cal.empty:
        cal_func = scipy.interpolate.interp1d(cal['cal_freq'], cal['cal_val'], kind='linear', 
                                              bounds_error=False, fill_value='extrapolate')
        psdRMS /= 10 ** (cal_func(f_vals) / 10.0)
    
    df_psd = pd.DataFrame({'f': f_vals + 1, 'psd': psdRMS})
    
    f_bands = np.concatenate([
        np.array([[0.0, 0.0, 0.5]]),
        np.array([[it_1 - 0.5, it_1, it_1 + 0.5] for it_1 in np.arange(1, 456.0, 1)]),
        np.array([[1000.0 * 10**(it_0/1000.0) * 10**(-1.0/2000.0), 
                   1000.0 * 10**(it_0/1000.0), 
                   1000.0 * 10**(it_0/1000.0) * 10**(+1.0/2000.0)] 
                  for it_0 in range(int(np.log10(456.0/1000.0)*1000.0),
                                   int(np.log10((fs*0.5)/1000.0)*1000.0), 1)])
    ], axis=0)
    
    milDecHy_array = np.array([np.sum(df_psd['psd'][df_psd['f'].between(f_band[0], f_band[2])]) 
                               for f_band in f_bands]) * df
    
    df_spl = pd.DataFrame({'f': f_bands[:, 1], 'val': milDecHy_array})
    
    return df_spl

def list_files(directory, pattern):
    files = []
    for root, _, filenames in os.walk(directory):
        for filename in filenames:
            if re.match(pattern, filename):
                files.append(os.path.join(root, filename))
    return sorted(files, key=lambda x: datetime.strptime(re.search(r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$', x).group(1), '%Y%m%dT%H%M%S'))


# Paramètres
fs_in = 64000
directory = "/Volumes/Extreme SSD/Rum island"
pattern = r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$'

cal = pd.DataFrame({
    'cal_freq': np.linspace(10000, 200000, 20),
    'cal_val': np.array([
        -176.8, -176.6, -176.7, -176.8, -177.3, -177.7, -178.3, -178.2, -178.8, -178.9,
        -179.3, -179.6, -179.3, -178.9, -179.7, -180.2, -180.8, -180.5, -181.0, -180.7])
})


files = list_files(directory, pattern)

csv_path = "/Volumes/Extreme SSD/Acoustics results/Spectral Results/Hybrid milli decade/1 Hz resolution/psd_rms_hybridmillidecade_1Hztest.csv"

# Créer le fichier CSV avec l'en-tête avant la boucle
with open(csv_path, 'w') as f:
    f.write('f,val,date\n')

# Utilisation de tqdm pour la barre de progression
for file in tqdm(files, desc="Processing files"):
    audioIn, fs = sf.read(file, start=0, stop=300*fs_in)
    df_spl = wavtoSPL(audioIn=audioIn, fs=fs, cal=cal)
    
    # Extraction de la date à partir du nom du fichier et ajout au DataFrame
    date_str = re.search(r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$', file).group(1)
    date = datetime.strptime(date_str, '%Y%m%dT%H%M%S')
    df_spl['date'] = date
    
    # Ajouter les données au fichier CSV au fur et à mesure
    df_spl.to_csv(csv_path, mode='a', header=False, index=False)

print(f"DataFrame saved to {csv_path}")



#%%################################ PSD RMS THIRD OCTAVE BAND #%%################################

import numpy as np
import soundfile as sf
import pandas as pd
import scipy
import matplotlib.pyplot as plt
import os
import re
from datetime import datetime
from tqdm import tqdm

def third_octave_bands(max_freq):
    center_freqs = np.array([12.5, 16, 20, 25, 31.5, 40, 50, 63, 80, 100, 125, 160, 200, 250, 315, 400, 500, 630, 800, 1000, 
                             1250, 1600, 2000, 2500, 3150, 4000, 5000, 6300, 8000, 10000, 12500, 16000, 20000, 25000])
    center_freqs = center_freqs[center_freqs <= max_freq]  # Filter frequencies to be within the maximum frequency
    lower_freqs = center_freqs / (2**(1/6))
    upper_freqs = center_freqs * (2**(1/6))
    
    bands = np.array([[lower_freqs[i], center_freqs[i], upper_freqs[i]] for i in range(len(center_freqs))])
    return bands

def wavtoSPL(audioIn, fs, cal):
    df = 1
    NFFT = int(fs / float(df))
    noverlap_par = int(NFFT * 0.5)
    
    # Ensure NFFT is not larger than the length of the input signal
    if NFFT > len(audioIn):
        NFFT = len(audioIn)
        
    # Ensure noverlap_par is less than NFFT
    if noverlap_par >= NFFT:
        noverlap_par = NFFT - 1
    
    window_par = scipy.signal.get_window('hann', Nx=NFFT, fftbins=True)
    
    f_vals, _, psdArr = scipy.signal.spectrogram(audioIn, fs=fs, nperseg=NFFT, nfft=NFFT, 
                                                 window=window_par, noverlap=noverlap_par, 
                                                 return_onesided=True, scaling='density', mode='psd')
    
    psd = np.mean(psdArr, axis=1)
    psdRMS = psd / np.sqrt(2)
    
    if not cal.empty:
        cal_func = scipy.interpolate.interp1d(cal['cal_freq'], cal['cal_val'], kind='linear', 
                                              bounds_error=False, fill_value='extrapolate')
        psdRMS /= 10 ** (cal_func(f_vals) / 10.0)
    
    df_psd = pd.DataFrame({'f': f_vals, 'psd': psdRMS})
    
    f_bands = third_octave_bands(25000)  # Use 25 kHz as the maximum frequency
    
    spl_array = np.array([np.sum(df_psd['psd'][df_psd['f'].between(f_band[0], f_band[2])]) 
                          for f_band in f_bands]) * df
    
    df_spl = pd.DataFrame({'f': f_bands[:, 1], 'val': spl_array})
    
    return df_spl

def list_files(directory, pattern):
    files = []
    for root, _, filenames in os.walk(directory):
        for filename in filenames:
            if re.match(pattern, filename):
                files.append(os.path.join(root, filename))
    return sorted(files, key=lambda x: datetime.strptime(re.search(r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$', x).group(1), '%Y%m%dT%H%M%S'))

# Paramètres
fs_in = 64000
directory = "/Volumes/Extreme SSD/Rum island"
pattern = r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$'

cal = pd.DataFrame({
    'cal_freq': np.linspace(10000, 200000, 20),
    'cal_val': np.array([
        -176.8, -176.6, -176.7, -176.8, -177.3, -177.7, -178.3, -178.2, -178.8, -178.9,
        -179.3, -179.6, -179.3, -178.9, -179.7, -180.2, -180.8, -180.5, -181.0, -180.7])
})

files = list_files(directory, pattern)

csv_path = "/Volumes/Extreme SSD/Acoustics results/Spectral Results/Third octave/psd_rms_third_octave_band.csv"

# Créer le fichier CSV avec l'en-tête avant la boucle
with open(csv_path, 'w') as f:
    f.write('f,val,date\n')

# Utilisation de tqdm pour la barre de progression
for file in tqdm(files, desc="Processing files"):
    audioIn, fs = sf.read(file, start=0, stop=300*fs_in)
    df_spl = wavtoSPL(audioIn=audioIn, fs=fs, cal=cal)
    
    # Extraction de la date à partir du nom du fichier et ajout au DataFrame
    date_str = re.search(r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$', file).group(1)
    date = datetime.strptime(date_str, '%Y%m%dT%H%M%S')
    df_spl['date'] = date
    
    # Ajouter les données au fichier CSV au fur et à mesure
    df_spl.to_csv(csv_path, mode='a', header=False, index=False)

print(f"DataFrame saved to {csv_path}")


#%%################################   PSD RMS SPECIFIC BAND   #%%################################

import numpy as np
import soundfile as sf
import pandas as pd
import scipy
import matplotlib.pyplot as plt
import os
import re
from datetime import datetime
from tqdm import tqdm

def specific_bands():
    # Define the specific frequency bands
    bands = np.array([
        (100, 25000),
        #(7500, 8500),
        #(19500, 20500),
        #(10, 100),
        #(100, 1000),
        #(57, 71), 
        #(113, 141),
        #(500, 15000),
        #(15000, 25000)
    ])
    return bands

def wavtoSPL(audioIn, fs, cal):
    df = 1
    NFFT = int(fs / float(df))
    noverlap_par = int(NFFT * 0.5)
    
    # Ensure NFFT is not larger than the length of the input signal
    if NFFT > len(audioIn):
        NFFT = len(audioIn)
        
    # Ensure noverlap_par is less than NFFT
    if noverlap_par >= NFFT:
        noverlap_par = NFFT - 1
    
    window_par = scipy.signal.get_window('hann', Nx=NFFT, fftbins=True)
    
    f_vals, _, psdArr = scipy.signal.spectrogram(audioIn, fs=fs, nperseg=NFFT, nfft=NFFT, 
                                                 window=window_par, noverlap=noverlap_par, 
                                                 return_onesided=True, scaling='density', mode='psd')
    
    psd = np.mean(psdArr, axis=1)
    psdRMS = psd / np.sqrt(2)
    
    if not cal.empty:
        cal_func = scipy.interpolate.interp1d(cal['cal_freq'], cal['cal_val'], kind='linear', 
                                              bounds_error=False, fill_value='extrapolate')
        psdRMS /= 10 ** (cal_func(f_vals) / 10.0)
    
    df_psd = pd.DataFrame({'f': f_vals, 'psd': psdRMS})
    
    f_bands = specific_bands()
    
    spl_array = np.array([np.sum(df_psd['psd'][df_psd['f'].between(f_band[0], f_band[1])]) 
                          for f_band in f_bands]) * df
    
    df_spl = pd.DataFrame({'f_band': [f"{f_band[0]}-{f_band[1]}" for f_band in f_bands], 'val': spl_array})
    
    return df_spl

def list_files(directory, pattern):
    files = []
    for root, _, filenames in os.walk(directory):
        for filename in filenames:
            if re.match(pattern, filename):
                files.append(os.path.join(root, filename))
    return sorted(files, key=lambda x: datetime.strptime(re.search(r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$', x).group(1), '%Y%m%dT%H%M%S'))

# Paramètres
fs_in = 64000
directory = "/Volumes/Extreme SSD/Rum island"
pattern = r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$'

cal = pd.DataFrame({
    'cal_freq': np.linspace(10000, 200000, 20),
    'cal_val': np.array([
        -176.8, -176.6, -176.7, -176.8, -177.3, -177.7, -178.3, -178.2, -178.8, -178.9,
        -179.3, -179.6, -179.3, -178.9, -179.7, -180.2, -180.8, -180.5, -181.0, -180.7])
})

files = list_files(directory, pattern)

csv_path = "/Volumes/Extreme SSD/Acoustics results/Spectral Results/Specific band/psd_broadband.csv"

# Créer le fichier CSV avec l'en-tête avant la boucle
with open(csv_path, 'w') as f:
    f.write('f,val,date\n')

# Utilisation de tqdm pour la barre de progression
for file in tqdm(files, desc="Processing files"):
    audioIn, fs = sf.read(file, start=0, stop=300*fs_in)
    df_spl = wavtoSPL(audioIn=audioIn, fs=fs, cal=cal)
    
    # Extraction de la date à partir du nom du fichier et ajout au DataFrame
    date_str = re.search(r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$', file).group(1)
    date = datetime.strptime(date_str, '%Y%m%dT%H%M%S')
    df_spl['date'] = date
    
    # Ajouter les données au fichier CSV au fur et à mesure
    df_spl.to_csv(csv_path, mode='a', header=False, index=False)

print(f"DataFrame saved to {csv_path}")


#%%



#%%################################ ADD PSD HYBRIDMILLIDECADE #%%################################

import numpy as np
import soundfile as sf
import pandas as pd
import scipy
import os
import re
from datetime import datetime
from tqdm import tqdm

def wavtoSPL(audioIn, fs, cal):
    df = 1
    NFFT = int(fs / float(df))
    noverlap_par = int(NFFT * 0.5)
    
    # Ensure NFFT is not larger than the length of the input signal
    if NFFT > len(audioIn):
        NFFT = len(audioIn)
    
    # Ensure noverlap_par is less than NFFT
    if noverlap_par >= NFFT:
        noverlap_par = NFFT - 1
    
    window_par = scipy.signal.get_window('hann', NFFT, fftbins=True)
    
    f_vals, _, psdArr = scipy.signal.spectrogram(audioIn, fs=fs, nperseg=NFFT, nfft=NFFT, 
                                                 window=window_par, noverlap=noverlap_par, 
                                                 return_onesided=True, scaling='density', mode='psd')
    
    psd = np.mean(psdArr, axis=1)
    psdRMS = psd / np.sqrt(2)
    
    if not cal.empty:
        cal_func = scipy.interpolate.interp1d(cal['cal_freq'], cal['cal_val'], kind='linear', 
                                              bounds_error=False, fill_value='extrapolate')
        psdRMS /= 10 ** (cal_func(f_vals) / 10.0)
    
    df_psd = pd.DataFrame({'f': f_vals + 1, 'psd': psdRMS})
    
    f_bands = np.concatenate([
        np.array([[0.0, 0.0, 0.5]]),
        np.array([[it_1 - 0.5, it_1, it_1 + 0.5] for it_1 in np.arange(1, 456.0, 1)]),
        np.array([[1000.0 * 10**(it_0/1000.0) * 10**(-1.0/2000.0), 
                   1000.0 * 10**(it_0/1000.0), 
                   1000.0 * 10**(it_0/1000.0) * 10**(+1.0/2000.0)] 
                  for it_0 in range(int(np.log10(456.0/1000.0)*1000.0),
                                   int(np.log10((fs*0.5)/1000.0)*1000.0), 1)])
    ], axis=0)
    
    milDecHy_array = np.array([np.sum(df_psd['psd'][df_psd['f'].between(f_band[0], f_band[2])]) 
                               for f_band in f_bands]) * df
    
    df_spl = pd.DataFrame({'f': f_bands[:, 1], 'val': milDecHy_array})
    
    return df_spl

def list_files(directory, pattern):
    files = []
    for root, _, filenames in os.walk(directory):
        for filename in filenames:
            if re.match(pattern, filename):
                files.append(os.path.join(root, filename))
    return sorted(files, key=lambda x: datetime.strptime(re.search(r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$', x).group(1), '%Y%m%dT%H%M%S'))

# Paramètres
fs_in = 64000
directory = "/Volumes/Extreme SSD/Rum island"
pattern = r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$'

cal = pd.DataFrame({
    'cal_freq': np.linspace(10000, 200000, 20),
    'cal_val': np.array([
        -176.8, -176.6, -176.7, -176.8, -177.3, -177.7, -178.3, -178.2, -178.8, -178.9,
        -179.3, -179.6, -179.3, -178.9, -179.7, -180.2, -180.8, -180.5, -181.0, -180.7])
})

# Date de reprise de l'analyse
resume_date = datetime.strptime('20250131T235500', '%Y%m%dT%H%M%S')

files = list_files(directory, pattern)

# Filtrer les fichiers à partir de la date de reprise
files_to_process = [file for file in files if datetime.strptime(re.search(r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$', file).group(1), '%Y%m%dT%H%M%S') > resume_date]

csv_path = "/Volumes/Extreme SSD/Acoustics results/Spectral Results/Hybrid milli decade/1 Hz resolution/psd_rms_hybridmillidecade_1Hz.csv"

# Utilisation de tqdm pour la barre de progression
for file in tqdm(files_to_process, desc="Processing files"):
    try:
        audioIn, fs = sf.read(file, start=0, stop=300*fs_in)
        df_spl = wavtoSPL(audioIn=audioIn, fs=fs, cal=cal)
        
        # Extraction de la date à partir du nom du fichier et ajout au DataFrame
        date_str = re.search(r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$', file).group(1)
        date = datetime.strptime(date_str, '%Y%m%dT%H%M%S')
        df_spl['date'] = date
        
        # Ajouter les données au fichier CSV au fur et à mesure
        df_spl.to_csv(csv_path, mode='a', header=False, index=False)
    except Exception as e:
        print(f"Error processing file {file}: {e}")

print(f"DataFrame updated and saved to {csv_path}")

#%%################################ ADD PSD THIRD OCTAVE BAND #%%################################

import numpy as np
import soundfile as sf
import pandas as pd
import scipy
import os
import re
from datetime import datetime
from tqdm import tqdm

def third_octave_bands(max_freq):
    center_freqs = np.array([12.5, 16, 20, 25, 31.5, 40, 50, 63, 80, 100, 125, 160, 200, 250, 315, 400, 500, 630, 800, 1000, 
                             1250, 1600, 2000, 2500, 3150, 4000, 5000, 6300, 8000, 10000, 12500, 16000, 20000, 25000])
    center_freqs = center_freqs[center_freqs <= max_freq]  # Filter frequencies to be within the maximum frequency
    lower_freqs = center_freqs / (2**(1/6))
    upper_freqs = center_freqs * (2**(1/6))
    
    bands = np.array([[lower_freqs[i], center_freqs[i], upper_freqs[i]] for i in range(len(center_freqs))])
    return bands

def wavtoSPL(audioIn, fs, cal):
    df = 1
    NFFT = int(fs / float(df))
    noverlap_par = int(NFFT * 0.5)
    
    # Ensure NFFT is not larger than the length of the input signal
    if NFFT > len(audioIn):
        NFFT = len(audioIn)
    
    # Ensure noverlap_par is less than NFFT
    if noverlap_par >= NFFT:
        noverlap_par = NFFT - 1
    
    window_par = scipy.signal.get_window('hann', NFFT, fftbins=True)
    
    f_vals, _, psdArr = scipy.signal.spectrogram(audioIn, fs=fs, nperseg=NFFT, nfft=NFFT, 
                                                 window=window_par, noverlap=noverlap_par, 
                                                 return_onesided=True, scaling='density', mode='psd')
    
    psd = np.mean(psdArr, axis=1)
    psdRMS = psd / np.sqrt(2)
    
    if not cal.empty:
        cal_func = scipy.interpolate.interp1d(cal['cal_freq'], cal['cal_val'], kind='linear', 
                                              bounds_error=False, fill_value='extrapolate')
        psdRMS /= 10 ** (cal_func(f_vals) / 10.0)
    
    df_psd = pd.DataFrame({'f': f_vals, 'psd': psdRMS})
    
    f_bands = third_octave_bands(25000)  # Use 25 kHz as the maximum frequency
    
    spl_array = np.array([np.sum(df_psd['psd'][df_psd['f'].between(f_band[0], f_band[2])]) 
                          for f_band in f_bands]) * df
    
    df_spl = pd.DataFrame({'f': f_bands[:, 1], 'val': spl_array})
    
    return df_spl

def list_files(directory, pattern):
    files = []
    for root, _, filenames in os.walk(directory):
        for filename in filenames:
            if re.match(pattern, filename):
                files.append(os.path.join(root, filename))
    return sorted(files, key=lambda x: datetime.strptime(re.search(r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$', x).group(1), '%Y%m%dT%H%M%S'))

# Paramètres
fs_in = 64000
directory = "/Volumes/Extreme SSD/Rum island"
pattern = r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$'

cal = pd.DataFrame({
    'cal_freq': np.linspace(10000, 200000, 20),
    'cal_val': np.array([
        -176.8, -176.6, -176.7, -176.8, -177.3, -177.7, -178.3, -178.2, -178.8, -178.9,
        -179.3, -179.6, -179.3, -178.9, -179.7, -180.2, -180.8, -180.5, -181.0, -180.7])
})

# Date de reprise de l'analyse
resume_date = datetime.strptime('20250228T235500', '%Y%m%dT%H%M%S')

files = list_files(directory, pattern)

# Filtrer les fichiers à partir de la date de reprise
files_to_process = [file for file in files if datetime.strptime(re.search(r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$', file).group(1), '%Y%m%dT%H%M%S') > resume_date]

csv_path = "/Volumes/Extreme SSD/Acoustics results/Spectral Results/Third octave/psd_rms_third_octave_band.csv"

# Utilisation de tqdm pour la barre de progression
for file in tqdm(files_to_process, desc="Processing files"):
    try:
        audioIn, fs = sf.read(file, start=0, stop=300*fs_in)
        df_spl = wavtoSPL(audioIn=audioIn, fs=fs, cal=cal)
        
        # Extraction de la date à partir du nom du fichier et ajout au DataFrame
        date_str = re.search(r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$', file).group(1)
        date = datetime.strptime(date_str, '%Y%m%dT%H%M%S')
        df_spl['date'] = date
        
        # Ajouter les données au fichier CSV au fur et à mesure
        df_spl.to_csv(csv_path, mode='a', header=False, index=False)
    except Exception as e:
        print(f"Error processing file {file}: {e}")

print(f"DataFrame updated and saved to {csv_path}")



#%%################################   ADD PSD SPECIFIC BAND   #%%################################

import numpy as np
import soundfile as sf
import pandas as pd
import scipy
import os
import re
from datetime import datetime
from tqdm import tqdm

def specific_bands():
    # Define the specific frequency bands
    bands = np.array([
        (100, 25000),

    ])
    return bands

def wavtoSPL(audioIn, fs, cal):
    df = 1
    NFFT = int(fs / float(df))
    noverlap_par = int(NFFT * 0.5)
    
    # Ensure NFFT is not larger than the length of the input signal
    if NFFT > len(audioIn):
        NFFT = len(audioIn)
        
    # Ensure noverlap_par is less than NFFT
    if noverlap_par >= NFFT:
        noverlap_par = NFFT - 1
    
    window_par = scipy.signal.get_window('hann', Nx=NFFT, fftbins=True)
    
    f_vals, _, psdArr = scipy.signal.spectrogram(audioIn, fs=fs, nperseg=NFFT, nfft=NFFT, 
                                                 window=window_par, noverlap=noverlap_par, 
                                                 return_onesided=True, scaling='density', mode='psd')
    
    psd = np.mean(psdArr, axis=1)
    psdRMS = psd / np.sqrt(2)
    
    if not cal.empty:
        cal_func = scipy.interpolate.interp1d(cal['cal_freq'], cal['cal_val'], kind='linear', 
                                              bounds_error=False, fill_value='extrapolate')
        psdRMS /= 10 ** (cal_func(f_vals) / 10.0)
    
    df_psd = pd.DataFrame({'f': f_vals, 'psd': psdRMS})
    
    f_bands = specific_bands()
    
    spl_array = np.array([np.sum(df_psd['psd'][df_psd['f'].between(f_band[0], f_band[1])]) 
                          for f_band in f_bands]) * df
    
    df_spl = pd.DataFrame({'f_band': [f"{f_band[0]}-{f_band[1]}" for f_band in f_bands], 'val': spl_array})
    
    return df_spl

def list_files(directory, pattern):
    files = []
    for root, _, filenames in os.walk(directory):
        for filename in filenames:
            if re.match(pattern, filename):
                files.append(os.path.join(root, filename))
    return sorted(files, key=lambda x: datetime.strptime(re.search(r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$', x).group(1), '%Y%m%dT%H%M%S'))

# Paramètres
fs_in = 64000
directory = "/Volumes/Extreme SSD/Rum island"
pattern = r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$'

cal = pd.DataFrame({
    'cal_freq': np.linspace(10000, 200000, 20),
    'cal_val': np.array([
        -176.8, -176.6, -176.7, -176.8, -177.3, -177.7, -178.3, -178.2, -178.8, -178.9,
        -179.3, -179.6, -179.3, -178.9, -179.7, -180.2, -180.8, -180.5, -181.0, -180.7])
})

# Date de reprise de l'analyse
resume_date = datetime.strptime('20250120T121000', '%Y%m%dT%H%M%S')

files = list_files(directory, pattern)

# Filtrer les fichiers à partir de la date de reprise
files_to_process = [file for file in files if datetime.strptime(re.search(r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$', file).group(1), '%Y%m%dT%H%M%S') > resume_date]

csv_path = "/Volumes/Extreme SSD/Acoustics results/Spectral Results/Specific band/psd_broadband.csv"

# Utilisation de tqdm pour la barre de progression
for file in tqdm(files_to_process, desc="Processing files"):
    try:
        audioIn, fs = sf.read(file, start=0, stop=300*fs_in)
        df_spl = wavtoSPL(audioIn=audioIn, fs=fs, cal=cal)
        
        # Extraction de la date à partir du nom du fichier et ajout au DataFrame
        date_str = re.search(r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$', file).group(1)
        date = datetime.strptime(date_str, '%Y%m%dT%H%M%S')
        df_spl['date'] = date
        
        # Ajouter les données au fichier CSV au fur et à mesure
        df_spl.to_csv(csv_path, mode='a', header=False, index=False)
    except Exception as e:
        print(f"Error processing file {file}: {e}")
        continue

print(f"DataFrame updated and saved to {csv_path}")


#%%


#%%################################ ADD PSD BEFORE THIRD OCTAVE #%%################################

import numpy as np
import soundfile as sf
import pandas as pd
import scipy
import os
import re
from datetime import datetime
from tqdm import tqdm

def third_octave_bands(max_freq):
    center_freqs = np.array([12.5, 16, 20, 25, 31.5, 40, 50, 63, 80, 100, 125, 160, 200, 250, 315, 400, 500, 630, 800, 1000, 
                             1250, 1600, 2000, 2500, 3150, 4000, 5000, 6300, 8000, 10000, 12500, 16000, 20000,25000])
    center_freqs = center_freqs[center_freqs <= max_freq]  # Filter frequencies to be within the maximum frequency
    lower_freqs = center_freqs / (2**(1/6))
    upper_freqs = center_freqs * (2**(1/6))
    
    bands = np.array([[lower_freqs[i], center_freqs[i], upper_freqs[i]] for i in range(len(center_freqs))])
    return bands

def wavtoSPL(audioIn, fs, cal):
    df = 1
    NFFT = int(fs / float(df))
    noverlap_par = int(NFFT * 0.5)
    
    # Ensure NFFT is not larger than the length of the input signal
    if NFFT > len(audioIn):
        NFFT = len(audioIn)
    
    # Ensure noverlap_par is less than NFFT
    if noverlap_par >= NFFT:
        noverlap_par = NFFT - 1
    
    window_par = scipy.signal.get_window('hann', NFFT, fftbins=True)
    
    f_vals, _, psdArr = scipy.signal.spectrogram(audioIn, fs=fs, nperseg=NFFT, nfft=NFFT, 
                                                 window=window_par, noverlap=noverlap_par, 
                                                 return_onesided=True, scaling='density', mode='psd')
    
    psd = np.mean(psdArr, axis=1)
    psdRMS = psd / np.sqrt(2)
    
    if not cal.empty:
        cal_func = scipy.interpolate.interp1d(cal['cal_freq'], cal['cal_val'], kind='linear', 
                                              bounds_error=False, fill_value='extrapolate')
        psdRMS /= 10 ** (cal_func(f_vals) / 10.0)
    
    df_psd = pd.DataFrame({'f': f_vals, 'psd': psdRMS})
    
    f_bands = third_octave_bands(25000)  # Use 25 kHz as the maximum frequency
    
    spl_array = np.array([np.sum(df_psd['psd'][df_psd['f'].between(f_band[0], f_band[2])]) 
                          for f_band in f_bands]) * df
    
    df_spl = pd.DataFrame({'f': f_bands[:, 1], 'val': spl_array})
    
    return df_spl

def list_files(directory, pattern):
    files = []
    for root, _, filenames in os.walk(directory):
        for filename in filenames:
            if re.match(pattern, filename):
                files.append(os.path.join(root, filename))
    return sorted(files, key=lambda x: datetime.strptime(re.search(r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$', x).group(1), '%Y%m%dT%H%M%S'))

# Paramètres
fs_in = 64000
directory = "/Volumes/Extreme SSD/Rum island"
pattern = r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$'

cal = pd.DataFrame({
    'cal_freq': np.linspace(10000, 200000, 20),
    'cal_val': np.array([
        -176.8, -176.6, -176.7, -176.8, -177.3, -177.7, -178.3, -178.2, -178.8, -178.9,
        -179.3, -179.6, -179.3, -178.9, -179.7, -180.2, -180.8, -180.5, -181.0, -180.7])
})

# Dates de début et de fin de l'analyse
start_date = datetime.strptime('20230915T163500', '%Y%m%dT%H%M%S')
end_date = datetime.strptime('20250531T235500', '%Y%m%dT%H%M%S')

files = list_files(directory, pattern)

# Filtrer les fichiers entre les dates de début et de fin
files_to_process = [file for file in files if start_date <= datetime.strptime(re.search(r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$', file).group(1), '%Y%m%dT%H%M%S') <= end_date]

csv_path = "/Users/mathiaspouly/Desktop/SOUNDSCAPE RESULTS/Spectral Results/Third octave/psd_rms_third_octave_band.csv"

# Utilisation de tqdm pour la barre de progression
for file in tqdm(files_to_process, desc="Processing files"):
    try:
        audioIn, fs = sf.read(file, start=0, stop=300*fs_in)
        df_spl = wavtoSPL(audioIn=audioIn, fs=fs, cal=cal)
        
        # Extraction de la date à partir du nom du fichier et ajout au DataFrame
        date_str = re.search(r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$', file).group(1)
        date = datetime.strptime(date_str, '%Y%m%dT%H%M%S')
        df_spl['date'] = date
        
        # Ajouter les données au fichier CSV au fur et à mesure
        df_spl.to_csv(csv_path, mode='a', header=False, index=False)
    except Exception as e:
        print(f"Error processing file {file}: {e}")

print(f"DataFrame updated and saved to {csv_path}")


#%%################################ ADD PSD BEFORE SPECIFIC BAND #%%################################

import numpy as np
import soundfile as sf
import pandas as pd
import scipy
import os
import re
from datetime import datetime
from tqdm import tqdm

def specific_bands():
    # Define the specific frequency bands
    bands = np.array([
        (57, 71),    # Corresponds to the third octave band centered at 63 Hz
        (113, 141),  # Corresponds to the third octave band centered at 125 Hz
        (10, 25000),
        (7500, 8500),
        (19500, 20500),
        (10, 100),
        (100, 1000),
        (500, 15000),
        (15000, 25000)
    ])
    return bands

def wavtoSPL(audioIn, fs, cal):
    df = 1
    NFFT = int(fs / float(df))
    noverlap_par = int(NFFT * 0.5)
    
    # Ensure NFFT is not larger than the length of the input signal
    if NFFT > len(audioIn):
        NFFT = len(audioIn)
        
    # Ensure noverlap_par is less than NFFT
    if noverlap_par >= NFFT:
        noverlap_par = NFFT - 1
    
    window_par = scipy.signal.get_window('hann', Nx=NFFT, fftbins=True)
    
    f_vals, _, psdArr = scipy.signal.spectrogram(audioIn, fs=fs, nperseg=NFFT, nfft=NFFT, 
                                                 window=window_par, noverlap=noverlap_par, 
                                                 return_onesided=True, scaling='density', mode='psd')
    
    psd = np.mean(psdArr, axis=1)
    psdRMS = psd / np.sqrt(2)
    
    if not cal.empty:
        cal_func = scipy.interpolate.interp1d(cal['cal_freq'], cal['cal_val'], kind='linear', 
                                              bounds_error=False, fill_value='extrapolate')
        psdRMS /= 10 ** (cal_func(f_vals) / 10.0)
    
    df_psd = pd.DataFrame({'f': f_vals, 'psd': psdRMS})
    
    f_bands = specific_bands()
    
    spl_array = np.array([np.sum(df_psd['psd'][df_psd['f'].between(f_band[0], f_band[1])]) 
                          for f_band in f_bands]) * df
    
    df_spl = pd.DataFrame({'f_band': [f"{f_band[0]}-{f_band[1]}" for f_band in f_bands], 'val': spl_array})
    
    return df_spl

def list_files(directory, pattern):
    files = []
    for root, _, filenames in os.walk(directory):
        for filename in filenames:
            if re.match(pattern, filename):
                files.append(os.path.join(root, filename))
    return sorted(files, key=lambda x: datetime.strptime(re.search(r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$', x).group(1), '%Y%m%dT%H%M%S'))

# Paramètres
fs_in = 64000
directory = "/Volumes/Extreme SSD/Rum island"
pattern = r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$'

cal = pd.DataFrame({
    'cal_freq': np.linspace(10000, 200000, 20),
    'cal_val': np.array([
        -176.8, -176.6, -176.7, -176.8, -177.3, -177.7, -178.3, -178.2, -178.8, -178.9,
        -179.3, -179.6, -179.3, -178.9, -179.7, -180.2, -180.8, -180.5, -181.0, -180.7])
})

# Dates de début et de fin de l'analyse
start_date = datetime.strptime('20250404T072000', '%Y%m%dT%H%M%S')
end_date = datetime.strptime('20250531T235500', '%Y%m%dT%H%M%S')

files = list_files(directory, pattern)

# Filtrer les fichiers entre les dates de début et de fin
files_to_process = [file for file in files if start_date <= datetime.strptime(re.search(r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$', file).group(1), '%Y%m%dT%H%M%S') <= end_date]

csv_path = "/Users/mathiaspouly/Desktop/SOUNDSCAPE RESULTS/Spectral Results/Specific band/psd_rms_specific_band.csv"

# Utilisation de tqdm pour la barre de progression
for file in tqdm(files_to_process, desc="Processing files"):
    try:
        audioIn, fs = sf.read(file, start=0, stop=300*fs_in)
        df_spl = wavtoSPL(audioIn=audioIn, fs=fs, cal=cal)
        
        # Extraction de la date à partir du nom du fichier et ajout au DataFrame
        date_str = re.search(r'ICLISTENHF\d+_(\d{8}T\d{6})\.\d{3}Z_.*\.flac$', file).group(1)
        date = datetime.strptime(date_str, '%Y%m%dT%H%M%S')
        df_spl['date'] = date
        
        # Ajouter les données au fichier CSV au fur et à mesure
        df_spl.to_csv(csv_path, mode='a', header=False, index=False)
    except Exception as e:
        print(f"Error processing file {file}: {e}")
        continue

print(f"DataFrame updated and saved to {csv_path}")

#%%


#%%################################    CONVERT PSD INTO SPL   #%%################################

import pandas as pd
import numpy as np

# Chemin vers le fichier CSV produit dans le script initial
input_csv_path = "/Volumes/Extreme SSD/Acoustics results/Spectral Results/Specific band/psd_broadband.csv"
# Chemin vers le nouveau fichier CSV à créer
output_csv_path ="/Volumes/Extreme SSD/Acoustics results/Spectral Results/Specific band/spl_broadband.csv"

# Lecture du fichier CSV initial
df = pd.read_csv(input_csv_path, on_bad_lines='warn')

# Calcul des SPL RMS pour chaque fréquence
df['spl_rms'] = 10.0 * np.log10(df['val'])

# Gestion des doublons dans la colonne 'date'
df = df.drop_duplicates(subset=['date', 'f'])

# Pivotement du DataFrame pour avoir une colonne pour chaque fréquence
df_pivot = df.pivot(index='date', columns='f', values='spl_rms').reset_index()

# Enregistrement des résultats dans un nouveau fichier CSV
df_pivot.to_csv(output_csv_path, index=False)
print(f"Nouveau CSV avec les SPL RMS par fréquence enregistré à {output_csv_path}")


#%% 




#%%################################   SPL DISTRIBUTION PLOT  FROM PSD   #%%######################

import pandas as pd
import numpy as np
import matplotlib.pyplot as plt

# Lecture du CSV pour les calculs des percentiles et de la moyenne
csv_path = '/Volumes/Extreme SSD/Acoustics results/Spectral Results/Hybrid milli decade/1 Hz resolution/psd_rms_hybridmillidecade_1Hz.csv'
all_spl_df = pd.read_csv(csv_path)

# Calculer les SPL à partir des valeurs PSD RMS présentes dans le CSV
# Supposons que les valeurs PSD RMS sont dans une colonne nommée 'psd_rms'
all_spl_df['spl'] = 10 * np.log10(all_spl_df['val'])

# Exclude the 'date' column for mean calculation
mean_spl_rms = all_spl_df.groupby('f').mean(numeric_only=True).reset_index()

# Calcul des percentiles à partir des valeurs SPL calculées
percentiles = [5, 25, 50, 75, 95]
percentile_values = {p: [] for p in percentiles}
frequencies = all_spl_df['f'].unique()

for f in frequencies:
    spl_values = all_spl_df[all_spl_df['f'] == f]['spl']
    for p in percentiles:
        percentile_values[p].append(np.percentile(spl_values, p))

# Définition des couleurs personnalisées
colors = {
    'L50': '#58729F',       # Bleu foncé
    'L25-L75': '#7BA0DF',   # Bleu clair
    'L5-L95': '#8CB7FF',    # Bleu très clair
    'Mean SPL RMS': '#6E6FFF' # Noir
}

# Tracé des aires des percentiles
plt.fill_between(frequencies, percentile_values[5], percentile_values[95],
                 color=colors['L5-L95'], alpha=0.5, label='L5-L95')
plt.fill_between(frequencies, percentile_values[25], percentile_values[75],
                 color=colors['L25-L75'], alpha=0.7, label='L25-L75')

# Tracé des percentiles L50 en bleu foncé
plt.semilogx(frequencies, percentile_values[50], label='L50', color=colors['L50'])

# Tracé de la courbe SPL RMS moyenne en noir
plt.semilogx(mean_spl_rms['f'], mean_spl_rms['spl'], label='SPL RMS', color=colors['Mean SPL RMS'])

plt.xlim(10, 25000)
plt.ylim()
plt.xlabel('Frequency (Hz)')
plt.ylabel('SPL (dB re 1 µPa²)')
plt.title('SPL RMS and Percentiles Distribution Plot for All Files')
plt.legend()
plt.grid(True, which="both", linestyle="--", linewidth=0.5)

# Enregistrer le plot avec une résolution plus élevée
plt.savefig('/Volumes/Extreme SSD/Acoustics results/Spectral Results/Third octave/PSD plot.png', dpi=600)
plt.show()





#%%################################      LTAS FROM SPL     #%%################################

import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
from datetime import datetime

def plot_ltsa(csv_path, output_path, start_date=None, end_date=None):
    # Lecture du fichier CSV
    df = pd.read_csv(csv_path)
    
    # Nettoyer les dates pour s'assurer qu'elles sont au bon format
    df['date'] = df['date'].str.strip()
    
    # Conversion des dates en objets datetime
    df['date'] = pd.to_datetime(df['date'], format='%Y-%m-%d %H:%M:%S', errors='coerce')
    
    # Filtrer les données par date si les dates de début et de fin sont fournies
    if start_date:
        df = df[df['date'] >= pd.to_datetime(start_date)]
    if end_date:
        df = df[df['date'] <= pd.to_datetime(end_date)]
    
    # Tri des données par date
    df = df.sort_values(by='date')
    
    # Extraction des fréquences et des dates
    frequencies = df.columns[1:].astype(float)
    dates = df['date']
    
    # Extraction des valeurs SPL
    spl_values = df.iloc[:, 1:].values.T
    
    # Création de la figure et des axes pour le plot
    fig, ax = plt.subplots(figsize=(10, 6))
    
    # Création du spectrogramme LTSA
    cax = ax.imshow(spl_values, aspect='auto', origin='lower',
                    extent=[0, len(dates),
                            frequencies.min(), frequencies.max()],
                    cmap='magma')
    
    # Ajout des étiquettes et du titre
    ax.set_xlabel('Time')
    ax.set_ylabel('Frequency (Hz)')
    ax.set_yscale('log')
    ax.set_ylim(20, 25000)
    ax.set_title('Long Term Average Spectrum (LTSA)')
    
    # Ajustement dynamique des étiquettes de l'axe X
    date_range = dates.max() - dates.min()
    if date_range <= pd.Timedelta(days=1):  # Échelle d'une journée
        ax.set_xticks(np.linspace(0, len(dates) - 1, num=10))
        ax.set_xticklabels(dates.dt.strftime('%H:%M').iloc[np.linspace(0, len(dates) - 1, num=10).astype(int)], rotation=45, ha='right')
    elif date_range <= pd.Timedelta(days=30):  # Moins d'un mois
        ax.set_xticks(np.linspace(0, len(dates) - 1, num=10))
        ax.set_xticklabels(dates.dt.strftime('%d/%m').iloc[np.linspace(0, len(dates) - 1, num=10).astype(int)], rotation=45, ha='right')
    else:  # Plus d'un mois
        ax.set_xticks(np.linspace(0, len(dates) - 1, num=10))
        ax.set_xticklabels(dates.dt.strftime('%m/%y').iloc[np.linspace(0, len(dates) - 1, num=10).astype(int)], rotation=45, ha='right')
    
    # Ajout de la barre de couleur
    cbar = fig.colorbar(cax, ax=ax, format='%2.0f dB')
    cbar.set_label('Power Spectral Density (dB re 1 µPa²)')
    
    # Enregistrement du plot
    plt.savefig(output_path)
    plt.show()

# Paramètres
csv_path = "/Volumes/Extreme SSD/Acoustics results/Spectral Results/Hybrid milli decade/1 Hz resolution/spl_rms_hybridmillidecade_1Hz.csv"
output_path = "/Volumes/Extreme SSD/Acoustics results/Spectral Results/Hybrid milli decade/ltsa_plot.png"

# Date de début et de fin pour le LTSA
start_date = "2024-04-24 00:00:00"
end_date = "2025-01-31 00:00:00"

# Création du plot LTSA
plot_ltsa(csv_path, output_path, start_date, end_date)



#%%

