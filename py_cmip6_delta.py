

## Import libraries
import numpy as np
import pandas as pd
import xarray as xr

LAT_NAMES = ['latitude', 'lat', 'nav_lat']
LON_NAMES = ['longitude', 'lon', 'nav_lon']

## Units
FACTOR = {'o2os': {'mol m-3': 1e3},            
          'chlos': {'kg m-3': 1e6}}            
          
## Rangos
RANGE = {'tos': (-3, 40), 'sos': (5, 45), 'phos': (7, 9), 'o2os': (50, 500), 'chlos': (1e-3, 100)}
