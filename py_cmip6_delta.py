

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

## Función
def _coord(ds, names):
    for n in names:
        if n in ds.coords or n in ds.data_vars:
            return ds[n]
    raise KeyError(f'No coordinate among {names}; available: {list(ds.coords)} {list(ds.data_vars)}')



