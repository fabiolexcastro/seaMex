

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


def calc_delta(hist, ssp, var, refp=(2000, 2020), wins=((2041, 2060), (2081, 2100)),
               bbox=(-125, -80, 5, 38), mode='add'):
    """Mensual (1-12) and anual (0) delta for cada ventana, on the native grid, dentro del área."""

    refp = [int(v) for v in refp]
    wins = [[int(v) for v in w] for w in wins]
    
    # Historical up to 2014 + ssp370 from 2015: the reference 2000-2020 needs both
    da = xr.concat([hist[var].sel(time=slice(str(refp[0]), '2014')),
                    ssp[var].sel(time=slice('2015', None))],
                   dim='time', coords='minimal', compat='override', join='override').squeeze(drop=True)
