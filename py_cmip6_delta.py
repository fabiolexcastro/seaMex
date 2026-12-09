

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
    
    # Historical  2014 + ssp370 de 2015
    da = xr.concat([hist[var].sel(time=slice(str(refp[0]), '2014')),
                    ssp[var].sel(time=slice('2015', None))],
                   dim='time', coords='minimal', compat='override', join='override').squeeze(drop=True)

    # Latitude / longitude 
    lat = _coord(hist, LAT_NAMES)
    lon = _coord(hist, LON_NAMES)
    if lat.ndim == 1:
        lat, lon = xr.broadcast(lat, lon)
        lat = lat.transpose(*[d for d in da.dims if d in lat.dims])
        lon = lon.transpose(*lat.dims)
    lon = ((lon + 180) % 360) - 180
    
    # Subset to the bbox with index ranges (works for curvilinear grids)
    msk = (lon >= bbox[0]) & (lon <= bbox[1]) & (lat >= bbox[2]) & (lat <= bbox[3])
    idx = np.argwhere(msk.values)
    
    if idx.size == 0:
        raise ValueError(f'{var}: no grilla celda dentro del área')
    ydm, xdm = lat.dims
    sel = {ydm: slice(idx[:, 0].min(), idx[:, 0].max() + 1), xdm: slice(idx[:, 1].min(), idx[:, 1].max() + 1)}

    sub = da.isel(sel).transpose('time', ydm, xdm).load()
    lts = lat.isel(sel).values
    lns = lon.isel(sel).values
    
     # Units
    unt = str(da.attrs.get('units', ''))
    fct = FACTOR.get(var, {}).get(unt, 1.0)
    vls = sub.values.astype('float64') * fct
    
    yrs = sub['time'].dt.year.values
    mns = sub['time'].dt.month.values
    
    def clim(y0, y1):
        sl = (yrs >= y0) & (yrs <= y1)
        cnt = np.bincount(mns[sl], minlength=13)[1:]
        if not np.all(cnt == (y1 - y0 + 1)):
            raise ValueError(f'{var}: incomplete period {y0}-{y1} (years per calendar month: {cnt.tolist()})')
            mon = np.stack([vls[sl & (mns == m)].mean(axis=0) for m in range(1, 13)])
            ann = vls[sl].mean(axis=0)
            return np.concatenate([mon, ann[None]], axis=0) 
          
    ref = clim(*refp)
