# Load libraries ----------------------------------------------------------
library(pacman)
p_load(reticulate, terra, tidyverse, glue, stringr, fs)

rm(list = ls())

# Python ------------------------------------------------------------------
Sys.setenv(RETICULATE_PYTHON = 'managed', UV_PYTHON_PREFERENCE = 'only-managed')
reticulate::py_require('copernicusmarine')
cm <- reticulate::import('copernicusmarine')

stopifnot('Faltan las credenciales de Copernicus Marine en ~/.Renviron (ver comentario arriba)' =
            Sys.getenv('COPERNICUSMARINE_SERVICE_USERNAME') != '' & Sys.getenv('COPERNICUSMARINE_SERVICE_PASSWORD') != '')

fle <- path.expand('~/.Renviron')
fle                
file.exists(fle)   
file.edit(fle)     

# Parameters --------------------------------------------------------------
xmin <- -117                      ## Longitude
xmax <- -103                      ## before: -105.35
ymin <- 18                        ## Latitude; before: 19.5
ymax <- 31.8
strt <- '2000-01-01T00:00:00'
endd <- '2025-12-31T00:00:00'
fchs <- seq(as.Date('2000-01-01'), as.Date('2025-12-01'), by = 'month')   ## 312 months
draw <- './raw'                   ## NetCDF downloaded
dtif <- './tif/baseline_yearly'   ## Monthly series by variable (input of calc.anom)
