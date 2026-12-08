

install.packages(c('pacman', 'reticulate', 'terra', 'tidyverse', 'glue', 'fs'))
packageVersion('reticulate')   # >= 1.41

library(reticulate)

# "C:/scripts/.venv_copernicus/Scripts/python.exe"

Sys.setenv(RETICULATE_PYTHON = 'managed')   # force the uv environment of py_require()

reticulate::py_require('intake-esgf')
esgf <- reticulate::import('intake_esgf')
py_config()        

## Indices
esgf$conf$set(indices = reticulate::dict('discovery.east.esgf.io' = F, 'discovery.west.esgf.io' = F, 'esgf.ceda.ac.uk' = T, 'esgf-data.dkrz.de' = T))

# Parameters --------------------------------------------------------------
vars <- c('tos', 'sos', 'phos', 'o2os', 'chlos')
expr <- c('historical', 'ssp370')

# Función para búsqueda de datos ------------------------------------------

## Prueba
vari <- 'chlos' 
expr <- c('historical', 'ssp370')

#srch.cmip <- function(vari, expr = c('historical', 'ssp370')){
  
  
  
#}


