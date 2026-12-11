
# Load libraries ----------------------------------------------------------
library(pacman)
p_load(terra, tidyverse, glue, stringr, fs, RColorBrewer, ggspatial, sf, rnaturalearth, rnaturalearthdata)

rm(list = ls())
sf_use_s2(FALSE)

# Data --------------------------------------------------------------------
path <- './tif/anom_005'
root <- path
refp <- 2006:2025  ## The same reference period used in calc.anom
qntl <- 0.98        ## Colour limits: quantile of |anomaly| over all the months and years; beyond it the colour saturates
mlbl <- c('Enero', 'Febrero', 'Marzo', 'Abril', 'Mayo', 'Junio', 'Julio', 'Agosto', 'Septiembre', 'Octubre', 'Noviembre', 'Diciembre')

# Palettes ----------------------------------------------------------------
pals <- tribble(
  ~vari,    ~labl,                 ~pall,  ~revs, ~unts,
  'thetao', 'temperatura del mar', 'RdBu', TRUE,  '°C',
  'so',     'salinidad',           'PuOr', FALSE, 'PSU',
  'chl',    'clorofila-a',         'BrBG', FALSE, 'mg/m³',
  'o2',     'oxígeno disuelto',    'RdBu', FALSE, 'mmol/m³',
  'ph',     'pH',                  'RdBu', FALSE, 'pH'
)

## Land (Natural Earth 1:50m)
land <- ne_countries(scale = 'medium', returnclass = 'sf') |> st_geometry()

# Load data ---------------------------------------------------------------
fles <- dir_ls(root, regexp = '\\.tif$') |> as.character()
fles

# Function promedio  ------------------------------------------------------
file <- fles[1]

calc.avrg.mnth <- function(file){
  
  cat('To start: ', basename(file), '\n')
  
}


