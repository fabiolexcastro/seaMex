
# Load libraries ----------------------------------------------------------
library(pacman)
p_load(terra, tidyverse, glue, stringr, fs, RColorBrewer, ggspatial, sf, rnaturalearth, rnaturalearthdata)

rm(list = ls())
sf_use_s2(FALSE)

# Data --------------------------------------------------------------------
path <- './tif/anom_005'
root <- path
dout <- './png/anom_005'          ## Maps
dann <- './tif/anom_005_annual'   ## Annual means (one layer per year)
refp <- 2006:2025  ## The same reference period used in calc.anom
qntl <- 0.98        ## Colour limits: quantile of |annual anomaly| over all the years; beyond it the colour saturates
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

## Only the monthly anomalies of this reference period (names: thetao_2000-2025_anom_month_ref2006-2025_005)
fles <- tibble(fles = fles) |>
  mutate(
    name = basename(fles) |> path_ext_remove(),
    vari = str_extract(name, '^[^_]+'),
    tstp = str_extract(name, '(month|year)(?=_ref)'),
    rela = str_detect(name, '_anompct_')
  ) |>
  filter(str_detect(name, glue('_ref{min(refp)}-{max(refp)}')), tstp == 'month')

stopifnot('No hay anomalías mensuales con ese período de referencia en root' = nrow(fles) > 0)
print(select(fles, name, vari, rela))
