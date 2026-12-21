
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

# Obtener año y nombre de cada raster -------------------------------------
get.ym <- function(rst){
  
  ##
  nms  <- names(rst)
  year <- str_extract(nms, '(19|20)\\d{2}') |> as.numeric()
  mnth <- str_match(nms, '(19|20)\\d{2}_(\\d{2})(?!\\d)')[, 3] |> as.numeric()
  
  ## Desde el tiempo
  if((anyNA(year) | anyNA(mnth)) & has.time(rst)){
    tinf <- time(rst)
    year <- as.numeric(format(tinf, '%Y'))
    mnth <- as.numeric(format(tinf, '%m'))
  }
  
  dtes <- tibble(year = year, mnth = mnth)
  stopifnot(
    'El raster debe ser mensual (año y mes en cada capa)' = !anyNA(dtes$year) & !anyNA(dtes$mnth),
    'Fechas repetidas (año-mes) en las capas' = anyDuplicated(dtes) == 0
  )
  return(dtes)
  
}

# To get the colour limits ------------------------------------------------
get.lims <- function(rst, qntl = 0.98){
  
  ## Symmetric around 0 and from all the layers, so every month and year share the scale
  vals <- values(rst, mat = FALSE)
  lims <- quantile(abs(vals), qntl, na.rm = TRUE) |> unname() |> signif(2)
  return(c(-lims, lims))
  
}

file <- fles$fles[1]


# Make maps ---------------------------------------------------------------
rst <- rast(fles$fles[1])
year <- 2006
vari <- 'chl'
lims <- NULL
rela <- FALSE
dout<- './png/anom'

make.map <- function(rst, year, vari, rela = FALSE, lims = NULL, dout = './png/anom'){
  
  ## To start
  dtes <- get.ym(rst)
  stopifnot('El año no está en el raster' = year %in% dtes$year)
  cat('Mapping: ', vari, ' ', year, '\n', sep = '')

  ## Palette, units and label of the variable
  ppal <- filter(pals, vari == .env$vari)
  ppal
  if(nrow(ppal) == 0) ppal <- tibble(vari = vari, labl = vari, pall = 'RdBu', revs = TRUE, unts = '')
  colr <- brewer.pal(11, ppal$pall)
  if(ppal$revs) colr <- rev(colr)
  unts <- if(rela) '%' else ppal$unts
  
  ## Colour limits
  if(is.null(lims)) lims <- get.lims(rst)
  lyrs <- which(dtes$year == year)
  lyer <- rst[[lyrs]]
  names(lyer) <- glue('m{sprintf("%02d", dtes$mnth[lyrs])}')
  
  ## Tibble
  tble <- as.data.frame(lyer, xy = TRUE, na.rm = NA) |>
    pivot_longer(-c(x, y), names_to = 'mnth', values_to = 'valu') |>
    drop_na(valu) |>
    mutate(mnth = factor(mlbl[as.numeric(str_extract(mnth, '\\d{2}'))], levels = mlbl))
  
  ## Missing months 
  miss <- setdiff(1:12, dtes$mnth[lyrs])
  capt <- glue('Referencia {min(refp)}–{max(refp)} · escala común a todos los meses y años, saturada en ±{lims[2]} {unts}')
  capt
  if(length(miss) > 0) capt <- glue('{capt} · sin datos: {paste(mlbl[miss], collapse = ", ")}')
  
  ## Land cropped to the raster extent
  extn <- ext(rst) |> as.vector()
  bbox <- st_bbox(c(xmin = extn[[1]], ymin = extn[[3]], xmax = extn[[2]], ymax = extn[[4]]), crs = st_crs(land))
  lndc <- st_crop(land, bbox) |> suppressMessages()
  
  ## Scale bar and north arrow only in the last panel#
  last <- tibble(mnth = factor('Diciembre', levels = mlbl))
  
  ## Map: 12 panels, 4 filas y 3 columnas
  gmap <- ggplot() +
    geom_raster(data = tble, aes(x = x, y = y, fill = valu)) +
    geom_sf(data = lndc, fill = 'grey88', col = 'grey45', linewidth = 0.15) +
    scale_fill_gradientn(colours = colr, limits = lims, oob = scales::squish, name = unts) +
    facet_wrap(~ mnth, nrow = 4, ncol = 3, drop = FALSE) +
    coord_sf(xlim = extn[1:2], ylim = extn[3:4], expand = FALSE) +
    annotation_scale(data = last, location = 'bl', width_hint = 0.3, text_cex = 0.5) +
    annotation_north_arrow(data = last, location = 'tr', which_north = 'true', height = unit(0.6, 'cm'), width = unit(0.6, 'cm'), style = north_arrow_fancy_orienteering) +
    labs(title = glue('Anomalía mensual de {ppal$labl}, {year}'), caption = capt, x = NULL, y = NULL) +
    theme_bw(base_size = 14) +
    theme(
      panel.grid = element_blank(),
      axis.text = element_text(size = 6),
      strip.background = element_blank(),
      strip.text = element_text(face = 'bold'),
      legend.key.height = unit(2, 'cm'),
      plot.caption = element_text(hjust = 0, colour = 'grey30')
    )
  
  
  
  
  
}



# Calc average month ------------------------------------------------------
calc.avrg.mnth <- function(file){
  
  ##
  cat('To start: ', basename(file), '\n')
  rst <- rast(file)
  stopifnot('El raster debe estar en lon/lat' = is.lonlat(rst))
  plot(rst[[1]])

  lims <- get.lims(rst, qntl = qntl)
  yrss <- get.ym(rst) |> pull(year) |> unique()
  cat('Years: ', min(yrss), '-', max(yrss), ' (', length(yrss), ' PNG) | limits: ±', lims[2], '\n', sep = '')
  
}