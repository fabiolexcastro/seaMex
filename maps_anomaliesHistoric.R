
# Load libraries ----------------------------------------------------------
library(pacman)
p_load(terra, tidyverse, glue, stringr, fs, RColorBrewer, ggspatial, sf, rnaturalearth, rnaturalearthdata)

rm(list = ls())
sf_use_s2(FALSE)

# Data --------------------------------------------------------------------
root <- './tif/anom_005'
dout <- './png/anom_005_monthly'   
dtif <- './tif/anom_005_monthly'
refp <- 2006:2025  
prdo <- 2016:2025  
qntl <- 0.98       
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
make.map <- function(avrg, vari, rela = FALSE){
  
  ##
  # avrg <- avgs[[1]]
  # vari <- 'thetao'
  # rela <- FALSE
  
  ## Palette, units and label of the variable
  cat('Mapping: ', vari, '\n', sep = '')
  ppal <- filter(pals, vari == .env$vari)
  if(nrow(ppal) == 0) ppal <- tibble(vari = vari, labl = vari, pall = 'RdBu', revs = TRUE, unts = '')
  colr <- brewer.pal(11, ppal$pall)
  if(ppal$revs) colr <- rev(colr)
  unts <- if(rela) '%' else ppal$unts
  
  ## Colour limits: symmetric around 0 and common to the 12 months
  lims <- quantile(abs(values(avrg, mat = FALSE)), qntl, na.rm = TRUE) |> unname() |> signif(2)
  lims <- c(-lims, lims)
  
  ## Raster to table (only sea cells)
  names(avrg) <- mlbl
  tble <- as.data.frame(avrg, xy = TRUE, na.rm = NA) |>
    pivot_longer(-c(x, y), names_to = 'mnth', values_to = 'valu') |>
    drop_na(valu) |>
    mutate(mnth = factor(mnth, levels = mlbl))
  
  ## Land cropped to the raster extent
  extn <- ext(avrg) |> as.vector()
  bbox <- st_bbox(c(xmin = extn[[1]], ymin = extn[[3]], xmax = extn[[2]], ymax = extn[[4]]), crs = st_crs(land))
  lndc <- st_crop(land, bbox) |> suppressMessages()
  
  ## Scale bar and north arrow only in the last panel
  last <- tibble(mnth = factor('Diciembre', levels = mlbl))
  sbtl <- glue('Promedio {min(prdo)}–{max(prdo)} de cada mes ({length(prdo)} años) · referencia {min(refp)}–{max(refp)}')
  capt <- glue('Escala común a los 12 meses, saturada en ±{lims[2]} {unts}')
  
  ## Map: 12 panels, 4 rows x 3 columns
  gmap <- ggplot() +
    geom_raster(data = tble, aes(x = x, y = y, fill = valu)) +
    geom_sf(data = lndc, fill = 'grey88', col = 'grey45', linewidth = 0.15) +
    scale_fill_gradientn(colours = colr, limits = lims, oob = scales::squish, name = unts) +
    facet_wrap(~ mnth, nrow = 4, ncol = 3, drop = FALSE) +
    coord_sf(xlim = extn[1:2], ylim = extn[3:4], expand = FALSE) +
    annotation_scale(data = last, location = 'bl', width_hint = 0.3, text_cex = 0.5) +
    annotation_north_arrow(data = last, location = 'tr', which_north = 'true', height = unit(0.6, 'cm'), width = unit(0.6, 'cm'), style = north_arrow_fancy_orienteering) +
    labs(title = glue('Anomalía media mensual de {ppal$labl}'), subtitle = sbtl, caption = capt, x = NULL, y = NULL) +
    theme_bw(base_size = 14) +
    theme(
      panel.grid = element_blank(),
      axis.text = element_text(size = 6),
      strip.background = element_blank(),
      strip.text = element_text(face = 'bold'),
      legend.key.height = unit(2, 'cm'),
      plot.subtitle = element_text(colour = 'grey30', size = 11),
      plot.caption = element_text(hjust = 0, colour = 'grey30', size = 9)
    )
  
  ## To write the map
  sufx <- if(rela) 'anompct' else 'anom'
  dir_create(dout)
  ggsave(glue('{dout}/{vari}_{sufx}_mean{min(prdo)}-{max(prdo)}_ref{min(refp)}-{max(refp)}.png'), gmap, width = 8.5, height = 10, dpi = 300)
  return(gmap)
  
}

# To calculate the mean anomaly of each month over prdo -------------------
##
file <- fles$fles[5]
vari <- 'thetao'
rela <- FALSE

calc.avrg.mnth <- function(file, vari, rela = FALSE){
  
  ## To start
  cat('To start: ', basename(file), '\n')
  rst <- rast(file)
  stopifnot('El raster debe estar en lon/lat' = is.lonlat(rst))
  dtes <- get.ym(rst)
  
  ## Every month of every year 
  miss <- setdiff(prdo, dtes$year)
  if(length(miss) > 0) stop(glue('Años de prdo que no están en el raster: {paste(miss, collapse = ", ")}'))
  lyrs <- which(dtes$year %in% prdo)
  nmes <- table(factor(dtes$mnth[lyrs], levels = 1:12))
  stopifnot('Faltan meses en algún año de prdo' = all(nmes == length(prdo)))
  
  ## Promedio de todos los meses
  avrg <- map(1:12, function(m){
    print(m)
    lyr <- lyrs[dtes$mnth[lyrs] == m]
    avg <- mean(rst[[lyr]], na.rm = TRUE)
    return(avg)
  }) |> rast()

  chck <- rst[[which(dtes$year %in% refp & dtes$mnth == 1)]] |> mean(na.rm = TRUE) |> global('mean', na.rm = TRUE) |> pull(mean)
  cat('Check (mean of the Januaries over refp, should be ~0): ', round(chck, 4), '\n', sep = '')
  
  ## To write the raster
  sufx <- if(rela) 'anompct' else 'anom'
  names(avrg) <- glue('{vari}_m{sprintf("%02d", 1:12)}_{sufx}')
  dir_create(dtif)
  avrg <- writeRaster(avrg, glue('{dtif}/{vari}_{sufx}_mean{min(prdo)}-{max(prdo)}_ref{min(refp)}-{max(refp)}_005.tif'), overwrite = TRUE)
  
  ## Mean + Mean
  avrg.avrg <- mean(avrg)
  writeRaster(avrg.avrg, glue('{dtif}/{vari}_{sufx}_mean{min(prdo)}-{max(prdo)}_ref{min(refp)}-{max(refp)}_005_mean.tif'), overwrite = TRUE)
  cat('Done!\n')
  return(list(mnth = avrg, anul = avrg.avrg))
  
}

# To make the map 12 months + average -------------------------------------
avgs <- calc.avrg.mnth(file = fles$fles[1], vari = fles$vari[1], rela = fles$rela[1])

avrg <- avgs[[1]]
vari <- 'thetao'
rela <- FALSE

make.map <- function(avrg, vari, rela = FALSE){
  
  ## Palette, units and label of the variable
  cat('Mapping: ', vari, '\n', sep = '')
  ppal <- filter(pals, vari == .env$vari)
  if(nrow(ppal) == 0) ppal <- tibble(vari = vari, labl = vari, pall = 'RdBu', revs = TRUE, unts = '')
  colr <- brewer.pal(11, ppal$pall)
  if(ppal$revs) colr <- rev(colr)
  unts <- if(rela) '%' else ppal$unts
  
  ## Colour limits: symmetric around 0 and common to the 12 months
  lims <- quantile(abs(values(avrg, mat = FALSE)), qntl, na.rm = TRUE) |> unname() |> signif(2)
  lims <- c(-lims, lims)
  
  ## Raster to table (only sea cells)
  names(avrg) <- mlbl
  tble <- as.data.frame(avrg, xy = TRUE, na.rm = NA) |>
    pivot_longer(-c(x, y), names_to = 'mnth', values_to = 'valu') |>
    drop_na(valu) |>
    mutate(mnth = factor(mnth, levels = mlbl))
  
  ## Land cropped to the raster extent
  extn <- ext(avrg) |> as.vector()
  bbox <- st_bbox(c(xmin = extn[[1]], ymin = extn[[3]], xmax = extn[[2]], ymax = extn[[4]]), crs = st_crs(land))
  lndc <- st_crop(land, bbox) |> suppressMessages()
  
  ## Scale bar and north arrow only in the last panel
  last <- tibble(mnth = factor('Diciembre', levels = mlbl))
  sbtl <- glue('Promedio {min(prdo)}–{max(prdo)} de cada mes ({length(prdo)} años) · referencia {min(refp)}–{max(refp)}')
  capt <- glue('Escala común a los 12 meses, saturada en ±{lims[2]} {unts}')
  
  ## Map
  gmap <- ggplot() +
    geom_raster(data = tble, aes(x = x, y = y, fill = valu)) +
    geom_sf(data = lndc, fill = 'grey88', col = 'grey45', linewidth = 0.15) +
    scale_fill_gradientn(colours = colr, limits = lims, oob = scales::squish, name = unts) +
    facet_wrap(~ mnth, nrow = 4, ncol = 3, drop = FALSE)  +
    coord_sf(xlim = extn[1:2], ylim = extn[3:4], expand = FALSE) +
    annotation_scale(data = last, location = 'bl', width_hint = 0.3, text_cex = 0.5) +
    annotation_north_arrow(data = last, location = 'tr', which_north = 'true', height = unit(0.6, 'cm'), width = unit(0.6, 'cm'), style = north_arrow_fancy_orienteering) +
    labs(title = glue('Anomalía media mensual de {ppal$labl}'), subtitle = sbtl, caption = capt, x = NULL, y = NULL)  +
    theme_bw(base_size = 14) +
    theme(
      panel.grid = element_blank(),
      axis.text = element_text(size = 6),
      strip.background = element_blank(),
      strip.text = element_text(face = 'bold'),
      legend.key.height = unit(2, 'cm'),
      plot.subtitle = element_text(colour = 'grey30', size = 11),
      plot.caption = element_text(hjust = 0, colour = 'grey30', size = 9)
    )
  
  gmap
  
  ## To write the map
  sufx <- if(rela) 'anompct' else 'anom'
  dir_create(dout)
  ggsave(glue('{dout}/{vari}_{sufx}_mean{min(prdo)}-{max(prdo)}_ref{min(refp)}-{max(refp)}.png'), gmap, width = 8.5, height = 10, dpi = 300)
  return(gmap)
  
}

# Función para hacer el mapa del promedio de los 12 meses -----------------

anul <- avgs$anul
vari <- 'thetao'
rela <- FALSE

make.map.anul <- function(anul, vari, rela = FALSE){
  
  ## Palette, units and label of the variable
  cat('Mapping (mean of the 12 months): ', vari, '\n', sep = '')
  ppal <- filter(pals, vari == .env$vari)
  if(nrow(ppal) == 0) ppal <- tibble(vari = vari, labl = vari, pall = 'RdBu', revs = TRUE, unts = '')
  
  colr <- brewer.pal(11, ppal$pall)
  if(ppal$revs) colr <- rev(colr)
  unts <- if(rela) '%' else ppal$unts
  
  ## Colour limits
  lims <- quantile(abs(values(anul, mat = FALSE)), qntl, na.rm = TRUE) |> unname() |> signif(2)
  lims <- c(-lims, lims)
  
  ## Raster to table (only sea cells)
  tble <- as.data.frame(anul, xy = TRUE, na.rm = TRUE) |> setNames(c('x', 'y', 'valu'))
  
  ## Land cropped to the raster extent
  extn <- ext(anul) |> as.vector()
  bbox <- st_bbox(c(xmin = extn[[1]], ymin = extn[[3]], xmax = extn[[2]], ymax = extn[[4]]), crs = st_crs(land))
  lndc <- st_crop(land, bbox) |> suppressMessages()
  
  sbtl <- glue('Promedio de los 12 meses, {min(prdo)}–{max(prdo)} · referencia {min(refp)}–{max(refp)}')
  capt <- glue('Escala saturada en ±{lims[2]} {unts}')
  
  ## Map: one panel
  gmap <- ggplot() +
    geom_raster(data = tble, aes(x = x, y = y, fill = valu)) +
    geom_sf(data = lndc, fill = 'grey88', col = 'grey45', linewidth = 0.2) +
    scale_fill_gradientn(colours = colr, limits = lims, oob = scales::squish, name = unts) +
    coord_sf(xlim = extn[1:2], ylim = extn[3:4], expand = FALSE) +
    annotation_scale(location = 'bl', width_hint = 0.3, text_cex = 0.7) +
    annotation_north_arrow(location = 'tr', which_north = 'true', height = unit(1, 'cm'), width = unit(1, 'cm'), style = north_arrow_fancy_orienteering) +
    labs(title = glue('Anomalía media de {ppal$labl}'), subtitle = sbtl, caption = capt, x = NULL, y = NULL) +
    theme_bw(base_size = 14) +
    theme(
      panel.grid = element_blank(),
      axis.text = element_text(size = 8),
      legend.key.height = unit(2, 'cm'),
      plot.subtitle = element_text(colour = 'grey30', size = 11),
      plot.caption = element_text(hjust = 0, colour = 'grey30', size = 9)
    )

  ## To write the map
  sufx <- if(rela) 'anompct' else 'anom'
  dir_create(dout)
  ggsave(glue('{dout}/{vari}_{sufx}_mean{min(prdo)}-{max(prdo)}_ref{min(refp)}-{max(refp)}_mean.png'), gmap, width = 7, height = 7.5, dpi = 300)
  return(gmap)
  
}


# Loop --------------------------------------------------------------------
maps <- map(seq_len(nrow(fles)), function(i){
  
  fle  <- slice(fles, i)
  avgs <- calc.avrg.mnth(file = fle$fles, vari = fle$vari, rela = fle$rela)
  gmnt <- make.map(avrg = avgs$mnth, vari = fle$vari, rela = fle$rela)
  ganl <- make.map.anul(anul = avgs$anul, vari = fle$vari, rela = fle$rela)
  return(list(mnth = gmnt, anul = ganl))
  
})

