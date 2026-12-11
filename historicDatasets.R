

##
# Sys.setenv(RETICULATE_PYTHON = "D:/scripts/.venv_copernicus/Scripts/python.exe")

# Load libraries ----------------------------------------------------------
library(pacman)
p_load(reticulate, terra, tidyverse, glue, stringr)

rm(list = ls())

# Setup python ------------------------------------------------------------

## 1. python -m pip install copernicusmarine
## uv pip install copernicusmarine
## uv venv D:\scripts\.venv_copernicus
# D:\scripts\.venv_copernicus\Scripts\activate
# uv pip install copernicusmarine

##
# python -m venv D:\scripts\.venv_copernicus
# D:\scripts\.venv_copernicus\Scripts\activate
# python -m pip install --upgrade pip
# python -m pip install copernicusmarine

####
# 1. uv venv D:\scripts\.venv_copernicus (una sola vez)
# 2. D:\scripts\.venv_copernicus\Scripts\activate (activarlo)
# 3. uv pip install copernicusmarine
# python -m venv D:\scripts\.venv_copernicus
# python -m pip install --upgrade pip


# To process --------------------------------------------------------------
use_python("D:/scripts/.venv_copernicus/Scripts/python.exe", required = TRUE)
cm <- import("copernicusmarine")

## Step 1
cm$subset(
  dataset_id      = "cmems_mod_glo_phy_my_0.083deg_P1M-m",
  variables       = list("thetao", "so"),
  start_datetime  = "2000-01-01T00:00:00",
  end_datetime    = "2025-12-31T00:00:00",
  minimum_longitude = -117, maximum_longitude = -105.35,
  minimum_latitude  =  19.5, maximum_latitude = 31.8,
  minimum_depth   = 0, maximum_depth = 1,
  output_filename = "glorys_sst_sss_thetao_so_2000_2025_mex.nc",
  username = "fcastro12",
  password = "201039406_Fc"
)

rs1 <- rast('./glorys_sst_sss_thetao_so_2000_2025_mex.nc')
rs1

## Tidy the variables names
so     <- rs1[[grep("^so_",     names(rs1))]]   # 312 capas
thetao <- rs1[[grep("^thetao_", names(rs1))]]   # 312 capas

fechas <- seq(as.Date("2000-01-01"), as.Date("2025-12-01"), by = "month")

## Names
nombres_so     <- glue::glue("so_{format(fechas, '%Y_%m')}")
nombres_thetao <- glue::glue("thetao_{format(fechas, '%Y_%m')}")

names(so)     <- nombres_so
names(thetao) <- nombres_thetao

so[[grep(paste0(2006:2025, collapse = '|'), names(so))]] |> 
  names()

## Time
time(so)     <- fechas
time(thetao) <- fechas

# To write the raster -----------------------------------------------------
terra::writeRaster(x = so, filename = './tif/baseline_yearly/so_2000-2025.tif', overwrite = TRUE)
terra::writeRaster(x = thetao, filename = './tif/baseline_yearly/thetao_2000-2025.tif', overwrite = TRUE)


# 2 -----------------------------------------------------------------------

# o2, ph, chl

cm$subset(
  dataset_id = 'cmems_mod_glo_bgc_my_0.25deg_P1M-m',
  variables = list('o2', 'ph', 'chl'),
  start_datetime = '2000-01-01T00:00:00',
  end_datetime = '2025-12-31T00:00:00',
  minimum_longitude = -117, maximum_longitude = -105.35,
  minimum_latitude  =  19.5, maximum_latitude = 31.8,
  output_filename = 'glorys_bgc_o2_ph_chl_2000_2025_mex.nc',
  username = 'fcastro12',
  password = '201039406_Fc'
)

rs2 <- terra::rast('./glorys_bgc_o2_ph_chl_2000_2025_mex.nc')

## Filtering for each variable 
o2  <- rs2[[grep('^o2', names(rs2))]]
ph  <- rs2[[grep('^ph', names(rs2))]]
chl <- rs2[[grep('^chl', names(rs2))]]

## Fechas 
fechas <- seq(as.Date("2000-01-01"), as.Date("2025-12-01"), by = "month")

## To change the names
names(o2) <- glue('o2_{format(fechas, "%Y_%m")}')
names(ph) <- glue('ph_{format(fechas, "%Y_%m")}')
names(chl) <- glue('chl_{format(fechas, "%Y_%m")}')

## To change the time (names)
time(o2) <- fechas
time(ph) <- fechas
time(chl) <- fechas

# To write the raster -----------------------------------------------------
terra::writeRaster(x = o2, filename = './tif/baseline_yearly/o2_2000-2025.tif', overwrite = TRUE)
terra::writeRaster(x = ph, filename = './tif/baseline_yearly/ph_2000-2025.tif', overwrite = TRUE)
terra::writeRaster(x = chl, filename = './tif/baseline_yearly/chl_2000-2025.tif', overwrite = TRUE)

# To check the files ------------------------------------------------------
library(fs)
fles <- dir_ls('./tif/baseline_yearly') |> as.character() 

rstr <- rast(fles[1])

tble <- rstr %>%
  as.data.frame(xy = T) %>%
  mutate(gid = 1:nrow(.)) |> 
  gather(var, value, -c(x, y, gid)) |> 
  as_tibble() |> 
  separate(data = _, col = 'var', into = c('variable', 'month', 'day'), sep = '_') |> 
  mutate(date = paste0(month, '-', day, '-01'),
         date = as.Date(date, format = '%Y-%m-%d'))

tble %>%
  filter(gid == 230) %>%
  ggplot(data = ., aes(x = date, y = value)) +
  # geom_line() + 
  geom_smooth(se = TRUE, method = 'loess', span = 0.01) 

plot(rstr[[1]])
points(unique(filter(tble, gid == 230)$x), unique(filter(tble, gid == 230)$y), col = 'red', pch = 16)
