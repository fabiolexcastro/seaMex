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
