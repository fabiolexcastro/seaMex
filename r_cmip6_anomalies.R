
# Load libraries ----------------------------------------------------------
require(pacman)
pacman::p_load(reticulate, terra, tidyverse, glue, fs)

g <- gc(reset = T)
rm(list = ls())
options(scipen = 999, warn = -1)

# Python ------------------------------------------------------------------

Sys.setenv(RETICULATE_PYTHON = 'managed', UV_PYTHON_PREFERENCE = 'only-managed')   
reticulate::py_require('intake-esgf')
esgf <- reticulate::import('intake_esgf')
