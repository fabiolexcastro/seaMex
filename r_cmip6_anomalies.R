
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

esgf$conf$set(indices = reticulate::dict('discovery.east.esgf.io' = F, 'discovery.west.esgf.io' = F,
                                         'esgf.ceda.ac.uk' = T, 'esgf-data.dkrz.de' = T),
              local_cache = list('./esgf_cache'))
