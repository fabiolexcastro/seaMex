
# Load libraries ----------------------------------------------------------
require(pacman)
pacman::p_load(reticulate, terra, tidyverse, glue, fs)

g <- gc(reset = T)
rm(list = ls())
options(scipen = 999, warn = -1)