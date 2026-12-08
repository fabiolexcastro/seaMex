

install.packages(c('pacman', 'reticulate', 'terra', 'tidyverse', 'glue', 'fs'))
packageVersion('reticulate')   # >= 1.41

library(reticulate)
library(tidyverse)
library(glue)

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

srch.cmip <- function(vari, expr = c('historical', 'ssp370')){
  
  ## To start
  cat('To search: ', vari, '\n')
  ctl <- esgf$ESGFCatalog()
  
  ## Busqueda
  rsl <- tryCatch({
    ctl$search(project = 'CMIP6', experiment_id = expr, table_id = 'Omon', variable_id = vari, quiet = T)
    col <- c('source_id', 'experiment_id', 'member_id', 'variable_id', 'grid_label')
    dfr <- reticulate::py_get_attr(ctl, 'df')$to_dict('list')
    map(col, ~ as.character(unlist(dfr[[.x]]))) %>% setNames(col) %>% as_tibble()
  }, error = function(e){
    cat('No results or error: ', conditionMessage(e), '\n')
    tibble()
  })
  
  ## Finish
  cat('Datasets found: ', nrow(rsl), '\n')
  return(rsl)
  
}

# Aplicar la función ------------------------------------------------------
srch <- map_dfr(vars, srch.cmip, expr = expr)
stopifnot('Ninguna búsqueda devolvió resultados: revisa la conexión o los nombres' = nrow(srch) > 0)

## Por modelo y variable
avlb <- srch %>%
  distinct(source_id, variable_id, member_id, grid_label, experiment_id) %>%
  group_by(source_id, variable_id, member_id, grid_label) %>%
  filter(all(expr %in% experiment_id)) %>%
  ungroup() %>%
  distinct(source_id, variable_id, member_id, grid_label) %>%
  mutate(rnum = str_extract(member_id, '(?<=^r)\\d+') %>% as.numeric(),
         fnum = str_extract(member_id, '(?<=f)\\d+$') %>% as.numeric()) %>%
  arrange(source_id, variable_id, rnum, fnum, desc(grid_label == 'gr')) %>%
  group_by(source_id, variable_id) %>%
  slice(1) %>%
  ungroup()

## Tabla modelo por variable
tble <- avlb %>%
  mutate(vlue = as.character(glue('{member_id} ({grid_label})'))) %>%
  dplyr::select(source_id, variable_id, vlue) %>%
  pivot_wider(names_from = variable_id, values_from = vlue) %>%
  dplyr::select(source_id, any_of(vars)) %>%
  mutate(nvar = rowSums(!is.na(across(any_of(vars))))) %>%
  arrange(desc(nvar), source_id)

print(tble, n = Inf, width = Inf)

## To write the table
library(fs)
dir_create('./tbl')
write_csv(tble, './tbl/cmip6_omon_ssp370_availability.csv')