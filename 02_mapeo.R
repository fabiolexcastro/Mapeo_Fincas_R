
# Libraries ---------------------------------------------------------------
require(pacman)
pacman::p_load(tidyverse, readxl, sf, glue, stringi, patchwork)

g <- gc(reset = T)
rm(list = ls())
options(scipen = 999, warn = -1)

# Rutas -------------------------------------------------------------------
path <- './data/input/tbl/Bdatos_MasFoods_Automatizacion_Rst.xlsx'
dshp <- './data/input/shp'

drcl <- './data/output/shp'
dout <- './data/output/maps'
dir.create(dout, recursive = T, showWarnings = F)

# Rangos ------------------------------------------------------------------
shts <- c('Rango_Foliar', 'Rango_Suelo', 'Rango_pH')
shts

rnge <- map_dfr(.x = shts, .f = function(s){
  readxl::read_excel(path, sheet = s, col_types = 'text') %>%
    dplyr::select(ctgr = 1, hexa = 3, 4:last_col()) %>%
    pivot_longer(-c(ctgr, hexa), names_to = 'vrbl', values_to = 'rnge') %>%
    drop_na(ctgr, rnge) %>%
    mutate(vrbl = if(s == 'Rango_pH') paste0(vrbl, '_sue') else vrbl)
}) %>%
  mutate(ctgr = str_squish(ctgr),
         rnge = str_squish(rnge) %>% str_replace('^([<>])\\s*', '\\1 ') %>% str_replace_all('\\s*-\\s*', ' - '),
         hexa = paste0('#', str_remove(str_squish(hexa), '^#')),
         lbel = glue('{rnge} ({ctgr})'))
