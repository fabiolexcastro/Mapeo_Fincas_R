

# Load libraries ----------------------------------------------------------
require(pacman)
pacman::p_load(tidyverse, readxl, sf, glue, stringi, tidyverse)
library(sf)

g <- gc(reset = T)
rm(list = ls())
options(scipen = 999, warn = -1)

# Paths -------------------------------------------------------------------
path <- './data/input/tbl/Bdatos_MasFoods_Automatizacion_Rst.xlsx'
dshp <- './data/input/shp'
dout <- './data/output/shp'
dir.create(dout, recursive = T, showWarnings = F)

# Ranges ------------------------------------------------------------------

## Sheets to use
shts <- c('Rango_Foliar', 'Rango_Suelo', 'Rango_pH')

rnge <- map_dfr(.x = shts, .f = function(s){
  readxl::read_excel(path, sheet = s, col_types = 'text') %>%
    dplyr::select(ctgr = 1, hexa = 3, 4:last_col()) %>%
    pivot_longer(-c(ctgr, hexa), names_to = 'vrbl', values_to = 'rnge') %>%
    drop_na(ctgr, rnge) %>%
    mutate(vrbl = if(s == 'Rango_pH') paste0(vrbl, '_sue') else vrbl)
}) %>%
  mutate(ctgr = str_squish(ctgr),
         rnge = str_squish(rnge) %>% str_replace('^([<>])\\s*', '\\1 ') %>% str_replace_all('\\s*-\\s*', ' - '),
         lwr = ifelse(str_detect(rnge, '^<'), -Inf, parse_number(rnge))) %>%
  group_by(vrbl) %>%
  mutate(upr = lead(lwr)) %>%
  ungroup()
rnge %>% print(n = 20)

# Fincas ------------------------------------------------------------------
fles <- list.files(dshp, pattern = '_UM\\.shp$', recursive = T, full.names = T)
fles
frms <- tibble(shet = grep('^BD_', readxl::excel_sheets(path), value = T)) %>%
  mutate(name = stri_trans_nfc(str_remove(shet, '^BD_')),
         shpe = fles[match(name, stri_trans_nfc(str_remove(basename(fles), '_UM\\.shp$')))],
         fout = glue('{dout}/{stri_trans_general(name, "Latin-ASCII")}_rcl.shp'))
frms

## Sheets without shapefile (should be empty)
frms %>% filter(is.na(shpe))

# Join and reclassify -----------------------------------------------------
i = 1
rcls <- map(.x = 1:nrow(frms), .f = function(i){
  
  cat('Processing: ', frms$name[i], '\n')
  
  ## Excel table (readxl skips the empty first row)
  tbl <- readxl::read_excel(path, sheet = frms$shet[i]) %>%
    drop_na(UM) %>%
    mutate(Hacienda = str_squish(Hacienda),
           UM = str_squish(as.character(UM)),
           Fecha_Fol = as.Date(Fecha_Fol),
           Fecha_Sue = as.Date(Fecha_Sue))
  tbl
  
  ## Shapefile UM + join by UM
  shp <- sf::st_read(frms$shpe[i], quiet = T) %>%
    sf::st_zm() %>%
    mutate(UM = str_squish(as.character(UM))) %>%
    dplyr::select(Lote, UM) %>%
    left_join(tbl, by = 'UM')
  shp
  
  ## Checks: polygons without data, Excel rows without polygon
  mss <- shp$UM[is.na(shp$Hacienda)]
  if(length(mss) > 0){cat('UM in the shapefile without data in the Excel: ', paste(mss, collapse = ', '), '\n')}
  nsh <- setdiff(tbl$UM, shp$UM)
  if(length(nsh) > 0){cat('UM in the Excel without polygon: ', paste(nsh, collapse = ', '), '\n')}
  
  ## Reclassify: findInterval gives the position of the class for each value
  vrs <- intersect(names(tbl), unique(rnge$vrbl))
  vrs  
  rcl <- map(.x = vrs, .f = function(v){
    tb <- rnge %>% filter(vrbl == v)
    tb$ctgr[findInterval(shp[[v]], tb$lwr)]
  }) %>%
    set_names(paste0(vrs, '_rcl')) %>%
    as_tibble()
  cat('Variables reclasificadas: ', length(vrs), '\n')
  
  shp <- shp %>%
    bind_cols(rcl) %>%
    sf::st_as_sf() %>%
    dplyr::select(Hacienda, Lote, UM, Fecha_Fol, Fecha_Sue, all_of(as.vector(rbind(vrs, paste0(vrs, '_rcl')))))
  
  ## Write
  sf::st_write(shp, frms$fout[i], append = F, quiet = T, layer_options = 'ENCODING=UTF-8')
  cat('Done!\n')
  return(shp)
  
  
}) %>%
  set_names(frms$name)

##


# Check -------------------------------------------------------------------

## Valores sin categoria (debe de ser vacío)
map_dfr(.x = rcls, .f = sf::st_drop_geometry, .id = 'name') %>%
  dplyr::select(name, UM, ends_with('_rcl')) %>%
  pivot_longer(-c(name, UM), names_to = 'vrbl', values_to = 'ctgr') %>%
  filter(is.na(ctgr))

## Categorias por variable (todas las fincas)
ctgr <- map_dfr(.x = rcls, .f = sf::st_drop_geometry, .id = 'name') %>%
  dplyr::select(ends_with('_rcl')) %>%
  pivot_longer(everything(), names_to = 'vrbl', values_to = 'ctgr') %>%
  count(vrbl, ctgr) %>%
  print(n = Inf)
