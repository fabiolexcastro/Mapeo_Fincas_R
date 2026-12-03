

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


###################

## Table: number of UM per variable and category (all the farms)
smmr <- map_dfr(.x = rcls, .f = sf::st_drop_geometry, .id = 'name') %>%
  dplyr::select(ends_with('_rcl')) %>%
  pivot_longer(everything(), names_to = 'vrbl', values_to = 'ctgr') %>%
  count(vrbl, ctgr) %>%
  mutate(vrbl = str_remove(vrbl, '_rcl')) %>%
  group_by(vrbl) %>%
  mutate(prcn = n / sum(n) * 100) %>%
  ungroup() %>%
  mutate(tipo = ifelse(str_detect(vrbl, '_sue$'), 'Suelo', 'Foliar'),
         vrbl = factor(vrbl, levels = rev(unique(rnge$vrbl))))

## Colors of the Excel (same category = same color in foliar and soil)
clrs <- rnge %>%
  distinct(ctgr, hexa) %>%
  mutate(hexa = paste0('#', str_remove(str_squish(hexa), '^#')))
smmr <- smmr %>% mutate(ctgr = factor(ctgr, levels = clrs$ctgr))

## Stacked bars (100 %): from Muy Bajo (left) to Muy Alto (right)
gcnt <- ggplot(data = smmr, aes(x = prcn, y = vrbl, fill = ctgr)) +
  geom_col(position = position_stack(reverse = T), col = 'white', linewidth = 0.3) +
  geom_text(aes(label = ifelse(prcn >= 5, n, '')), position = position_stack(vjust = 0.5, reverse = T), size = 3) +
  scale_fill_manual(values = set_names(clrs$hexa, clrs$ctgr), drop = T) +
  scale_x_continuous(labels = function(x) paste0(x, ' %'), expand = c(0, 0)) +
  facet_wrap(~tipo, scales = 'free_y') +
  labs(x = 'Porcentaje de UM', y = NULL, fill = 'Categoría',
       title = 'Categorías por variable - todas las fincas',
       subtitle = 'Los números son la cantidad de UM') +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = 'bold'),
        panel.grid = element_blank(),
        strip.text = element_text(face = 'bold', size = 12),
        legend.position = 'bottom') +
  guides(fill = guide_legend(nrow = 2))
gcnt

ggsave(plot = gcnt, filename = './data/output/graph_categories.png', units = 'in', width = 11, height = 7, dpi = 300)


