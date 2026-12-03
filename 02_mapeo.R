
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

# Variables ---------------------------------------------------------------
vars <- tribble(
  ~vrbl,    ~ttle,                    ~code,   ~tipo,
  'N',      'N (%) foliar',           'Nfol',  'Fecha_Fol',
  'P',      'P (%) foliar',           'Pfol',  'Fecha_Fol',
  'K',      'K (%) foliar',           'Kfol',  'Fecha_Fol',
  'Ca',     'Ca (%) foliar',          'Cafol', 'Fecha_Fol',
  'Mg',     'Mg (%) foliar',          'Mgfol', 'Fecha_Fol',
  'S',      'S (%) foliar',           'Sfol',  'Fecha_Fol',
  'Zn',     'Zn (ppm) foliar',        'Znfol', 'Fecha_Fol',
  'Cu',     'Cu (ppm) foliar',        'Cufol', 'Fecha_Fol',
  'Fe',     'Fe (ppm) foliar',        'Fefol', 'Fecha_Fol',
  'Mn',     'Mn (ppm) foliar',        'Mnfol', 'Fecha_Fol',
  'B',      'B (ppm) foliar',         'Bfol',  'Fecha_Fol',
  'pH_sue', 'pH suelo',               'pHsue', 'Fecha_Sue',
  'K_sue',  'K (meq/100g ss) suelo',  'Ksue',  'Fecha_Sue',
  'Ca_sue', 'Ca (meq/100g ss) suelo', 'Casue', 'Fecha_Sue',
  'Mg_sue', 'Mg (meq/100g ss) suelo', 'Mgsue', 'Fecha_Sue',
  'P_sue',  'P (ppm) suelo',          'Psue',  'Fecha_Sue',
  'S_sue',  'S (ppm) suelo',          'Ssue',  'Fecha_Sue',
  'Zn_sue', 'Zn (ppm) suelo',         'Znsue', 'Fecha_Sue',
  'Cu_sue', 'Cu (ppm) suelo',         'Cusue', 'Fecha_Sue',
  'Fe_sue', 'Fe (ppm) suelo',         'Fesue', 'Fecha_Sue',
  'Mn_sue', 'Mn (ppm) suelo',         'Mnsue', 'Fecha_Sue',
  'B_sue',  'B (ppm) suelo',          'Bsue',  'Fecha_Sue',
  'MO_sue', 'Materia Orgánica (%)',   'MO',    'Fecha_Sue'
)

var <- vars %>% filter(vrbl == 'N')
var

# Meses -------------------------------------------------------------------
mnth <- c('Enero', 'Febrero', 'Marzo', 'Abril', 'Mayo', 'Junio', 'Julio', 'Agosto', 'Septiembre', 'Octubre', 'Noviembre', 'Diciembre')


# Fincas ------------------------------------------------------------------
lots <- list.files(dshp, pattern = '_[Ll]otes\\.shp$', recursive = T, full.names = T)
lots

frms <- tibble(frcl = list.files(drcl, pattern = '_rcl\\.shp$', full.names = T)) %>%
  mutate(name = str_remove(basename(frcl), '_rcl\\.shp$'),
         lots = lots[match(name, stri_trans_general(stri_trans_nfc(str_remove(basename(lots), '_[Ll]otes\\.shp$')), 'Latin-ASCII'))])
frms


## Prueba con un solo mapita -----------------------------------------------
i = 1
j = 1

cat('Farm: ', frms$name[i], '\n')

## UM with the data and lotes for the labels
shp <- sf::st_read(frms$frcl[i], quiet = T)
plot(st_geometry(shp))
lte <- sf::st_read(frms$lots[i], quiet = T) %>% sf::st_zm() %>% sf::st_transform(sf::st_crs(shp))
plot(st_geometry(lte))
lbl <- sf::st_point_on_surface(lte)
lbl
hcd <- shp$Hacienda %>% unique() %>% sort() %>% paste(collapse = ', ')
hcd <- ifelse(frms$name[i] == 'LN_RR12_T_Z', 'Álamos', hcd)

## Norte, localización
bbx <- st_bbox(lte)
wdt <- bbx$xmax - bbx$xmin
hgt <- bbx$ymax - bbx$ymin
ax <- bbx$xmax + wdt * 0.04
ay <- bbx$ymax - hgt * 0.08
az <- diff(ylm) * 0.04

mpi <- max((bbx$xmax - bbx$xmin) * 1.08 / (mpx1 - mpx0), (bbx$ymax - bbx$ymin) * 1.08 / (mpy1 - mpy0))

## Solo una variable
vrb <- vars$vrbl[j]
vrb

## Título
fch <- max(shp[[vars$tipo[j]]], na.rm = T)
fch
ttl <- glue('{vars$ttle[j]} - {mnth[lubridate::month(fch)]} {lubridate::year(fch)}')

dfl <- glue('{dout}/{frms$name[i]}_{str_remove(vars$tipo[j], "Fecha_")}_{str_sub(mnth[lubridate::month(fch)], 1, 3)}{lubridate::year(fch)}')
dfl
fle <- glue('{dfl}/{frms$name[i]}_{vars$code[j]}_{str_sub(mnth[lubridate::month(fch)], 1, 3)}{lubridate::year(fch)}.pdf')
fle
cat('   ', ttl, '\n')

## Only the categories present in the farm, from Muy Bajo to Muy Alto
tbl <- rnge %>% filter(vrbl == vrb, ctgr %in% shp[[paste0(vrb, '_rcl')]])
shp$ctgr <- factor(shp[[paste0(vrb, '_rcl')]], levels = tbl$ctgr)
shp$ctgr

ggplot() +
  geom_sf(data = shp, aes(fill = ctgr), col = 'black', linewidth = 0.3) +
  geom_sf(data = lte, fill = NA, col = 'grey30', linewidth = 0.2) +
  geom_sf_text(data = lbl, aes(label = Lote), size = ifelse(nrow(lbl) > 60, 1.5, 2.4), fontface = 'bold') +
  annotate('polygon', x = c(ax - az / 2, ax, ax + az / 2, ax), y = c(ay - az, ay - az * 0.6, ay - az, ay), fill = 'black') 
