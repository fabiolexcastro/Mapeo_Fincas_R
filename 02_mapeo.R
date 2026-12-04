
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

## Parametros
pgwd <- 11
pght <- 8.5
mpx0 <- 3.7
mpx1 <- 10.8
mpy0 <- 0.3
mpy1 <- 7.9

mpi <- max((bbx$xmax - bbx$xmin) * 1.08 / (mpx1 - mpx0), (bbx$ymax - bbx$ymin) * 1.08 / (mpy1 - mpy0))
xlm <- mean(c(bbx$xmin, bbx$xmax)) + c(-1, 1) * mpi * (mpx1 - mpx0) / 2
ylm <- mean(c(bbx$ymin, bbx$ymax)) + c(-1, 1) * mpi * (mpy1 - mpy0) / 2

## Coordinates
ullr <- c(xlm[1] - mpx0 * mpi, ylm[2] + (pght - mpy1) * mpi, xlm[1] + (pgwd - mpx0) * mpi, ylm[2] - mpy1 * mpi)

## North arrow: arriba a la derecha
az <- diff(ylm) * 0.04
ax <- xlm[2] - az * 1.2
ay <- ylm[2] - az * 1.6

vrb <- vars$vrbl[j]

## Titulo
fch <- max(shp[[vars$tipo[j]]], na.rm = T)
ttl <- glue('{vars$ttle[j]} - {mnth[lubridate::month(fch)]} {lubridate::year(fch)}')
dfl <- glue('{dout}/{frms$name[i]}_{str_remove(vars$tipo[j], "Fecha_")}_{str_sub(mnth[lubridate::month(fch)], 1, 3)}{lubridate::year(fch)}')
dir.create(dfl, showWarnings = F)

##
fle <- glue('{dfl}/{frms$name[i]}_{vars$code[j]}_{str_sub(mnth[lubridate::month(fch)], 1, 3)}{lubridate::year(fch)}.pdf')
fle
cat('   ', ttl, '\n')

## Categorías
tbl <- rnge %>% filter(vrbl == vrb, ctgr %in% shp[[paste0(vrb, '_rcl')]])
tbl
shp$ctgr <- factor(shp[[paste0(vrb, '_rcl')]], levels = tbl$ctgr)
shp$ctgr

## Map
gmap <- ggplot() +
  geom_sf(data = shp, aes(fill = ctgr), col = 'black', linewidth = 0.3) +
  geom_sf(data = lte, fill = NA, col = 'grey30', linewidth = 0.2) +
  geom_sf_text(data = lbl, aes(label = Lote), size = ifelse(nrow(lbl) > 60, 1.5, 2.4), fontface = 'bold') +
  annotate('polygon', x = c(ax - az / 2, ax, ax + az / 2, ax), y = c(ay - az, ay - az * 0.6, ay - az, ay), fill = 'black') +
  annotate('text', x = ax, y = ay + az * 0.45, label = 'N', size = 5, fontface = 'bold') +
  scale_fill_manual(values = set_names(tbl$hexa, tbl$ctgr), labels = set_names(tbl$lbel, tbl$ctgr), drop = T, name = glue('{ttl}\nCategorías')) +
  coord_sf(xlim = xlm, ylim = ylm, expand = F, datum = NA) +
  labs(x = NULL, y = NULL) +
  theme_void() +
  theme(legend.title = element_text(face = 'bold', size = 12),
        legend.text = element_text(size = 11),
        legend.key.width = unit(1.1, 'cm'),
        legend.key.height = unit(0.55, 'cm'),
        plot.margin = margin(0, 0, 0, 0))
gmap
 
## Histograms
vls <- shp[[vrb]]
bwd <- diff(range(vls, na.rm = T)) / 10
vls

bwd <- ifelse(bwd == 0, 1, bwd)
mdn <- mean(vls, na.rm = T)
mdn

## Desviación estándar
dsv <- sd(vls, na.rm = T)
nrm <- tibble(vlue = seq(min(vls, na.rm = T) - bwd, max(vls, na.rm = T) + bwd, length.out = 200)) %>%
  mutate(frcy = dnorm(vlue, mean = mdn, sd = dsv) * sum(!is.na(vls)) * bwd)

## Histograma 
nbin <- 12
vls <- shp[[vrb]]
rng <- range(vls, na.rm = T)
rng <- rng + c(-0.5, 0.5) * (diff(rng) == 0)
brks <- seq(rng[1], rng[2], length.out = nbin + 1)
brks
ymax <- max(hist(vls, breaks = brks, plot = F)$counts)
mdn <- mean(vls, na.rm = T)
dsv <- sd(vls, na.rm = T)
dgts <- ifelse(diff(brks)[1] < 1, 2, ifelse(diff(brks)[1] < 10, 1, 0))

## Curva normal
nrm <- tibble(vlue = seq(rng[1], rng[2], length.out = 200)) %>%
  mutate(frcy = dnorm(vlue, mean = mdn, sd = dsv),
         frcy = frcy / max(frcy) * ymax)
fctr <- 4

ghs <- ggplot(data = tibble(vlue = vls), aes(x = vlue)) +
  geom_histogram(breaks = brks, fill = '#BDDCEB', col = '#9CC4DA', linewidth = 0.3 * fctr, na.rm = T) +
  geom_line(data = nrm, aes(x = vlue, y = frcy, colour = 'Distribución normal'), linewidth = 0.4 * fctr, key_glyph = 'path', na.rm = T) +
  geom_vline(data = tibble(vlue = mdn), aes(xintercept = vlue, colour = glue('Media: {round(mdn, 5)}')), linewidth = 0.4 * fctr, key_glyph = 'path') +
  scale_colour_manual(values = set_names(c('#4A78B5', 'grey40'), c(glue('Media: {round(mdn, 5)}'), 'Distribución normal')), breaks = c(glue('Media: {round(mdn, 5)}'), 'Distribución normal'), name = NULL) +
  scale_x_continuous(breaks = brks, labels = format(round(brks, dgts), nsmall = dgts)) +
  scale_y_continuous(breaks = unique(floor(pretty(c(0, ymax))))) +
  coord_cartesian(xlim = rng, ylim = c(0, ymax * 1.03), expand = F) +
  labs(x = vars$ttle[j], y = 'Count', title = glue('Distribución de {vars$ttle[j]}')) +
  theme_minimal(base_size = 10 * fctr) +
  theme(plot.title = element_text(hjust = 0.5),
        legend.position = 'bottom',
        legend.key.width = unit(12 * fctr, 'pt'),
        legend.text = element_text(colour = 'grey30'),
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_line(colour = 'grey85', linewidth = 0.3 * fctr),
        axis.line.x = element_line(colour = 'grey40', linewidth = 0.3 * fctr),
        plot.background = element_rect(fill = 'white', colour = NA),
        plot.margin = margin(10, 20, 10, 10) * fctr)
ghs

## Layout
lgd <- gtable::gtable_filter(ggplotGrob(gmap), 'guide-box')
fpn <- str_replace(fle, '\\.pdf$', '.png')
png(filename = fpn, width = pgwd, height = pght, units = 'in', res = 300, type = 'cairo')
grid::grid.newpage()
grid::grid.rect(gp = grid::gpar(col = 'grey20', lwd = 2, fill = 'white'))
grid::grid.text(hcd, x = unit(pgwd / 2, 'in'), y = unit(pght - 0.3, 'in'), gp = grid::gpar(fontface = 'bold', fontsize = 16))
print(ghs, vp = grid::viewport(x = unit(0.2, 'in'), y = unit(4.3, 'in'), width = unit(3.4, 'in'), height = unit(3.6, 'in'), just = c('left', 'bottom')))
grid::pushViewport(grid::viewport(x = unit(0.2, 'in'), y = unit(0.6, 'in'), width = unit(3.4, 'in'), height = unit(3.4, 'in'), just = c('left', 'bottom')))
grid::grid.draw(lgd)
grid::popViewport()
print(gmap + theme(legend.position = 'none'), vp = grid::viewport(x = unit(mpx0, 'in'), y = unit(mpy0, 'in'), width = unit(mpx1 - mpx0, 'in'), height = unit(mpy1 - mpy0, 'in'), just = c('left', 'bottom')))
dev.off()

## Png to geoPDF
sf::gdal_utils(util = 'translate', source = fpn, destination = fle,
               options = c('-of', 'PDF', '-a_srs', sf::st_crs(shp)$wkt, '-a_ullr', ullr, '-co', 'DPI=300'))

# file.remove('G:/Mi unidad/Class/2026/07 Carlos Garcia/workspace_R/Mapeo_Fincas_R/.git/index.lock')

