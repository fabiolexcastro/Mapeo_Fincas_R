
# Libraries ---------------------------------------------------------------
require(pacman)
pacman::p_load(tidyverse, readxl, sf, glue, stringi)

g <- gc(reset = T)
rm(list = ls())
options(scipen = 999, warn = -1)

# Paths -------------------------------------------------------------------
path <- './data/input/tbl/Bdatos_MasFoods_Automatizacion_Rst.xlsx'
dshp <- './data/input/shp'
drcl <- './data/output/shp'
dout <- './data/output/maps'
dir.create(dout, recursive = T, showWarnings = F)

# Ranges ------------------------------------------------------------------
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

# Meses -------------------------------------------------------------------
mnth <- c('Enero', 'Febrero', 'Marzo', 'Abril', 'Mayo', 'Junio', 'Julio', 'Agosto', 'Septiembre', 'Octubre', 'Noviembre', 'Diciembre')

# Layout página -----------------------------------------------------------
dpis <- 150
fctr <- 4

lyts <- tribble(
  ~name,         ~ornt, ~mx0, ~mx1, ~my0, ~my1, ~hx0, ~hx1, ~hy0, ~hy1, ~lx0, ~lx1, ~ly0, ~ly1, ~nx,  ~ny,
  'Montana',     'P',   0.48, 0.83, 0.04, 0.96, 0.05, 0.57, 0.56, 0.84, 0.04, 0.45, 0.08, 0.48, 0.93, 0.94,
  'LN_RR12_T_Z', 'L',   0.02, 0.71, 0.10, 0.97, 0.58, 0.96, 0.07, 0.37, 0.74, 0.97, 0.43, 0.84, 0.82, 0.96,
  'Bejucal',     'L',   0.06, 0.88, 0.53, 0.86, 0.47, 0.92, 0.09, 0.38, 0.03, 0.44, 0.05, 0.47, 0.95, 0.95,
  'Jacho',       'L',   0.04, 0.89, 0.08, 0.70, 0.53, 0.91, 0.61, 0.91, 0.03, 0.50, 0.72, 0.97, 0.96, 0.96,
  'Julia0102',   'L',   0.52, 0.95, 0.05, 0.96, 0.05, 0.48, 0.20, 0.50, 0.04, 0.50, 0.55, 0.96, 0.91, 0.96,
  'Konita',      'P',   0.69, 0.88, 0.07, 0.91, 0.10, 0.64, 0.09, 0.33, 0.05, 0.64, 0.38, 0.92, 0.94, 0.94,
  'Mariazita12', 'L',   0.51, 0.94, 0.04, 0.97, 0.04, 0.52, 0.54, 0.95, 0.04, 0.50, 0.05, 0.50, 0.97, 0.93,
  'Martinica1',  'L',   0.34, 0.94, 0.03, 0.86, 0.04, 0.55, 0.48, 0.93, 0.03, 0.33, 0.04, 0.44, 0.93, 0.97
)

# Fincas ------------------------------------------------------------------
lots <- list.files(dshp, pattern = '_[Ll]otes\\.shp$', recursive = T, full.names = T)
frms <- tibble(frcl = list.files(drcl, pattern = '_rcl\\.shp$', full.names = T)) %>%
  mutate(name = str_remove(basename(frcl), '_rcl\\.shp$'),
         lots = lots[match(name, stri_trans_general(stri_trans_nfc(str_remove(basename(lots), '_[Ll]otes\\.shp$')), 'Latin-ASCII'))]) %>%
  inner_join(lyts, by = 'name')
frms

# Falta el layout:
setdiff(str_remove(basename(list.files(drcl, pattern = '_rcl\\.shp$')), '_rcl\\.shp$'), lyts$name)

# Mapas -------------------------------------------------------------------

maps <- map(.x = 1:nrow(frms), .f = function(i){
  
    cat('Farm: ', frms$name[i], '\n')
  
    ## UM with the data and lotes for the labels
    shp <- sf::st_read(frms$frcl[i], quiet = T)
    lte <- sf::st_read(frms$lots[i], quiet = T) %>% sf::st_zm() %>% sf::st_transform(sf::st_crs(shp))
    lbl <- sf::st_point_on_surface(lte)
    nmbr <- ifelse(frms$name[i] == 'LN_RR12_T_Z', 'Alamos', frms$name[i])
    hcd <- shp$Hacienda %>% unique() %>% sort() %>% paste(collapse = ', ')
    hcd <- ifelse(frms$name[i] == 'LN_RR12_T_Z', 'Álamos', hcd)
    print(hcd)
    
    ## Tamaño de la página
    pgwd <- ifelse(frms$ornt[i] == 'P', 34, 44)
    pght <- ifelse(frms$ornt[i] == 'P', 44, 34)
    bbx <- sf::st_bbox(lte)
    mpi <- max((bbx$xmax - bbx$xmin) / ((frms$mx1[i] - frms$mx0[i]) * pgwd), (bbx$ymax - bbx$ymin) / ((frms$my1[i] - frms$my0[i]) * pght)) * 1.02
    
    ## Extension del mapa
    xlm <- mean(c(bbx$xmin, bbx$xmax)) + (c(0, 1) - mean(c(frms$mx0[i], frms$mx1[i]))) * pgwd * mpi
    ylm <- mean(c(bbx$ymin, bbx$ymax)) + (c(0, 1) - mean(c(frms$my0[i], frms$my1[i]))) * pght * mpi
    
    ## Coordenadas de las esquinas
    ullr <- c(xlm[1], ylm[2], xlm[2], ylm[1])
    
    ## Tamaño de las etiquetas
    lsl <- ifelse(nrow(lbl) > 60, 35, 40) / mpi * 25.4
    
    ## Rosa de los vientos
    az <- pght * 0.035
    ax <- frms$nx[i] * pgwd
    ay <- frms$ny[i] * pght - az * 0.6
    
    map(.x = 1:nrow(vars), .f = function(j){
      
      ## Variable
      vrb <- vars$vrbl[j]
      
      ## Título
      fch <- max(shp[[vars$tipo[j]]], na.rm = T)
      ttl <- glue('{vars$ttle[j]} - {mnth[lubridate::month(fch)]} {lubridate::year(fch)}')
      dfl <- glue('{dout}/{nmbr}_{str_remove(vars$tipo[j], "Fecha_")}_{str_sub(mnth[lubridate::month(fch)], 1, 3)}{lubridate::year(fch)}')
      dir.create(dfl, showWarnings = F)
      fle <- glue('{dfl}/{nmbr}_{vars$code[j]}_{str_sub(mnth[lubridate::month(fch)], 1, 3)}{lubridate::year(fch)}.pdf')
      cat('   ', ttl, '\n')
      
      # Categorías
      tbl <- rnge %>% filter(vrbl == vrb, ctgr %in% shp[[paste0(vrb, '_rcl')]])
      shp$ctgr <- factor(shp[[paste0(vrb, '_rcl')]], levels = tbl$ctgr)
      
      ## Leyenda
      lwd <- (frms$lx1[i] - frms$lx0[i]) * pgwd * 72
      lht <- (frms$ly1[i] - frms$ly0[i]) * pght * 72
      nch <- max(nchar(c(tbl$lbel, ttl)))
      lsz <- min(lht / ((2 + nrow(tbl)) * 1.6), lwd / (3 + nch * 0.55), 15 * fctr) * 0.85
      lrw <- lsz * 1.6 / 72
      lxx <- frms$lx0[i] * pgwd + 0.3
      lyy <- mean(c(frms$ly0[i], frms$ly1[i])) * pght + (2 + nrow(tbl)) * lrw / 2
      
      ### Mapa
      gmp <- ggplot() +
        geom_sf(data = shp, aes(fill = ctgr), col = 'black', linewidth = 0.4) +
        geom_sf(data = lte, fill = NA, col = 'grey30', linewidth = 0.25) +
        geom_sf_text(data = lbl, aes(label = Lote), size = lsl + 5) +
        scale_fill_manual(values = set_names(tbl$hexa, tbl$ctgr), drop = T) +
        coord_sf(xlim = xlm, ylim = ylm, expand = F, datum = NA) +
        labs(x = NULL, y = NULL) +
        theme_void() +
        theme(legend.position = 'none',
              plot.margin = margin(0, 0, 0, 0))
      
      ### Histograma
      nbin <- 12
      vls <- shp[[vrb]]
      rng <- range(vls, na.rm = T)
      rng <- rng + c(-0.5, 0.5) * (diff(rng) == 0)
      brks <- seq(rng[1], rng[2], length.out = nbin + 1)
      ymax <- max(hist(vls, breaks = brks, plot = F)$counts)
      mdn <- mean(vls, na.rm = T)
      dsv <- sd(vls, na.rm = T)
      dgts <- ifelse(diff(brks)[1] < 1, 2, ifelse(diff(brks)[1] < 10, 1, 0))
      
      ## Curva de la distribución normal
      nrm <- tibble(vlue = seq(rng[1], rng[2], length.out = 200)) %>%
        mutate(frcy = dnorm(vlue, mean = mdn, sd = dsv),
               frcy = frcy / max(frcy) * ymax)
      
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
      
      ### Página + Layout
      fpn <- str_replace(fle, '\\.pdf$', '.png')
      png(filename = fpn, width = pgwd, height = pght, units = 'in', res = dpis, type = 'cairo')
      grid::grid.newpage()
      grid::grid.rect(gp = grid::gpar(col = NA, fill = 'white'))
      print(gmp, vp = grid::viewport(x = 0, y = 0, width = 1, height = 1, just = c('left', 'bottom')))
      print(ghs, vp = grid::viewport(x = frms$hx0[i], y = frms$hy0[i], width = frms$hx1[i] - frms$hx0[i], height = frms$hy1[i] - frms$hy0[i], just = c('left', 'bottom')))
      
      grid::grid.text(c(ttl, 'Categorías'), x = unit(lxx, 'in'), y = unit(lyy - c(0.5, 1.5) * lrw, 'in'), just = 'left', gp = grid::gpar(fontsize = lsz))
      grid::grid.rect(x = unit(lxx, 'in'), y = unit(lyy - (2.5 + 1:nrow(tbl) - 1) * lrw, 'in'), width = unit(lrw * 1.4, 'in'), height = unit(lrw * 0.75, 'in'), just = 'left', gp = grid::gpar(fill = tbl$hexa, col = 'grey20', lwd = 0.4 * fctr))
      grid::grid.text(tbl$lbel, x = unit(lxx + lrw * 2.2, 'in'), y = unit(lyy - (2.5 + 1:nrow(tbl) - 1) * lrw, 'in'), just = 'left', gp = grid::gpar(fontsize = lsz))
      grid::grid.polygon(x = unit(c(ax - az / 2, ax, ax + az / 2, ax), 'in'), y = unit(c(ay - az, ay - az * 0.6, ay - az, ay), 'in'), gp = grid::gpar(fill = 'black'))
      grid::grid.text('N', x = unit(ax, 'in'), y = unit(ay + az * 0.35, 'in'), gp = grid::gpar(fontface = 'bold', fontsize = az * 72 * 0.5))
      
      grid::grid.rect(width = unit(1, 'npc') - unit(0.8, 'in'), height = unit(1, 'npc') - unit(0.8, 'in'), gp = grid::gpar(col = 'black', lwd = 1.5 * fctr, fill = NA))
      dev.off()
      
      ### PNG a GeoPDF
      sf::gdal_utils(util = 'translate', source = fpn, destination = fle,
                     options = c('-of', 'PDF', '-a_srs', sf::st_crs(shp)$wkt, '-a_ullr', ullr, '-co', glue('DPI={dpis}')))
      file.remove(fpn)
      return(fle)
    
      
  })
  
})



#
