
# Libraries ---------------------------------------------------------------
require(pacman)
pacman::p_load(tidyverse, readxl, sf, glue, stringi, patchwork)

g <- gc(reset = T)
rm(list = ls())
options(scipen = 999, warn = -1)

# Rutas -------------------------------------------------------------------
path <- './data/input/tbl/Bdatos_MasFoods_Automatizacion_Rst.xlsx'
dshp <- './data/input/shp'
