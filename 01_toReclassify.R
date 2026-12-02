

# Load libraries ----------------------------------------------------------
require(pacman)
pacman::p_load(tidyverse, readxl, sf, glue, stringi, tidyverse)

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

