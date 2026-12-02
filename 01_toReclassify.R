


# Load libraries ----------------------------------------------------------
require(pacman)
pacman::p_load(tidyverse, readxl, sf, glue, stringi, tidyverse)

g <- gc(reset = T)
rm(list = ls())
options(scipen = 999, warn = -1)

