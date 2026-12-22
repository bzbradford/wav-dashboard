#' Data prep for WAV dashboard
#'
#' 1. Move new data from SWIMS queries into /swims
#' 2. Source this script
#'
#' The work is done by the scripts in steps/, which run in order in the same
#' environment and use objects made by earlier steps. To rerun one step, load
#' .RData (saved at the end of the last full run), source functions.R, then source
#' that step and any later ones that depend on it. Each step's header says
#' what it makes.
#'

library(tidyverse)
library(readxl)
library(janitor)
library(lubridate)
library(sf)
library(terra)
library(leaflet)

# load(".RData")
# save.image()

# in case query returns newer stuff we don't want yet
MAX_DATE <- as_date("2026-12-31") # SET THIS

# load functions
source("functions.R")


# STEPS ----

source("steps/1_stations.R")
source("steps/2_fieldwork.R")
source("steps/3_validation.R")
source("steps/4_validation_report.R")
source("steps/5_submitters.R")
source("steps/6_nutrients.R")
source("steps/7_station_export.R")


# SAVE ----
save.image()
