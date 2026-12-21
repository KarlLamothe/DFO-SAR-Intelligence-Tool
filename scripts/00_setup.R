################################################################################
# 00_setup.R
#
# PURPOSE
#   Shared setup for every pipeline script: installs and loads packages,
#   reads the SAR Registry credentials, and loads the helper functions.
#   Every numbered script starts with source("scripts/00_setup.R").
#
# NEEDS (environment variables)
#   SAR_API_KEY, SAR_ENDPOINT, SAR_DOCUMENT_ENDPOINT
#   Locally: set them in ~/.Renviron. On GitHub Actions: repository secrets.
#   The script stops immediately if any are missing, so a bad run fails early.
#
# NOTE
#   Scripts that don't call the SAR API (03, 04) still need these set, because
#   this file checks them on every load.
################################################################################
# Packages the pipeline uses (installed automatically if missing)
list.of.packages <- c("tidyverse","rvest","xml2","httr","DBI","RSQLite","readr",
                      "janitor","lubridate","stringr","glue","jsonlite","DT","shiny",
                      "httr2","purrr","dplyr","htmltools","tidyr")

# Identify packages in the list that are not on the computer
new.packages <- list.of.packages[!(list.of.packages %in% installed.packages()[,"Package"])]

# Install packages in "new.packages"
if(length(new.packages)) install.packages(new.packages); rm(list.of.packages); rm(new.packages)

suppressPackageStartupMessages({
  library(tidyverse)      
  library(rvest)  
  library(xml2)      
  library(httr)   
  library(DBI)    
  library(RSQLite)  
  library(janitor)      
  library(lubridate)
  library(shiny)  
  library(stringr) 
  library(glue) 
  library(jsonlite)  
  library(readr)  
  library(DT)  
  library(purrr)
  library(dplyr)
  library(htmltools)
  library(tidyr)
})

options(scipen=999) # Remove scientific notation

# SAR Registry credentials come from environment variables, never from the code
api_key           <- trimws(Sys.getenv("SAR_API_KEY"))
endpoint          <- trimws(Sys.getenv("SAR_ENDPOINT"))
document_endpoint <- trimws(Sys.getenv("SAR_DOCUMENT_ENDPOINT"))

# Fail early with a readable message if a secret is missing or malformed
stopifnot(
  "SAR_API_KEY is not set"           = nzchar(api_key),
  "SAR_ENDPOINT is not a valid URL"  = grepl("^https://", endpoint),
  "SAR_DOCUMENT_ENDPOINT is not a valid URL" = grepl("^https://", document_endpoint))

# Load shared helpers (HTTP wrappers, parsers, alias matching)
source("scripts/00_helpers.R")
