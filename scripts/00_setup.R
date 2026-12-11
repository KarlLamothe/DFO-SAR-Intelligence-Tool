# List of packages being used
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

# Obtain an API key from the source website or API provider
api_key           <- trimws(Sys.getenv("SAR_API_KEY"))
endpoint          <- trimws(Sys.getenv("SAR_ENDPOINT"))
document_endpoint <- trimws(Sys.getenv("SAR_DOCUMENT_ENDPOINT"))

stopifnot(
  "SAR_API_KEY is not set"           = nzchar(api_key),
  "SAR_ENDPOINT is not a valid URL"  = grepl("^https://", endpoint),
  "SAR_DOCUMENT_ENDPOINT is not a valid URL" = grepl("^https://", document_endpoint))



source("scripts/00_helpers.R")
