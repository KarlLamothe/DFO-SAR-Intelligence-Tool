# List of packages being used
list.of.packages <- c("tidyverse","rvest","xml2","httr","DBI","RSQLite","readr",
                      "janitor","lubridate","stringr","glue","jsonlite","DT","shiny",
                      "httr2","jsonlite","purrr","dplyr","htmltools","tidyr","httr2")

# Identify packages in the list that are not on the computer
new.packages <- list.of.packages[!(list.of.packages %in% installed.packages()[,"Package"])]

# Install packages in "new.packages"
if(length(new.packages)) install.packages(new.packages); rm(list.of.packages); rm(new.packages)

# packages
library(tidyverse)      
library(rvest)  
library(xml2)      
library(httr)   
library(httr2)   
library(DBI)    
library(RSQLite)  
library(janitor)      
library(lubridate) 
library(stringr) 
library(glue)  
library(jsonlite)  
library(DT)  
library(shiny)  
library(readr)  
library(jsonlite)  
library(purrr)
library(dplyr)
library(htmltools)
library(tidyr)
library(httr2)

suppressPackageStartupMessages({
  library(tidyverse)      
  library(rvest)  
  library(xml2)      
  library(httr)   
  library(httr2) 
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
  library(jsonlite)  
  library(purrr)
  library(dplyr)
  library(htmltools)
  library(tidyr)
  library(httr2)
})

options(scipen=999) # Remove scientific notation

# Obtain an API key from the source website or API provider
api_key <- Sys.getenv("SAR_API_KEY")
endpoint <- Sys.getenv("SAR_ENDPOINT")
document_endpoint <- Sys.getenv("SAR_DOCUMENT_ENDPOINT")

source("scripts/00_helpers.R")
