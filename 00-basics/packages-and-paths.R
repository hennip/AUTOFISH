
################################################################################
# IMPORTANT!!!
################################################################################
# First define your computer name. This enables saving personal path definitions
# without needing to change the code each time. This also helps in avoidin
# unnecessary conflict solving in git.

# DURING FIRST USAGE OF THE SCRIPTS ON NEW COMPUTER, DO THIS:
#=============================================================
# 1. CREATE A NEW SCRIPT IN WHICH YOU DEFINE YOUR COMPUTER NAME 
# eg. (but remove #)
#computer_name<-"hp_laptop"
# 2. SAVE THIS NEW SCRIPT ONE FOLDER ABOVE YOUR REPO FOLDER WITH NAME
# computer_name.R
# 3. DEFINE YOUR COMPUTER SPECIFIC SETTINGS (pathA, pathB etc.) BELOW (IN THIS FILE) AND SAVE
# 4. YOU CAN NOW RUN packages-and-paths.R (THIS FILE) AND THE REST OF FILES 
# SHOULD FOLLOW YOUR CORRECT SETTINGS


source("../computer_name.R")

suppressPackageStartupMessages({
  library(readxl)
  library(writexl)
  library(tidyverse)
  library(forcats)
  library(readr)
  library(stringr)
  library(dplyr)
  library(purrr)
  library(tidyr)
  library(tibble)
  #library(rjags)
  library(runjags)
  library(coda)
  library(mapplots)
  
})
# Suppress messages (usually those are just annoying)
options(rlib_message_verbosity = "quiet")

if(computer_name=="hp_laptop"){
  
  pathA_GRAHS<-"../../01-Projects/AUTOFISH/dat/GRAHS/Acoustic/"
  pathB_GRAHS<-"../../01-Projects/AUTOFISH/dat/GRAHS/Biotic/"
  
  path_output_GRAHS<-"../../01-Projects/AUTOFISH/out/GRAHS/"  
  path_output_BIAS<-"../../01-Projects/AUTOFISH/out/BIAS/"  
  path_output<-path_output_GRAHS
  
  #pathA<-pathB<-path_BIAS<-"../../01-Projects/AUTOFISH/dat/BIAS/"
  pathA<-pathA_GRAHS
  pathB<-pathB_GRAHS
  
  }
if(computer_name=="es_laptop"){
  pathA<-pathB<-path_BIAS<-"../../ICES Acoustic database/BIAS/"
  path_output<-"../../R projects/out/"  
}

if(computer_name=="hp_kala1"){
  pathA_GRAHS<-"../../dat/AUTOFISH/GRAHS/Acoustic/"
  pathB_GRAHS<-"../../dat/AUTOFISH/GRAHS/Biotic/"
  path_output_GRAHS<-path_output<-"../out/"
}


