# Name              : Data_load
# Type              : Macro
# Input             : None
# Output            : processed data
# Goal              : Will load dataset in Data folder  for the study
# Author            : Leon Serre-Fredj
# R version         : 4.4.1
# Last modification : 01/04/2026
#______________________________________________________________________________________________


setwd(here::here('Data'))

# List all the set to bulk load them.
Rdata_files_path <- list.files(pattern = '.RData',recursive = T)
sapply(Rdata_files_path,load,.GlobalEnv)
