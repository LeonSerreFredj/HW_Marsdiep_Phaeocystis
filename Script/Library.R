# Name              : Library
# Type              : Macro
# Input             : None
# Output            : None
# Goal              : Will load and install all needed libraries
# Author            : Leon Serre-Fredj
# R version         : 4.4.1
# Last modification : 01/04/2026
#______________________________________________________________________________________________



# String with all packages names
All_needed_packages <- c('ggplot2','ggpubr','mgcv','gratia','dplyr',
                         'lubridate','FSA','viridis','here','stringr',
                         'itsadug')

# Install all needed package that are not already present
install.packages(setdiff(All_needed_packages, # list of package needed
                         rownames(installed.packages()))) # package already installed

# load all package
lapply(All_needed_packages, require, character.only = TRUE)

# check library loaded
if(unique(All_needed_packages %in% .packages())){
  print('All packages have been succesfully loaded')}

