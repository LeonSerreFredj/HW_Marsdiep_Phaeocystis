# Name              : Run_all_scripts
# Type              : Macro
# Input             : None
# Output            : Figures
# Goal              : Macro to run every scripts and produce the figures
# Author            : Leon Serre-Fredj
# R version         : 4.4.1
# Last modification : 01/04/2026
#______________________________________________________________________________________________

# Set in Script folder 
setwd('Script')

# Load all needed library, if they are not present they will be installed 
source('Library.R')

# load the common function 
source('Common_function.R')

# load needed data 
source('Data_load.R')


# Figures ----
setwd(here('Script'))

# Figure 1 : Long term GAM model of total Pglobosa
source('Figure_1.R')

# Figure 2 : Morphotype ratio time series
source('Figure_2.R')

# Figure 4 : Phenological change of bloom
source('Figure_4.R')

# Figure 5 : Environmental relationship to Pglobosa
source('Figure_5.R')


# Tables ----

# Table Univariate GAM 
source("Univariate_GAM.R")

# Table multi parameter GAM 
source("Multiparameter_GAM.R")


