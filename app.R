###############################################################################
### CAISHAU - a standardised interface for DMT Analysis                     ###
###                                                                         ###
### AUTHOR : Eugenie Capdepon                                               ###
###                                                                         ###
### LICENSE: GPL v3                                                         ###
### GPL-3.0-or-later                                                        ###
###############################################################################

# Packages ----

# Loading packages
packages <- c(
  "bslib", "dplyr", "DT", "ggcorrplot", "ggplot2",
  "rintrojs", "readxl", "shiny", "shinyalert", "shinydashboard",
  "shinyjs", "shinyWidgets", "MASS", "fresh", "FSA", "car", "e1071"
)

# Packages not yes installed
installed_packages <- packages %in% rownames(installed.packages())
if (any(installed_packages == FALSE)) {
  install.packages(packages[!installed_packages])
}

# Load packages
invisible(lapply(packages, library, character.only = TRUE))

# App ----

runApp()

