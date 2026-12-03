library(shiny)
library(shinydashboard)
library(ggplot2)
library(dplyr)
library(reactable)
library(plotly)
library(survival)
library(tidyr)

# 1. Load data preparation function
source("R/data_preparation.R")

# 2. Read and prepare dataset
raw_dig <- read.csv("data/DIG.csv")
cleaned_dig <- prepare_dig_data(raw_dig)

# 3.Load styles
source("R/style.R")

# 4. Load modules
source("R/about.R")
source("R/overview.R")
source("R/patients_profile.R")
source("R/outcomes.R")
source("R/survival.R")

# 4. Load main UI and server
ui <- source("dashboard_ui.R", local = TRUE)$value
server <- source("dashboard_server.R", local = TRUE)$value

# 5. Run Shiny app
shinyApp(ui, server)
