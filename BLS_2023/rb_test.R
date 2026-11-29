library(shiny)
library(leaflet)
library(dplyr)
library(sf)
library(bslib)
library(shinyWidgets)
library(plotly)

r_shiny_bls_data <- readRDS("C:/Users/annas/OneDrive/R-Map/BLS_2023/r_shiny_bls_data.rds")

occupations_major <- unique(r_shiny_bls_data$OCC_TITLE[r_shiny_bls_data$OCC_GROUP == 'major'])

data_types <- colnames(r_shiny_bls_data)[which(colnames(r_shiny_bls_data) == "TOT_EMP"):which(colnames(r_shiny_bls_data) == "A_MEDIAN")]
data_types_names <- c("Total employment", "Jobs per 1,000", "Location Quotient", "Hourly Mean (Wage)", "Annual Mean (Wage)", 
                      "Hourly Median (Wage)", "Hourly Median (Wage)")


ui <- page_fluid(
  radioGroupButtons(
      inputId = "data_value",
      label = "Choose data type:",
      choiceNames  = list(
        tooltip(span("Total employment"), "Total employment", placement = "bottom"),
        tooltip(span("Jobs per 1,000"), "Details about Option B", placement = "bottom"),
        tooltip(span("Location Quotient"), "Details about Option C", placement = "bottom"),
        tooltip(span('Hourly Mean (Wage)'), "Details about Option C", placement = "bottom"),
        tooltip(span("Annual Mean (Wage)"), "Details about Option C", placement = "bottom"),
        tooltip(span("Hourly Median (Wage)"), "Details about Option C", placement = "bottom"),
        tooltip(span("Annual Median (Wage)"), "Details about Option C", placement = "bottom")),
      choiceValues = data_types,
      individual = TRUE,
      selected = "TOT_EMP",
      status = "primary",
       checkIcon = list(
         yes = icon("check")
      )
    ))
    

server <- function(input, output) {}

shinyApp(ui, server)

# 
# 
# radioGroupButtons(
#   inputId = "data_value",
#   label = "Choose data type:",
#   choiceValues = data_types,
#   choiceNames  = list(
#     tooltip(span("Total employment"), "Total employment", placement = "bottom"),
#     tooltip(span("Jobs per 1,000"), "Details about Option B", placement = "bottom"),
#     tooltip(span("Location Quotient"), "Details about Option C", placement = "bottom"),
#     tooltip(span('Hourly Mean (Wage)'), "Details about Option C", placement = "bottom"),
#     tooltip(span("Annual Mean (Wage)"), "Details about Option C", placement = "bottom"),
#     tooltip(span("Hourly Median (Wage)"), "Details about Option C", placement = "bottom"),
#     tooltip(span("Annual Median (Wage)"), "Details about Option C", placement = "bottom")),
#   individual = TRUE,
#   selected = "TOT_EMP",
#   status = "primary",
#   checkIcon = list(
#     yes = icon("check")
#   )
# )
# 
# server <- function(input, output, session) {}
# 
# shinyApp(ui, server)
# 
