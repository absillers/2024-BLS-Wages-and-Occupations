library(shiny)
library(leaflet)
library(dplyr)
library(sf)
library(bslib)
library(shinyWidgets)
library(plotly)

#2024 data

r_shiny_bls_data <- readRDS("C:/Users/annas/OneDrive/R-Map/BLS_2023/r_shiny_bls_data.rds")

occupations_major <- unique(r_shiny_bls_data$OCC_TITLE[r_shiny_bls_data$OCC_GROUP == 'major'])

data_types <- colnames(r_shiny_bls_data)[which(colnames(r_shiny_bls_data) == "TOT_EMP"):which(colnames(r_shiny_bls_data) == "A_MEDIAN")]
data_types_names <- c("Jobs per 1,000", "Total employment", "Location Quotient", "Hourly Mean (Wage)", "Annual Mean (Wage)", 
                      "Hourly Median (Wage)", "Hourly Median (Wage)")

# --- USER INTERFACE ---
ui <- page_fluid(
  titlePanel(
    title = tags$span("Occupation by MSA", style = "font-family: 'Calibri', serif; font-size: 32px;")
    ),
  sidebarLayout(
    sidebarPanel(
      selectInput(
        inputId = "metric",
        label = "Select Occupation Group:",
        choices = c(setNames(unlist(occupations_major), unlist(occupations_major)))
        ),
      selectInput(
        inputId = "subvalue",
        label = "Select Occupation:",
        choices = NULL),

  radioGroupButtons(
    inputId = "data_value",
    label = "Choose data type:",
    choiceValues = data_types,
    choiceNames  = list(
                  tooltip(span("Jobs per 1,000"), "The number of jobs in the given occupation per 1,000 jobs in the given area", placement = "bottom"),
                  tooltip(span("Total employment"), "Estimated total employment rounded to the nearest 10", placement = "bottom"),
                   tooltip(span("Location Quotient"), "The ratio of an occupation’s share of employment in a given area to that occupation’s share of employment in the U.S. as a whole", placement = "bottom"),
                   tooltip(span('Hourly Mean (Wage)'), "Mean hourly wage", placement = "bottom"),
                   tooltip(span("Annual Mean (Wage)"), "Mean annual wage ", placement = "bottom"),
                   tooltip(span("Hourly Median (Wage)"), "Hourly median wage", placement = "bottom"),
                   tooltip(span("Annual Median (Wage)"), "Annual median wage", placement = "bottom")),
    
    individual = TRUE,
    selected = "JOBS_1000",
    status = "primary",
    checkIcon = list(
      yes = icon("check")
    )
  ),
  
  width = 3),

  mainPanel (
    src = "https://clausa.app.carto.com/map/450bff23-ef4b-49e0-bfd9-ae69cbcd1860",
    width = 9,
    leafletOutput(outputId = "map", width = "100%", height = "85vh")
  ),
))


# --- SERVER LOGIC ---
server <- function(input, output, session) {

  carto_url <- "https://{s}://{z}/{x}/{y}{r}.png?api_key=YOUR_API_KEY"
  
  
  base_map <- paste0(switch(
    'CartoDB.Positron',
    'CartoDB'="https://basemaps.cartocdn.com/rastertiles/voyager/{z}/{x}/{y}.png",
    'CartoDB.Positron'="https://basemaps.cartocdn.com/rastertiles/light_all/{z}/{x}/{y}.png")
    ,'?key=cb1_30r9_1_53870c6197c8ba2546c66893')

  #base map - what is rendered
  output$map <- renderLeaflet({
    leaflet(r_shiny_bls_data) %>%
      addTiles(
        urlTemplate = base_map,
        attribution = paste(
          '&copy; <a href="https://carto.com/attributions">CARTO</a>,',
          '&copy; <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a> contributors'
        )) %>%
      setView(lng = -96, lat = 37.8, zoom = 4) # Centers over the US
  })

  #Dropdown menu values based on occupation group
  observeEvent(input$metric, {

    occupation_type_input <- r_shiny_bls_data %>%
          filter(OCC_TITLE == input$metric) %>%
          pull(OCC_TYPE) %>% unique()

        choices <- r_shiny_bls_data %>%
          filter(OCC_TYPE == occupation_type_input & OCC_GROUP == 'detailed') %>%
          pull(OCC_TITLE) %>%
          unique()

         updateSelectInput(session, "subvalue", choices = c(All = "All", choices))
        })


  #find occupation value

  observe({
    data <- input$data_value

    if (input$subvalue == 'All'){

      selected_metric <- r_shiny_bls_data %>%
        filter(OCC_TITLE == input$metric) %>%
        st_drop_geometry() %>%
        select(all_of(data)) %>%
        unlist() %>%
        as.numeric()

      occupation <- input$metric}
    else {

      selected_metric <- r_shiny_bls_data %>%
        filter(OCC_TITLE == input$subvalue) %>%
        st_drop_geometry() %>%
        select(all_of(data)) %>%
        unlist() %>%
        as.numeric()

      occupation <- input$subvalue}
    
    cols <- hcl.colors(10, palette = "GnBu")
    half_cols <- cols[1:9]
    
    #10 is the lowest
    
    #Define color palette
    pal <- colorNumeric(
      palette = half_cols,
      reverse = TRUE,
      domain = selected_metric
    )

    #Build interactive dynamic labels
    labels <-
      if (occupation == ''){
        'LABELS'
    } else {
      sprintf(
        "<strong>%s</strong><br/>%s: %s",
        r_shiny_bls_data$AREA_TITLE[r_shiny_bls_data$OCC_TITLE == occupation],
        occupation,
        round(selected_metric, 2)) %>%
        lapply(htmltools::HTML)}


    #Update the existing map instance using proxy
    leafletProxy("map",
        data =  r_shiny_bls_data %>%
          filter(OCC_TITLE == occupation)) %>%
      clearShapes() %>%  # Clear older polygons before drawing new colors
      clearControls() %>% # Clear older legends
      addPolygons(
        fillColor = ~pal(selected_metric),
        weight = .5,
        opacity = 1,
        color = "white",
        dashArray = "",
        fillOpacity = 1,
        highlightOptions = highlightOptions(
          weight = 1.3,
          opacity = 1,
          color = "white",
          dashArray = "",
          fillOpacity = 1,
          bringToFront = TRUE
        ),
        layerId = ~GEOID,
        label = labels,
        labelOptions = labelOptions(
          style = list("font-weight" = "normal", padding = "3px 8px"),
          textsize = "15px",
          direction = "auto"
        )
      ) %>%
      # Add legend
      addLegend(
        pal = pal,
        values = ~selected_metric,
        opacity = 0.7,
        title = input$metric,
        position = "bottomright"
      )})

 }
shinyApp(ui = ui, server = server)

#rsconnect::deployApp(appPrimaryDoc = "app_bls.R", appDir = "C:/Users/annas/OneDrive/R-Map/BLS_2023")
