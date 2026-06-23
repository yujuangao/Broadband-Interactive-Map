# =========================================================
# Interactive Coverage Map in R Shiny
# File needed in same folder: summary_by_country_year.csv
# =========================================================

# Install packages once if needed:
# install.packages(c(
#   "shiny", "leaflet", "sf", "dplyr", "readr",
#   "rnaturalearth", "rnaturalearthdata", "scales", "htmltools"
# ))

library(shiny)
library(leaflet)
library(sf)
library(dplyr)
library(readr)
library(rnaturalearth)
library(rnaturalearthdata)
library(scales)
library(htmltools)

# ---------------------------------------------------------
# 1) Read CSV
# ---------------------------------------------------------
#setwd("/Users/gaoyujuan/REAP Dropbox/Gao yujuan/lightning_bolts/R shiny")
df <- read_csv("summary_by_country_year.csv", show_col_types = FALSE)

# ---------------------------------------------------------
# 2) Clean data
# ---------------------------------------------------------
df <- df %>%
  mutate(
    adm0_code = toupper(trimws(as.character(adm0_code))),
    country   = as.character(country),
    vars      = as.character(vars),
    year      = as.integer(year),
    coverage  = as.numeric(coverage)
  )

# ---------------------------------------------------------
# 3) Load world polygons
# ---------------------------------------------------------
world <- ne_countries(scale = "medium", returnclass = "sf") %>%
  mutate(adm0_code = toupper(iso_a3))

# ---------------------------------------------------------
# 4) UI
# ---------------------------------------------------------
ui <- fluidPage(
  titlePanel("Interactive Coverage Map"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput(
        inputId = "var_select",
        label = "Select network type:",
        choices = sort(unique(df$vars)),
        selected = sort(unique(df$vars))[1]
      ),
      
      sliderInput(
        inputId = "year_select",
        label = "Select year:",
        min = min(df$year, na.rm = TRUE),
        max = max(df$year, na.rm = TRUE),
        value = min(df$year, na.rm = TRUE),
        step = 1,
        sep = ""
      )
    ),
    
    mainPanel(
      leafletOutput("map", height = 700)
    )
  )
)

# ---------------------------------------------------------
# 5) Server
# ---------------------------------------------------------
server <- function(input, output, session) {
  
  filtered_data <- reactive({
    df %>%
      filter(
        vars == input$var_select,
        year == input$year_select
      )
  })
  
  map_data <- reactive({
    world %>%
      left_join(filtered_data(), by = "adm0_code")
  })
  
  output$map <- renderLeaflet({
    dat <- map_data()
    req(nrow(dat) > 0)
    
    valid_cov <- dat$coverage[is.finite(dat$coverage)]
    req(length(valid_cov) > 0)
    
    pal <- colorNumeric(
      palette = "YlOrRd",
      domain = valid_cov,
      na.color = "#d9d9d9"
    )
    
    leaflet(dat) %>%
      addProviderTiles("CartoDB.Positron") %>%
      addPolygons(
        fillColor = ~pal(coverage),
        fillOpacity = 0.8,
        color = "white",
        weight = 0.5,
        smoothFactor = 0.2,
        label = ~lapply(
          paste0(
            name_long, "<br>",
            "Code: ", adm0_code, "<br>",
            "Year: ", input$year_select, "<br>",
            "Type: ", input$var_select, "<br>",
            "Coverage: ",
            ifelse(
              is.na(coverage),
              "No data",
              paste0(round(coverage * 100, 2), "%")
            )
          ),
          HTML
        ),
        highlightOptions = highlightOptions(
          weight = 2,
          color = "#333333",
          fillOpacity = 0.9,
          bringToFront = TRUE
        )
      ) %>%
      addLegend(
        position = "bottomright",
        pal = pal,
        values = valid_cov,
        title = paste(input$var_select, "coverage"),
        labFormat = function(type, cuts, p) {
          paste0(round(cuts * 100, 2), "%")
        },
        opacity = 0.9
      )
  })
}

# ---------------------------------------------------------
# 6) Run app
# ---------------------------------------------------------
shinyApp(ui = ui, server = server)

# ---------------------------------------------------------
# 7) Deployment
# ---------------------------------------------------------

# rsconnect::setAccountInfo(name='yujuangao', token='AF451E0054D169716A71EC89FF9377E2', secret='ElBeaaujUXNBfN7XD+hX1Q4Qqm02361TF5hR9E3B')
# 
# rsconnect::deployApp(appName = "internet-coverage-map")
# rsconnect::showLogs(appName = "internet-coverage-map")
