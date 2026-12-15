#install.packages(c("shiny","leaflet","sf","tidyverse"))

library(tidyverse)
library(shiny)
library(leaflet)
library(sf)

# load the data in
precinct_data <- st_read("Data/precinct_data_for_dashboard.shp") |>
  select(PRECINCT, LOCALIT, turnout, X_pred, error, pct_rrr) |>
  st_transform(4326) |>
  filter(turnout > 0) |>
  mutate(
    X_pred = round(X_pred, 0)
  ) |>
  rename(pct_error = pct_rrr)

# set colors for the errors
# capped at .5 because of outliers
colors <- colorNumeric("RdBu", domain = c(-.5, .5), reverse = TRUE, na.color = "#d9d9d9")

# create text for a popup when a precinct is clicked
precinct_data <- precinct_data |>
  mutate(
    popup = paste0(
      "<b>", PRECINCT, "</b><br>",
      LOCALIT, "<br>",
      "Actual: ", scales::comma(turnout), "<br>",
      "Predicted: ", scales::comma(X_pred), "<br>",
      "Error: ", scales::percent(pct_error, accuracy = 1)
    )
  )

# Creating the UI
ui <- fluidPage(
  tags$style(".leaflet-container { background: #ffffff; }"),
  titlePanel("Virginia 2021 turnout: predictions versus actual"),
  p("Based on an elastic net model"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      helpText("Red = overestimated, blue = underestimated. Data from ACS, Policy Survey, and VEST.")
    ),
    mainPanel(
      width = 9,
      leafletOutput("map", height = 650)
    )
  )
)

# Create the server
server <- function(input, output, session) {
  
  output$map <- renderLeaflet({
    leaflet(precinct_data) |>
      addPolygons(
        fillColor = colors(pmax(pmin(precinct_data$pct_error, .5), -.5)),
        color = "white",
        fillOpacity = .9,
        weight = 0.3,
        popup = ~popup,
        highlightOptions = highlightOptions(weight = 2, color = "#333", bringToFront = TRUE)
      ) |>
      addLegend(
        "bottomright", pal = colors, values = c(-.5, .5),
        title = "Percent error",
        labFormat = labelFormat(suffix = "%", transform = function(x) round(100 * x)),
        opacity = 0.9
      )
  })
}

# launch
shinyApp(ui, server)