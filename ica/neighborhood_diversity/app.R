library(shiny)
library(tidyverse)
library(sf)
library(plotly)

tracts <- read_rds("https://mac-stat.github.io/data/diverse_data_by_dist.rds")
cities <- sort(unique(tracts$metro_name))

ui <- fluidPage(
  titlePanel("Neighborhood Diversity"),
  sidebarLayout(
    sidebarPanel(
      selectInput("city", "Metro area", choices = cities, selected = "Seattle"),
      sliderInput("span", "Smoothness", min = 0.1, max = 1, value = 0.6, step = 0.1)
    ),
    mainPanel(
      plotlyOutput("scatter"),
      plotOutput("map"),
      plotlyOutput("population")
    )
  )
)

server <- function(input, output) {
  city_tracts <- reactive({
    tracts %>% filter(metro_name == input$city)
  })

  output$scatter <- renderPlotly({
    scatter <- city_tracts() %>%
      st_drop_geometry() %>%
      filter(is.finite(distmiles), is.finite(entropy)) %>%
      ggplot(aes(x = distmiles, y = entropy)) +
      geom_point(alpha = 0.35) +
      geom_smooth(method = "loess", formula = y ~ x, span = input$span, se = FALSE) +
      labs(x = "Miles from city hall", y = "Diversity score") +
      theme_classic()

    ggplotly(scatter)
  })

  output$map <- renderPlot({
    ggplot(city_tracts()) +
      geom_sf(aes(fill = entropy), color = NA) +
      scale_fill_viridis_c() +
      labs(title = input$city, fill = "Diversity score") +
      theme_void()
  })

  output$population <- renderPlotly({
    totals <- city_tracts() %>%
      st_drop_geometry() %>%
      summarize(across(c(aian, asian, black, hispanic, two_or_more, white), function(x) sum(x, na.rm = TRUE))) %>%
      pivot_longer(everything(), names_to = "group", values_to = "people") %>%
      mutate(group = recode(
        group,
        aian = "American Indian / Alaska Native",
        asian = "Asian",
        black = "Black",
        hispanic = "Hispanic",
        two_or_more = "Two or more races",
        white = "White"
      ))

    bars <- ggplot(totals, aes(x = people, y = reorder(group, people))) +
      geom_col(fill = "steelblue") +
      labs(x = "Count in the source field", y = NULL) +
      theme_classic()

    ggplotly(bars)
  })
}

shinyApp(ui, server)
