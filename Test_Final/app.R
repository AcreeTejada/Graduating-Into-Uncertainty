###################################################################################
# PHASE 2 APP
# AUTHORS: Acree, Anwar
# This R script needs to be submitted by 2 PM, Tuesday, March 17
# It should contain all relevant codes you have used to generate the Shiny app
# Do NOT include codes that you have experimented with, or is not connected to the app
# please use comments to mark your contributions to the app
# please use explanatory comments for every piece of code that goes beyond our classwork
###################################################################################

# install.packages("plotly")  # uncomment to install, then comment out again
library(tidyverse)
library(rvest)
library(shiny)
library(shinydashboard)
library(plotly)  # AI-assisted: plotly enables interactive and animated plots beyond base ggplot2

################################################################################
# Data loading and wrangling
# Acree & Anwar: same structure as Phase 1 but now includes ALL countries (no filter)

unemploymentdata_1524 <- read_csv("aged_15_24_unemployment_rate_percent.csv")
annual_inflation_rate  <- read_csv("inflation_annual_percent.csv")
internet_users         <- read_csv("internet_users.csv")

inf_long <- annual_inflation_rate |>
  pivot_longer(cols = `2005`:`2024`, names_to = "year", values_to = "inflation") |>
  select(geo, name, year, inflation)

unemp_long <- unemploymentdata_1524 |>
  pivot_longer(cols = `2005`:`2024`, names_to = "year", values_to = "unemployment") |>
  select(geo, name, year, unemployment)

internet_long <- internet_users |>
  pivot_longer(cols = `2005`:`2024`, names_to = "year", values_to = "internetacc") |>
  select(geo, name, year, internetacc)

# Join all three datasets, keep all countries, drop rows missing all three variables
joined <- inner_join(inf_long, unemp_long, by = c("geo", "name", "year")) |>
  inner_join(internet_long, by = c("geo", "name", "year")) |>
  mutate(year = as.numeric(year)) |>
  filter(!is.na(inflation) | !is.na(unemployment) | !is.na(internetacc))

# Pull sorted country name list for the selectize dropdown
all_countries <- joined |>
  distinct(name) |>
  arrange(name) |>
  pull(name)

################################################################################
# Shiny app code

# UI — Acree & Anwar
# AI-assisted: dashboardPage, dashboardHeader, dashboardSidebar, dashboardBody
# are from shinydashboard and replace fluidPage for a more structured layout.
# valueBoxOutput renders KPI summary cards in the header row.

ui <- dashboardPage(
  
  dashboardHeader(
    title = "Youth Unemployment & the Economy"
  ),
  
  dashboardSidebar(
    
    # AI-assisted: selectizeInput with options(maxItems=5) limits selection to 5
    # while allowing any country in the dataset — replaces the fixed 5-country filter
    selectizeInput(
      inputId  = "countries",
      label    = "Select countries (max 5):",
      choices  = all_countries,
      selected = c("United States", "United Kingdom", "Germany", "Japan", "South Korea"),
      multiple = TRUE,
      options  = list(maxItems = 5)
    ),
    
    sliderInput(
      inputId = "yearrange",
      label   = "Year range:",
      min     = 2005, max = 2024,
      value   = c(2005, 2024),
      sep     = ""
    ),
    
    checkboxGroupInput(
      inputId  = "variables",
      label    = "Economic variables:",
      choices  = c(
        "Youth Unemployment" = "unemployment",
        "Inflation"          = "inflation",
        "Internet Access"    = "internetacc"
      ),
      selected = c("unemployment", "inflation")
    )
    
  ),
  
  dashboardBody(
    
    # Row 1: KPI value boxes — Acree
    # AI-assisted: fluidRow + valueBoxOutput is a shinydashboard pattern
    # that renders highlighted summary stat cards across the top
    fluidRow(
      valueBoxOutput("box_unemp",    width = 4),
      valueBoxOutput("box_inf",      width = 4),
      valueBoxOutput("box_internet", width = 4)
    ),
    
    # Row 2: Main plots (larger) — Acree & Anwar
    fluidRow(
      box(
        title  = "Economic indicators over time",
        width  = 6,
        status = "primary",
        solidHeader = TRUE,
        plotOutput("lineplot", height = "350px")
      ),
      box(
        title  = "Phillips curve · animated scatter",
        width  = 6,
        status = "primary",
        solidHeader = TRUE,
        # AI-assisted: plotlyOutput renders an interactive plotly chart
        plotlyOutput("scatter", height = "350px")
      )
    ),
    
    # Row 3: Correlation table + interpretation (smaller) — Acree & Anwar
    fluidRow(
      box(
        title  = "Phillips curve correlation by country",
        width  = 6,
        status = "info",
        solidHeader = TRUE,
        tableOutput("correlation")
      ),
      box(
        title  = "Interpretation",
        width  = 6,
        status = "info",
        solidHeader = TRUE,
        # AI-assisted: uiOutput allows dynamic HTML to be rendered server-side,
        # enabling conditional text that updates based on computed correlations
        uiOutput("interpretation")
      )
    )
    
  )
)

################################################################################
# Server — Acree & Anwar

server <- function(input, output) {
  
  # Reactive: filter joined data to selected countries and year range
  filtered <- reactive({
    req(input$countries)
    joined |>
      filter(name %in% input$countries,
             year >= input$yearrange[1],
             year <= input$yearrange[2])
  })
  
  # Reactive: compute per-country correlation between the two selected variables
  # Only runs when exactly 2 variables are selected
  corr_data <- reactive({
    req(length(input$variables) == 2)
    filtered() |>
      group_by(name) |>
      summarise(
        correlation = cor(
          .data[[input$variables[1]]],
          .data[[input$variables[2]]],
          use = "complete.obs"
        ),
        .groups = "drop"
      ) |>
      arrange(correlation)
  })
  
  # KPI value boxes — Acree
  # AI-assisted: renderValueBox is a shinydashboard function that produces
  # the styled summary cards; color and icon update reactively with selections
  
  output$box_unemp <- renderValueBox({
    val <- filtered() |>
      summarise(m = round(mean(unemployment, na.rm = TRUE), 1)) |>
      pull(m)
    valueBox(
      paste0(val, "%"),
      "Avg youth unemployment",
      icon  = icon("user-minus"),
      color = "blue"
    )
  })
  
  output$box_inf <- renderValueBox({
    val <- filtered() |>
      summarise(m = round(mean(inflation, na.rm = TRUE), 1)) |>
      pull(m)
    valueBox(
      paste0(val, "%"),
      "Avg inflation rate",
      icon  = icon("chart-line"),
      color = "red"
    )
  })
  
  output$box_internet <- renderValueBox({
    val <- filtered() |>
      summarise(m = round(mean(internetacc, na.rm = TRUE), 1)) |>
      pull(m)
    valueBox(
      paste0(val, "%"),
      "Avg internet access",
      icon  = icon("wifi"),
      color = "green"
    )
  })
  
  # Line plot — Acree (same structure as Phase 1, now driven by selectizeInput)
  output$lineplot <- renderPlot({
    req(length(input$variables) >= 1)
    
    plot_data <- filtered() |>
      select(year, name, all_of(input$variables)) |>
      pivot_longer(
        cols      = -c(year, name),
        names_to  = "variable",
        values_to = "value"
      )
    
    ggplot(plot_data, aes(x = year, y = value, color = variable)) +
      geom_line(linewidth = 1) +
      geom_point(size = 2) +
      facet_wrap(~ name, nrow = 2) +
      scale_color_manual(
        values = c(
          inflation    = "tomato",
          unemployment = "steelblue",
          internetacc  = "darkgreen"
        ),
        labels = c(
          inflation    = "Inflation (%)",
          unemployment = "Youth Unemployment (%)",
          internetacc  = "Internet Access (%)"
        )
      ) +
      labs(x = "Year", y = "Value (%)", color = "Variable",
           title = "Economic indicators over time") +
      theme_minimal()
  })
  
  # Animated Phillips Curve scatter — Anwar
  # AI-assisted: plot_ly with frame = ~year creates a frame-by-frame animation
  # that plotly renders with a play button and year scrubber.
  # animation_opts and animation_slider are plotly-specific layout functions
  # that control animation speed and the appearance of the year slider.
  
  output$scatter <- renderPlotly({
    req(nrow(filtered()) > 0)
    
    scatter_data <- filtered() |>
      filter(!is.na(inflation), !is.na(unemployment))
    
    plot_ly(
      data   = scatter_data,
      x      = ~inflation,
      y      = ~unemployment,
      color  = ~name,
      frame  = ~year,          # each year becomes one animation frame
      text   = ~name,
      type   = "scatter",
      mode   = "markers",
      marker = list(size = 12)
    ) |>
      layout(
        xaxis = list(title = "Inflation rate (%)"),
        yaxis = list(title = "Youth unemployment rate (%)"),
        legend = list(title = list(text = "Country"))
      ) |>
      # AI-assisted: animation_opts sets frame duration (ms) and easing style
      animation_opts(frame = 800, easing = "linear", redraw = FALSE) |>
      # AI-assisted: animation_slider adds the year scrubber bar below the plot
      animation_slider(currentvalue = list(prefix = "Year: "))
  })
  
  # Correlation table — Acree
  output$correlation <- renderTable({
    req(length(input$variables) == 2)
    corr_data() |>
      rename(Country = name, Correlation = correlation)
  }, digits = 3)
  
  # Dynamic interpretation text — Anwar
  # AI-assisted: renderUI outputs HTML built dynamically in R using tags$div/tags$p.
  # This goes beyond classwork — renderText can only return plain strings,
  # whereas renderUI allows styled, conditional HTML blocks.
  
  output$interpretation <- renderUI({
    req(length(input$variables) == 2)
    
    rows <- corr_data() |>
      mutate(
        strength = case_when(
          correlation <= -0.5              ~ "strong",
          correlation > -0.5 & correlation <= -0.2 ~ "moderate",
          TRUE                             ~ "weak"
        ),
        color = case_when(
          strength == "strong"   ~ "#1a6eb5",
          strength == "moderate" ~ "#b57c1a",
          TRUE                   ~ "#b51a1a"
        )
      )
    
    # Build one paragraph per country using purrr::pmap
    # AI-assisted: tagList + pmap lets us generate a list of UI elements
    # dynamically from a dataframe, which is not possible with renderText
    tagList(
      pmap(rows, function(name, correlation, strength, color, ...) {
        tags$p(
          style = paste0("border-left: 3px solid ", color,
                         "; padding-left: 8px; margin-bottom: 10px; font-size: 13px;"),
          tags$strong(name), " shows a ",
          tags$span(style = paste0("color:", color, "; font-weight:500;"), strength),
          " Phillips Curve relationship",
          sprintf(" (r = %.3f).", correlation),
          if (strength == "strong") {
            " As inflation rises, youth unemployment tends to fall — consistent with classical economic theory."
          } else if (strength == "moderate") {
            " Some trade-off exists but the relationship has weakened, consistent with St. Louis Fed findings on the flattening Phillips Curve."
          } else {
            " Little to no classic trade-off is detectable — structural factors such as automation, labor policy, or informality may be overriding the relationship."
          }
        )
      })
    )
  })
  
}

################################################################################
shinyApp(ui = ui, server = server)

################################################################################
# citations/references/links
# Gapminder: https://www.gapminder.org/data/ — source for all three datasets
# Phillips Curve overview: https://www.britannica.com/money/Phillips-curve
# St. Louis Fed on the flattening Phillips Curve: https://www.stlouisfed.org/open-vault/2020/january/what-is-phillips-curve-why-flattened
# plotly for R animation: https://plotly.com/r/animations/
# shinydashboard layout reference: https://rstudio.github.io/shinydashboard/structure.html
# Claude.ai — used for Phase 2 AI-assisted development
################################################################################