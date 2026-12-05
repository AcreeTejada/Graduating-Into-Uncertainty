################################################################################
# Project: Graduating Into Uncertainty
#
# Original Authors: Acree Tejada and Anwar Gafar
# Portfolio Updates: Acree Tejada
#
# Institution: Lawrence University
# Original Course: Data Scientific Programming — Winter 2026
# Recognition: 1st Runner-Up — Lawrence University Datathon 2026
# Last Updated: December 2026
#
# Description:
# An interactive R Shiny dashboard exploring relationships between
# youth unemployment, inflation, and internet access across 186
# countries from 2005 to 2024.
#
# Data Source: Gapminder
#
# Originally developed as a collaborative classroom project.
# Independently extended for the Datathon and later improved
# for portfolio presentation by Acree Tejada.
################################################################################

# install and load required packages here

# install.packages("package_name")   # uncomment if required, comment out once installed
# library("package_name")   # uncomment if required

library(tidyverse)
library(rvest)
library(shiny)
library(shinydashboard)
library(plotly)

################################################################################
# write R code here (such as, load/create dataset, any code prior to the app, etc.)

# Data loading and wrangling 
# Same structure as phase 1 but includes all countries (no filter)

unemploymentdata_1524 <- read_csv("aged_15_24_unemployment_rate_percent.csv")
annual_inflation_rate <- read_csv("inflation_annual_percent.csv")
internet_users <- read_csv("internet_users.csv")

inf_long <- annual_inflation_rate |>
  pivot_longer(cols = `2005`:`2024`, names_to = "year", values_to = "inflation") |>
  select(geo, name, year, inflation)

unemp_long <- unemploymentdata_1524 |>
  pivot_longer(cols = `2005`:`2024`, names_to = "year", values_to = "unemployment") |>
  select(geo, name, year, unemployment)

internet_long <- internet_users |>
  pivot_longer(cols = `2005`:`2024`, names_to = "year", values_to = "internetacc") |>
  select(geo, name, year, internetacc)

# joined all three datasets, keep all countries, and drop rows missing all three variables
joined <- inner_join(inf_long, unemp_long, by = c("geo", "name", "year")) |> 
  inner_join(internet_long, by = c("geo", "name", "year")) |> 
  mutate(year = as.numeric(year)) |> 
  filter(!is.na(inflation) | !is.na(unemployment) | !is.na(internetacc))

# Expand from our previous 5 countries to all countries being available for selection
all_countries <- joined |> 
  distinct(name) |> 
  arrange(name) |> 
  pull(name)


################################################################################
# shiny app code

# define UI 
# Anwar contribution
# The intention is to rework the way our phase 1 outcome came out to without overcomplicating the main objective
# which is to create a ground to compare economic indicators and identify trends
# found the dashboard creation through research


ui <- dashboardPage( #used ?dashboardSidebar to identify structure
  
  dashboardHeader(
    title = "Exploration of Modern-Day Economic Indicators",
    titleWidth = 500
  ), 
  
  dashboardSidebar(
    #Similar to our phase 1, we still want to restict users to 5 countries selected, for simplicity for us and them
    selectizeInput(
      inputId = "countries", 
      label = "Select countries (max 5)", 
      choices = all_countries,
      selected = c("USA", "UK", "Germany", "Japan", "South Korea"), 
      multiple = TRUE, 
      options = list(maxItems = 5)
    ), 
    
    sliderInput( # Kept a lot of the infromation the same from Phase 1 for simplicity and familiarity
      inputId = "yearrange", 
      label = "Year Range:", 
      min = 2005, max = 2024, 
      value = c(2005, 2024), 
      sep = ""
    ), 
    
    checkboxGroupInput(
      inputId = "variables", 
      label = "Economic variables:", 
      choices = c(
        "Youth Unemployment" = "unemployment", 
        "Inflation" = "inflation", 
        "Internet Access" = "internetacc"
      ), 
      selected = c("unemployment", "inflation")
    )
    
  ), 
  
# Acree contribution to the dashboardBody
  dashboardBody(
    
    # Row 1: KPI value boxes
    # This will hook the audience by displaying key metrics at the top of the page
    fluidRow(
      valueBoxOutput("box_unemp", width = 4),
      valueBoxOutput("box_inf", width = 4),
      valueBoxOutput("box_internetacc", width = 4)
    ),
    
    # Row 2: Involves the main plots 
    fluidRow(
      box(
        title = "Economic Indicators Over Time",
        width = 6,
        status = "primary",   # color: blue
        solidHeader = TRUE,   # Colors the entire header blue
        plotOutput("lineplot", height = "350px")
      ),
      box(
        title = "Inflation vs. Youth Unemployment | Animated Scatter",
        width = 6,
        status = "primary",
        solidHeader = TRUE,
        # AI suggested using plotly for animated interactive chart
        plotlyOutput("scatter", height = "350px"),
        uiOutput("scatter_year_control"))
    ),
    
    # Row 3: Correlation table + interpretation
    fluidRow(
      box(
        title = "Correlation Between Selected Variables by Country",
        width = 6,
        status = "info",  # color: light blue
        solidHeader = TRUE,
        tableOutput("correlation")
      ),
      box(
        title = "Interpretation",
        width = 6,
        status = "info",
        solidHeader = TRUE,
        # AI suggested using uiOutput for dynamic conditional text that updates based on computed correlations
        p(em("Select exactly 2 variables to see correlation results."),
          style = "color: gray; font-size: 12px;"),
        uiOutput("interpretation")
      )
    )
  )
  
)

# define server logic 
server <- function(input, output) {
  
  # Acree contribution to server
  # Using Reactive to filter joined data to selected countries and year range
  filtered <- reactive({
    req(input$countries)
    joined |> 
      filter(name %in% input$countries,
             year >= input$yearrange[1],
             year <= input$yearrange[2])
  })
  
  # Reactive to compute per-country correlation between the two selected variables
  # This will only run when 2 variables are selected
  corr_data <- reactive({
  req(length(input$variables) == 2)

  filtered() |>
    group_by(name) |>
    summarise(
      correlation = {
        x <- .data[[input$variables[1]]]
        y <- .data[[input$variables[2]]]
        valid <- complete.cases(x, y)

        if (sum(valid) >= 3 &&
            sd(x[valid]) > 0 &&
            sd(y[valid]) > 0) {
          cor(x[valid], y[valid])
        } else {
          NA_real_
        }
      },
      .groups = "drop"
    ) |>
    filter(!is.na(correlation)) |>
    arrange(correlation)
})
  
  # Anwar contribution to server
  #Little designing for the KPI values
  # Using renderValueBox function, was found as useful asset during KPI search
  #It creates 3 boxes that we had in our app draft diagram to display changing averages
  
  output$box_unemp <- renderValueBox({
    val<- filtered() |>
      summarise(m = round(mean(unemployment, na.rm = TRUE), 1)) |> 
      #using round function to keep the average calculation to 1 decimal point, can change dp with the number
      pull(m)
    valueBox(
      paste0(val, "%"), # making use of the paste0 taught in class
      "Avg Youth Unemployment", 
      color = "blue"
    )
  })
  
  output$box_inf <- renderValueBox({
    val<- filtered() |>
      summarise(m = round(mean(inflation, na.rm = TRUE), 1)) |>
      #using round function to keep the average calculation to 1 decimal point, can change dp with the number
      pull(m)
    valueBox(
      paste0(val, "%"), # making use of the paste0 taught in class
      "Avg Inflation Rate", 
      color = "red"
    )
  })
  
  output$box_internetacc <- renderValueBox({
    val<- filtered() |>
      summarise(m = round(mean(internetacc, na.rm = TRUE), 1)) |>
      #using round function to keep the average calculation to 1 decimal point, can change dp with the number
      pull(m)
    valueBox(
      paste0(val, "%"), # making use of the paste0 taught in class
      "Avg Internet Access", 
      color = "green"
    )
  })
  
 # Acree: Lineplot (same structure as phase 1 but driven by selectizeInput)
  output$lineplot <- renderPlot({
    req(length(input$variables) >= 1)
    
    plot_data <- filtered() |> 
      select(year, name, all_of(input$variables)) |> 
      pivot_longer(
        cols = -c(year, name),
        names_to = "variable",
        values_to = "value"
      )
    
    ggplot(plot_data, aes(x = year, y = value, color = variable)) +
      geom_line(linewidth = 1) +
      geom_point(size = 2) +
      facet_wrap(~ name, nrow = 2) +
      scale_color_manual(
        values = c(
          inflation = "tomato",
          unemployment = "steelblue",
          internetacc = "darkgreen"
        ),
        labels = c(
          inflation = "Inflation (%)",
          unemployment = "Youth Unemployment (%)",
          internetacc = "Internet Access (%)"
        )
      ) +
      labs(x = "Year", y = "Value (%)", color = "Variable",
           title = "Economic Indicators Over Time") +
      theme_minimal()
  })
  
  # Shiny-controlled animation slider
  output$scatter_year_control <- renderUI({
    req(input$yearrange)
    
    if (input$yearrange[1] == input$yearrange[2]) {
      return(p(paste("Year:", input$yearrange[1])))
    }
    
    sliderInput(
      "scatter_year",
      "Animation year:",
      min = input$yearrange[1],
      max = input$yearrange[2],
      value = input$yearrange[1],
      step = 1,
      sep = "",
      animate = animationOptions(
        interval = 1000,
        loop = FALSE
      )
    )
  })
  
  # Scatter plot for the selected animation year
  output$scatter <- renderPlotly({
    scatter_data <- filtered() |>
      filter(!is.na(inflation), !is.na(unemployment))
    
    current_year <- if (input$yearrange[1] == input$yearrange[2]) {
      input$yearrange[1]
    } else {
      req(input$scatter_year)
      input$scatter_year
    }
    
    year_data <- scatter_data |>
      filter(year == current_year)
    
    validate(
      need(nrow(year_data) > 0,
           "No available observations for this year.")
    )
    
    country_colors <- setNames(
      c("steelblue", "tomato", "darkgreen", "purple", "orange")[
        seq_along(input$countries)
      ],
      input$countries
    )
    
    p <- ggplot(
      year_data,
      aes(x = inflation, y = unemployment, color = name)
    ) +
      geom_point(size = 4) +
      scale_color_manual(
        values = country_colors,
        limits = input$countries,
        drop = FALSE
      ) +
      coord_cartesian(
        xlim = range(scatter_data$inflation),
        ylim = range(scatter_data$unemployment)
      ) +
      labs(
        x = "Inflation rate (%)",
        y = "Youth unemployment rate (%)",
        color = "Country",
        title = paste("Year:", current_year)
      ) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  #Anwar contribution 2 to server
  output$correlation <- renderTable({ #built from phase 1
    req(length(input$variables) == 2)
    corr_data() |>
      rename(Country = name, Correlation = correlation)
  }, digits = 3)
  
  output$interpretation <- renderUI({
  req(length(input$variables) == 2)

  variable_labels <- c(
    unemployment = "youth unemployment",
    inflation = "inflation",
    internetacc = "internet access"
  )

  var1 <- variable_labels[[input$variables[1]]]
  var2 <- variable_labels[[input$variables[2]]]

  rows <- corr_data() |>
    mutate(
      strength = case_when(
        abs(correlation) >= 0.5 ~ "strong",
        abs(correlation) >= 0.2 ~ "moderate",
        TRUE ~ "weak"
      ),
      direction = case_when(
        correlation > 0 ~ "positive",
        correlation < 0 ~ "negative",
        TRUE ~ "zero"
      ),
      color = case_when(
        strength == "strong" ~ "#1a6eb5",
        strength == "moderate" ~ "#b57c1a",
        TRUE ~ "#b51a1a"
      )
    )

  if (nrow(rows) == 0) {
    return(p("Insufficient data to calculate correlations."))
  }

  tagList(
    pmap(rows, function(name, correlation, strength,
                        direction, color, ...) {
      tags$p(
        style = paste0(
          "border-left: 3px solid ", color, ";",
          "padding-left: 8px; margin-bottom: 10px;",
          "font-size: 13px;"
        ),
        tags$strong(name),
        "shows a",
        tags$span(
          style = paste0("color:", color, ";font-weight:500;"),
          paste(strength, direction)
        ),
        paste("correlation between", var1, "and", var2),
        sprintf("(r = %.3f).", correlation)
      )
    }),
    tags$p(
      tags$em("Correlation does not imply causation."),
      style = "color: gray; font-size: 12px;"
    )
  )
})
}



# run the app
shinyApp(ui = ui, server = server)


################################################################################

# citations/references/links

# https://www.gapminder.org/data/ Inflation (annual %)

# https://www.gapminder.org/data/ Aged 15-24 unemployment rate (%)

# https://www.gapminder.org/data/ Individuals using the internet (% of the population)

# https://www.britannica.com/money/Phillips-curve 

# https://www.stlouisfed.org/open-vault/2020/january/what-is-phillips-curve-why-flattened 

# Claude.ai

################################################################################
