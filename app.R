###################################################################################
# PHASE 2 APP
# AUTHORS: Acree, Anwar

# This R script needs to be submitted by 2 PM, Tuesday, March 17
# It should contain all relevant codes you have used to generate the Shiny app
# Do NOT include codes that you have experimented with, or is not connected to the app

# please use comments to mark your contributions to the app
# please use explanatory comments for every piece of code that goes beyond our classwork
###################################################################################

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
        plotlyOutput("scatter", height = "350px")
      )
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
  
  # plot_ly with frame = ~year creates a frame-by-frame animation
  # that plotly renders with a play button and year scrubber.
  # animation_opts and animation_slider are plotly-specific layout functions
  # that control animation speed and the appearance of the year slider.
  output$scatter <-  renderPlotly({
    req(nrow(filtered()) > 0)
    
    scatter_data <- filtered() |> 
      # drops any rows where either inflation or unemployment is NA
      filter(!is.na(inflation), !is.na(unemployment))  
    
    plot_ly(
      data = scatter_data,
      x = ~inflation,
      y = ~unemployment,
      color = ~name,
      frame = ~year,  # animation argument. Creates one fram per year.
      text = ~name,   # attaches the country name to each point (hover to see)
      type = "scatter", # specifies that this is a scatterplot
      mode = "markers", # draws points instead of lines
      marker = list(size = 12) # dot size is 12
    ) |> 
      layout(
        xaxis = list(title = "Inflation rate (%)"),  # xaxis label
        yaxis = list(title = "Youth unemployment rate (%)"), # yaxis label
        legend = list(title = list(text = "Country")) # adds a title above the legend
      ) |> 
      # Ai suggested adding animation_opts and animation_slider to the following:
      # each year lasts 0.8 seconds when playing; moves at a constant speed;
      # doesn't redraw the entire chart on each frame
      animation_opts(frame = 800, easing = "linear", redraw = FALSE) |> 
      # Adds year scrubber below chart; prefix makes it so its "Year" first then the year
      animation_slider(currentvalue = list(prefix = "Year: "))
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
    
    # We had the idea of putting correlation information, for people to undertsand the 
    # results they are looking at easier
    tagList(
      pmap(rows, function(name, correlation, strength, color,...){ # The ... is to ignore any context that we did not include in the bracket
        tags$p(
          style = paste0("border-left:3px solid ", color, ";", #The formatting was aided with AI, as initial results did not look as clean
                         "padding-left: 8px; margin-bottom: 10px; font-size: 13px;"), 
          tags$strong(name), "shows a", 
          tags$span(style = paste0("color:", color,";font-weight:500;"), strength), 
          "Phillips Curve relationship", 
          sprintf("(r = %3f).", correlation), # End of AI assistance
          if(strength == "strong"){
            "As inflation rises, youth unemployment tends to fall - consistent with classical economic theory."
          }
          else if(strength == "moderate"){
            "Some trade-off exists but the relationship has weakened, consistent with St.Louis Fed findings on the flattening Philips Curve"
          } else{
            "Little to no classic trade-off is detectable - structural factors such as automation, labor policy, or informality may be overriding the relationship"
          }
        ) #The interpretations were gathered from the Phillips curve definition and explanations
      })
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
