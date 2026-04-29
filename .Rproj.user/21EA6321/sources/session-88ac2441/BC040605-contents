###################################################################################
# PHASE 1 APP
# AUTHORS: Acree, Anwar

# This R script needs to be submitted by 11:59 PM, Thursday, March 12
# It should contain all relevant codes you have used to generate the Shiny app
# Do NOT include codes that you have experimented with, or is not connected to the app

# please use comments to mark your contributions to the app
###################################################################################

# install and load required packages here

# install.packages("package_name")   # uncomment if required, comment out once installed
# library("package_name")   # uncomment if required

library(tidyverse)
library(rvest)
library(shiny)
library(shinydashboard)

################################################################################
# write R code here (such as, load/create dataset, any code prior to the app, etc.)

## Acree's data wrangling
unemploymentdata_1524 <- read_csv("aged_15_24_unemployment_rate_percent.csv")
annual_inflation_rate <- read_csv("inflation_annual_percent.csv")
internet_users <- read_csv("internet_users.csv")

inf_long <- annual_inflation_rate |>   
  pivot_longer(cols = `2005`:`2024`, names_to = "year", values_to = "inflation") |> 
  filter(geo %in% c("usa", "gbr", "kor", "deu", "jpn")) |> 
  select(geo, name, year, inflation)

unemp_long <- unemploymentdata_1524 |> 
  pivot_longer(cols = `2005`:`2024`, names_to = "year", values_to = "unemployment") |> 
  filter(geo %in% c("usa", "gbr", "kor", "deu", "jpn")) |>
  select(geo, name, year, unemployment)

# Anwar input in data wrangling - Internet access tidied in similar format
internet_users_long <- internet_users |>
  pivot_longer(cols = `2005`:`2024`, names_to = "year", values_to = "internetacc") |> 
  filter(geo %in% c("usa", "gbr", "kor", "deu", "jpn")) |>
  select(geo, name, year, internetacc)
  
# End of Anwar input 

joined <- inner_join(inf_long, unemp_long, by = c("geo", "name", "year")) |> 
  inner_join(internet_users_long, by = c("geo", "name", "year")) |> # Extra contribution to data wrangling - Anwar
  mutate(year = as.numeric(year),
         name = case_when(
           geo == "usa" ~ "United States",
           geo == "gbr" ~ "United Kingdom",
           geo == "kor" ~ "South Korea",
           geo == "deu" ~ "Germany",
           geo == "jpn" ~ "Japan"
         ))


################################################################################
# shiny app code

# define UI 
# Acree's ui part
ui <- fluidPage(
  titlePanel("What Does Youth Unemployment and Inflation Tell Us About an Economy?"),
  
  sidebarLayout(
    
    sidebarPanel(
      
           sliderInput(inputId = "yearrange",
                label = "Year Range:",
                min = 2005, max = 2024,
                value = c(2005, 2024),
                sep = ""), 
    
 
  # Anwar contribution to UI          
          checkboxGroupInput(
            inputId = "variables", 
             label = "Select Economic Variables:", 
            choices = c(
            "Youth Unemployment" = "unemployment", 
            "Inflation"= "inflation", 
             "Internet Access" = "internetacc"), 
      
           selected = c("unemployment", "inflation") 
     )
    ), # End of Anwar contribution
  
    mainPanel(
      tableOutput("correlation"), 
      plotOutput("lineplot")
  )
  
   
    )
  )




# define server logic 
# Acree's part for server
server <- function(input, output) {
  
  correlation_data_range <- reactive({
    req(length(input$variables) == 2)
    joined |> 
      filter(year>= input$yearrange[1], year<=input$yearrange[2]) |> 
      group_by(geo, name) |> 
      summarise(correlation = cor(.data[[input$variables[1]]], .data[[input$variables[2]]], 
                               use = "complete.obs")) |> 
      ungroup()
  })
  
  output$correlation <- renderTable({
    correlation_data_range() |> 
      distinct(name, correlation) |> 
      arrange(correlation) |> 
      rename(Country = name, Correlation = correlation) 
    }, digits = 3, caption = "Economic Variable Correlation by Country")
  
  output$lineplot <- renderPlot({
    
    req(length(input$variables) == 2) # Anwar contribution
    # Was having issues with errors, then realized that I needed to ensure two variables were selected.
    
    plot_data <- joined |>
      filter(year >= input$yearrange[1], year <= input$yearrange[2]) |>
      select(year, name,input$variables) |> # Anwar contribution
      pivot_longer(
        cols = -c(year, name),
        names_to = "variable",
        values_to = "value"
      ) # End of Anwar contribution
    # Majority of changes here where to ensure the plot information was kept separate from correlation data
    # which was a problem we faced during initial running
    
    ggplot(plot_data, aes(x = year, y = value, color = variable)) +
      geom_line(linewidth = 1) +
      geom_point(size = 2) +
      facet_wrap(~ name, nrow = 2) +
      scale_color_manual(
        values = c(
          inflation = "tomato",
          unemployment = "blue",
          internetacc = "darkgreen"
        ),
        labels = c(
          inflation = "Inflation Rate (%)",
          unemployment = "Youth Unemployment Rate (%)",
          internetacc = "Internet Access (%)"
        )
      ) +
      labs(
        x = "Year",
        y = "Value",
        color = "Economic Variable",
        title = "Economic Indicators Over Time"
      ) +
      theme_minimal()
  })
}



# run the app
shinyApp(ui = ui, server = server)


################################################################################

