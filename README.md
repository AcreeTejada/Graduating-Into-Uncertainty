# Graduating Into Uncertainty

**1st Runner-Up | Lawrence University Datathon 2026 — Storytelling with Data**

## Project Overview

Graduating Into Uncertainty explores the relationships between youth unemployment, inflation, and internet access across 186 countries from 2005 to 2024.

The project began as a collaborative final assignment in Data Scientific Programming and later became the foundation for my individual presentation at the 2026 Lawrence University Datathon.

The interactive R Shiny dashboard allows users to explore economic trends, compare countries, and examine relationships between economic indicators.

## Dashboard Preview

![Interactive Shiny Dashboard](Shiny%20Dashboard%20Projection%201.png)

*Interactive R Shiny dashboard exploring global youth unemployment, inflation, and internet access.*

## Project Motivation

As an undergraduate student, I've become increasingly interested in the economic conditions that young people face when entering the workforce. Having seen changes in inflation and employment over the past few years, I wanted to better understand what these trends could tell us about the economy we're graduating into.

What started as an exploration of youth unemployment and inflation expanded to include internet access, adding another perspective to the analysis.

My goal was to create a tool that students, researchers, or anyone curious about the economy could explore for themselves.

## Research Questions

1. How does the relationship between inflation and youth unemployment vary across countries?
2. How does this relationship in the United States compare with other major economies?
3. What relationship exists between internet access and youth unemployment?

## Data

All three datasets were obtained from Gapminder.

| Dataset | Measurement |
|---|---|
| Youth Unemployment | Unemployment rate among ages 15–24 |
| Annual Inflation | Annual inflation rate (%) |
| Internet Access | Percentage of the population using the internet |

- Countries represented: 186
- Analysis period: 2005–2024
- Country-year observations after joining and filtering: 3,700

Data availability varies by country, year, and indicator.

Source: https://www.gapminder.org/data/

## Tools and Technical Skills

| Area | Tools and Techniques |
|---|---|
| Programming | R |
| Data Wrangling | dplyr, tidyr, readr |
| Data Integration | Inner joins, data reshaping |
| Data Visualization | ggplot2, Plotly |
| Interactive Applications | Shiny, shinydashboard |
| Statistical Analysis | Pearson correlation |
| Version Control | Git, GitHub |
| Documentation | Quarto |

## Methodology

- Reshaped the three datasets from wide to long format.
- Joined datasets by country code, country name, and year.
- Filtered observations to the 2005–2024 period.
- Calculated country-specific Pearson correlations using complete paired observations.
- Developed an interactive dashboard for exploring and comparing economic indicators.

## Dashboard Features

- Selection of up to five countries at a time.
- Adjustable year range and economic variables.
- Reactive summary statistics.
- Country-specific time-series visualizations.
- Animated inflation and youth unemployment scatter plot.
- Pearson correlation table.
- Dynamic interpretations of correlation strength and direction.

## Selected Findings

The following Pearson correlations compare selected economies from 2014 to 2024.

| Country | Youth Unemployment vs. Inflation | Youth Unemployment vs. Internet Access |
|---|---:|---:|
| Germany | -0.576 | -0.377 |
| United States | -0.549 | -0.530 |
| South Korea | -0.399 | -0.410 |
| Japan | 0.021 | 0.121 |

The relationship between inflation and youth unemployment was not consistent across countries. Germany and the United States showed relatively strong negative correlations, while Japan showed almost no linear relationship during the selected period.

Internet access also showed varying relationships with youth unemployment, suggesting that digital connectivity may be useful as a contextual economic indicator.

These findings describe statistical associations rather than causal relationships.

## Project Development

### Phase 1 — March 2026

Developed an initial Shiny application focused on five countries, with adjustable year ranges, time-series plots, and correlation analysis.

### Phase 2 — March 2026

Expanded the application into an interactive dashboard with broader country selection, reactive summary statistics, animated visualizations, and correlation interpretations.

### Lawrence University Datathon — May 2026

Built on the collaborative classroom project to develop an individual data storytelling presentation focused on youth unemployment and the economic conditions young people face.

The presentation earned first runner-up at the 2026 Lawrence University Datathon.

### Portfolio Improvements — December 2026

Revisited the dashboard to improve its statistical interpretations, handling of incomplete data, and animated visualization.

The original classroom scripts were preserved separately from the updated application.

## Running the Dashboard

1. Clone or download this repository.
2. Open the project in RStudio or Posit Cloud.
3. Install the required R packages:

       install.packages(c(
         "tidyverse",
         "rvest",
         "shiny",
         "shinydashboard",
         "plotly"
       ))

4. Open app.R or run the following from the project directory:

       shiny::runApp("app.R")

The updated dashboard was tested in Posit Cloud.

## Main Project Files

| File | Description |
|---|---|
| app.R | Updated portfolio dashboard |
| phase1_app.R | Original classroom application |
| phase2_app.R | Expanded collaborative classroom dashboard |
| class_project_report.pdf | Original project report |
| class_project_report.qmd | Quarto source and individual reflections |
| aged_15_24_unemployment_rate_percent.csv | Youth unemployment data |
| inflation_annual_percent.csv | Inflation data |
| internet_users.csv | Internet access data |

The repository also includes the Datathon presentation, dashboard screenshots, and award photograph.

## Limitations

- Correlation does not imply causation.
- Data availability varies across countries and years.
- Countries without paired observations for a given year do not appear in that year's scatter plot.
- Correlations require at least three complete paired observations and variation in both selected variables. Small samples should still be interpreted cautiously.
- Dashboard averages are not population-weighted.
- Factors such as education, automation, labor policies, and other economic conditions are not directly included in the analysis.

## Datathon Presentation

Building upon the original collaborative classroom project, I independently continued its development and presented my methodology, interactive dashboard, and key findings at the 2026 Lawrence University Datathon.

[View the Datathon Presentation (PDF)](LU%20DataThon%202026.pdf)

## Recognition

I earned **1st Runner-Up at the 2026 Lawrence University Datathon** for my independent continuation of this project, demonstrating my ability to analyze global datasets, develop interactive visualizations, and communicate meaningful findings.

<p align="center">
  <img src="1st%20Runner%20Up%20Datathon%202026.JPEG" alt="Lawrence University Datathon 2026 Award Photograph" width="600">
</p>

<p align="center">
  <em>Receiving the 1st Runner-Up award at the 2026 Lawrence University Datathon.</em>
</p>

## Challenges and Lessons Learned

One of the biggest challenges was working with incomplete economic data. Some countries had insufficient observations to calculate meaningful correlations, which initially caused errors in the dashboard's interpretation section.

This project helped me become more comfortable with data wrangling, joining datasets, reactive programming, and statistical analysis in R. I also learned how important it is to consider data availability when designing interactive visualizations.

While revisiting the project for my portfolio, I encountered an animation issue where country identities were not consistently maintained across years. Switching to a Shiny-controlled animation allowed each year to be displayed independently without filling in missing observations.

This experience reinforced the importance of accurately representing data rather than prioritizing visual appearance alone.

## Contributors

### Acree Tejada

Contributed to the original data wrangling, dataset integration, correlation calculations, reactive programming, dashboard layout, and visualizations.

Independently developed and presented Graduating Into Uncertainty at the Lawrence University Datathon and revisited the application for portfolio improvements.

### Anwar Gafar

Collaborated on the original classroom project, including the integration of internet access data, application planning, dashboard design, summary statistics, and correlation outputs.

## AI Assistance

Claude was used during the original classroom project for brainstorming, debugging, and understanding unfamiliar R functions.

ChatGPT was later used to assist with repository documentation, statistical interpretation improvements, Git troubleshooting, and dashboard debugging. Proposed application changes were reviewed and tested in Posit Cloud.

## Academic Context

Lawrence University

Data Scientific Programming — Winter 2026

Lawrence University Datathon — May 2026
