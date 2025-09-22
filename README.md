# Retail Sales Dashboard - Enhanced Version

This is a Shiny dashboard project showcasing retail sales analytics with interactive charts, enhanced summary tables, and sales predictions.

## Features
- Interactive charts: line, area, bar, pie
- Enhanced summary tables:
  - Total Sales & Profit
  - % of Sales and Profit share
  - Year-over-Year absolute and % changes
- Top N subcategory selection
- Monthly/Yearly aggregation
- Sales prediction using ARIMA and Prophet
- Download filtered data and summary tables

## Tech Stack
- R, Shiny, Plotly, dplyr, lubridate, forecast, prophet

## How to Run
```R
# Install dependencies
install.packages(c("shiny","plotly","dplyr","lubridate","forecast","prophet"))

# Run the app
shiny::runApp("R/app.R")
```
