# Assignment 6 – Technical Analysis using R, Visualization Phase

**Name:** [Your Name]
**Course:** BDA400 – Data Science Tools and Techniques
**Assignment title:** Technical Analysis using R, Visualization Phase
**Repository link:** [https://github.com/your-username/TechnicalAnalysis](https://github.com/your-username/TechnicalAnalysis)

## Project description

An interactive portfolio dashboard built with R Shiny. It downloads historical stock data from Yahoo Finance (quantmod), and visualizes it with ggplot2 as a line, area or candlestick chart over a user-selected date range and time frame (daily, weekly, monthly). Moving averages, RSI and MACD can be toggled on and off. A moving average crossover rule (customizable short/long periods) generates Buy, Sell and Hold signals, and Buy/Sell signals are annotated directly on the price chart.

## Files

- `app.R` – full Shiny app, organized by assignment steps (1: data collection, 2: visualization, 3: indicator overlays, 4: trading rules and annotations)

## How to run

```r
install.packages(c("shiny", "ggplot2", "quantmod"))
shiny::runApp("app.R")
```
