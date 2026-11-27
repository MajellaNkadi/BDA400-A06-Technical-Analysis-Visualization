# Technical Analysis using R – Visualization Phase

**Student:** Majella Nkadi
**Course:** BDA400 – Data Science Tools and Techniques
**Assignment:** Assignment 6 – Technical Analysis using R, Visualization Phase (15%)
**Repository:** https://github.com/MajellaNkadi/BDA400-A06-Technical-Analysis-Visualization

## Project Description
An interactive portfolio dashboard built with **R Shiny**, **ggplot2** and **quantmod**. It fetches historical stock data from **Yahoo Finance** (with CSV upload and built-in sample data as fallbacks), shows it as a **candlestick, line or area chart**, overlays **Moving Averages, RSI and MACD** that can each be switched on and off, applies **trading rules** (MA crossover, RSI levels, or MA crossover confirmed by RSI) with adjustable parameters, and annotates **Buy/Sell signals** directly on the chart bars.

## How to Run
1. Open `app.R` in RStudio / Posit Cloud.
2. Click **Run App** (or run `shiny::runApp()` in the folder). Missing packages install automatically.
3. Enter symbols (e.g. `AAPL, MSFT`), choose a date range and time frame, then click **Fetch / Refresh Data**.

## Code Sections (in app.R)
| Section | Task |
|---|---|
| Step 1 | Data source, package install/load, `getSymbols()` fetch with error handling and fallbacks |
| Step 2 | Shiny UI skeleton, interactive widgets (date range, time frame, chart type), ggplot2 chart |
| Step 3 | Assignment 5 indicators (SMA, RSI, MACD) as overlays/panels with on/off toggles |
| Step 4 | Trading rules (Buy/Sell/Hold), signal annotations, signal table and KPIs |

## Features
- Indicators and crossover rules use my own Assignment 5 base-R functions (`sma`, `ema`, `macd`, `rsi`, `crossover`, `crossunder`) – see https://github.com/MajellaNkadi/BDA400-A05-Technical-Analysis
- Multiple symbols, three data sources, missing-data handling (`na.omit`, `tryCatch`)
- Daily / Weekly / Monthly time frames (`to.weekly`, `to.monthly`)
- Customizable MA periods, RSI period and RSI buy/sell levels
- Buy ▲ / Sell ▼ markers and labels on the chart, optional Buy/Sell/Hold label per bar
