# =============================================================================
# BDA400 Assignment 6 - Technical Analysis using R, Visualization Phase
# Student : Majella Nkadi
# File    : app.R   (run with: shiny::runApp()  or click "Run App" in RStudio)
# Purpose : Interactive portfolio dashboard - fetch stock data, visualize it as
#           line / candlestick / area charts, overlay technical indicators that
#           can be switched on/off, apply trading rules and annotate signals.
# =============================================================================


# =============================================================================
# STEP 1: DATA COLLECTION AND SETUP
# =============================================================================

# ---- 1a. Install and load necessary packages --------------------------------
required_packages <- c("shiny", "ggplot2", "quantmod")
for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
}
library(shiny)     # dashboard framework
library(ggplot2)   # charts
library(quantmod)  # getSymbols(), SMA(), RSI(), MACD(), to.weekly(), to.monthly()

# ---- 1b. Choose a data source -----------------------------------------------
# Primary source : Yahoo Finance (src = "yahoo")
# Fallback source: Uploaded CSV (Date, Open, High, Low, Close, Volume)
# Last resort    : Built-in sample data so the app never crashes offline.

# ---- 1c. Default parameters (as in the instructions) -------------------------
stock_symbol <- "AAPL"
start_date   <- "2023-01-01"
end_date     <- "2023-07-01"

# ---- 1d. Fetch historical stock data with error handling ---------------------
fetch_stock <- function(symbol, from, to) {
  result <- tryCatch(
    suppressWarnings(getSymbols(symbol, src = "yahoo", from = from, to = to,
                                auto.assign = FALSE)),
    error = function(e) NULL
  )
  if (is.null(result) || NROW(result) == 0) return(NULL)
  colnames(result) <- c("Open", "High", "Low", "Close", "Volume", "Adjusted")
  result <- na.omit(result)                      # handle missing rows
  result
}

read_stock_csv <- function(path) {
  df <- read.csv(path, stringsAsFactors = FALSE)
  names(df) <- tools::toTitleCase(tolower(names(df)))
  need <- c("Date", "Open", "High", "Low", "Close")
  if (!all(need %in% names(df))) stop("CSV needs columns: Date, Open, High, Low, Close (Volume optional)")
  if (!"Volume" %in% names(df)) df$Volume <- 0
  x <- xts(df[, c("Open", "High", "Low", "Close", "Volume")], order.by = as.Date(df$Date))
  na.omit(x)
}

sample_stock <- function(from, to) {               # offline fallback
  set.seed(400)
  d <- seq(as.Date(from), as.Date(to), by = "day")
  d <- d[!weekdays(d) %in% c("Saturday", "Sunday")]
  cl <- 150 * cumprod(1 + rnorm(length(d), 0.0005, 0.015))
  op <- c(cl[1], head(cl, -1))
  hi <- pmax(op, cl) * (1 + runif(length(d), 0, 0.01))
  lo <- pmin(op, cl) * (1 - runif(length(d), 0, 0.01))
  xts(data.frame(Open = op, High = hi, Low = lo, Close = cl,
                 Volume = round(runif(length(d), 5e7, 1e8))), order.by = d)
}

# Initial fetch (as required by Step 1)
stock_data <- fetch_stock(stock_symbol, start_date, end_date)


# =============================================================================
# Helper: technical indicators and trading rules
# (quantmod/TTR versions; same logic as my Assignment 5 base-R functions)
# =============================================================================

change_time_frame <- function(x, tf) {
  ohlcv <- x[, c("Open", "High", "Low", "Close", "Volume")]
  out <- switch(tf,
                "Daily"   = ohlcv,
                "Weekly"  = to.weekly(ohlcv,  indexAt = "endof", OHLC = TRUE),
                "Monthly" = to.monthly(ohlcv, indexAt = "endof", OHLC = TRUE))
  colnames(out) <- c("Open", "High", "Low", "Close", "Volume")
  out
}

safe_ind <- function(expr, n) {                    # NA instead of error if too few bars
  tryCatch(as.numeric(expr), error = function(e) rep(NA_real_, n))
}

build_frame <- function(x, short_n, long_n, rsi_n, buy_rsi, sell_rsi, rule) {
  n  <- NROW(x)
  df <- data.frame(Date = as.Date(index(x)), coredata(x))
  df$ShortMA <- safe_ind(SMA(Cl(x), n = short_n), n)
  df$LongMA  <- safe_ind(SMA(Cl(x), n = long_n),  n)
  df$RSI     <- safe_ind(RSI(Cl(x), n = rsi_n),   n)
  m <- tryCatch(MACD(Cl(x), nFast = 12, nSlow = 26, nSig = 9, maType = "EMA"),
                error = function(e) NULL)
  df$MACD   <- if (is.null(m)) NA else as.numeric(m[, "macd"])
  df$Signal <- if (is.null(m)) NA else as.numeric(m[, "signal"])
  df$Hist   <- df$MACD - df$Signal

  # ---- STEP 4: Trading rules ------------------------------------------------
  # Rule 1 (from instructions): MA crossover
  #   short MA crosses ABOVE long MA -> Buy ; crosses BELOW -> Sell ; else Hold
  prev_s <- c(NA, head(df$ShortMA, -1)); prev_l <- c(NA, head(df$LongMA, -1))
  ma_buy  <- !is.na(prev_s) & !is.na(df$LongMA) & df$ShortMA > df$LongMA & prev_s <= prev_l
  ma_sell <- !is.na(prev_s) & !is.na(df$LongMA) & df$ShortMA < df$LongMA & prev_s >= prev_l
  ma_buy[is.na(ma_buy)] <- FALSE; ma_sell[is.na(ma_sell)] <- FALSE   # NA-safe
  # Rule 2: RSI filter (oversold / overbought)
  rsi_ok_buy  <- !is.na(df$RSI) & df$RSI < sell_rsi       # not overbought
  rsi_ok_sell <- !is.na(df$RSI) & df$RSI > buy_rsi        # not oversold
  rsi_ok_buy[is.na(rsi_ok_buy)] <- FALSE; rsi_ok_sell[is.na(rsi_ok_sell)] <- FALSE
  rsi_buy  <- !is.na(df$RSI) & df$RSI <  buy_rsi  & c(NA, head(df$RSI, -1)) >= buy_rsi
  rsi_sell <- !is.na(df$RSI) & df$RSI >  sell_rsi & c(NA, head(df$RSI, -1)) <= sell_rsi
  rsi_buy[is.na(rsi_buy)] <- FALSE; rsi_sell[is.na(rsi_sell)] <- FALSE

  df$Trade <- "Hold"
  if (rule == "MA Crossover") {
    df$Trade[ma_buy] <- "Buy"; df$Trade[ma_sell] <- "Sell"
  } else if (rule == "RSI Levels") {
    df$Trade[rsi_buy] <- "Buy"; df$Trade[rsi_sell] <- "Sell"
  } else {                                           # MA Crossover confirmed by RSI
    df$Trade[ma_buy & rsi_ok_buy] <- "Buy"; df$Trade[ma_sell & rsi_ok_sell] <- "Sell"
  }
  # Trend state (instruction formula): Buy if short > long, Sell if short < long
  df$State <- ifelse(df$ShortMA > df$LongMA, "Buy",
                     ifelse(df$ShortMA < df$LongMA, "Sell", "Hold"))
  df
}


# =============================================================================
# STEP 2: VISUALIZING STOCK DATA - Shiny app skeleton (UI)
# =============================================================================

ui <- fluidPage(
  tags$head(tags$style(HTML("
    body { background:#f7f9fc; } .well { background:#ffffff; }
    h2 { color:#1f3b73; } .kpi { font-size:15px; margin:4px 0; }"))),
  titlePanel("Portfolio Dashboard - Technical Analysis (Majella Nkadi)"),
  sidebarLayout(
    sidebarPanel(width = 3,
      h4("1. Data"),
      textInput("symbol", "Stock Symbol(s) (comma-separated):", value = "AAPL, MSFT"),
      uiOutput("symbol_picker"),
      radioButtons("source", "Data Source:",
                   c("Yahoo Finance", "Upload CSV", "Sample Data"), inline = FALSE),
      conditionalPanel("input.source == 'Upload CSV'",
                       fileInput("csv", "CSV (Date, Open, High, Low, Close, Volume)", accept = ".csv")),
      dateRangeInput("date_range", "Select Date Range:", start = "2023-01-01", end = "2023-07-01"),
      selectInput("time_frame", "Select Time Frame:", choices = c("Daily", "Weekly", "Monthly")),
      actionButton("fetch", "Fetch / Refresh Data", class = "btn-primary"),
      hr(),
      h4("2. Chart"),
      selectInput("chart_type", "Chart Type:", c("Candlestick", "Line", "Area")),
      h4("3. Technical Indicators (on/off)"),
      checkboxGroupInput("technical_indicators", NULL,
                         choices = c("Moving Averages", "RSI", "MACD"),
                         selected = c("Moving Averages")),
      sliderInput("short_n", "Short MA period:", 5, 50, 20),
      sliderInput("long_n",  "Long MA period:",  20, 200, 50),
      sliderInput("rsi_n",   "RSI period:", 5, 30, 14),
      h4("4. Trading Rules"),
      selectInput("rule", "Rule:", c("MA Crossover", "RSI Levels", "MA Crossover + RSI Filter")),
      sliderInput("rsi_levels", "RSI Buy / Sell levels:", 0, 100, c(30, 70)),
      checkboxInput("show_signals", "Annotate Buy/Sell signals on chart", TRUE),
      checkboxInput("show_state", "Also label every bar with Buy/Sell/Hold state", FALSE)
    ),
    mainPanel(width = 9,
      uiOutput("status"),
      fluidRow(column(3, uiOutput("kpi_last")), column(3, uiOutput("kpi_chg")),
               column(3, uiOutput("kpi_sig")),  column(3, uiOutput("kpi_count"))),
      plotOutput("stock_chart", height = "460px"),
      conditionalPanel("input.technical_indicators.indexOf('RSI') > -1",
                       plotOutput("rsi_chart", height = "180px")),
      conditionalPanel("input.technical_indicators.indexOf('MACD') > -1",
                       plotOutput("macd_chart", height = "200px")),
      h4("Trading Signals"),
      tableOutput("signal_table")
    )
  )
)


# =============================================================================
# SERVER
# =============================================================================

server <- function(input, output, session) {

  symbols <- reactive({
    s <- toupper(trimws(unlist(strsplit(input$symbol, ","))))
    s[s != ""]
  })
  output$symbol_picker <- renderUI({
    selectInput("active_symbol", "Show symbol:", choices = symbols())
  })

  # ---- Step 1: fetch data (reactive, with fallbacks) ------------------------
  raw_data <- eventReactive(list(input$fetch, input$active_symbol, input$source, input$csv), {
    req(input$date_range)
    from <- input$date_range[1]; to <- input$date_range[2]
    sym  <- if (is.null(input$active_symbol)) stock_symbol else input$active_symbol
    if (input$source == "Upload CSV") {
      req(input$csv)
      x <- tryCatch(read_stock_csv(input$csv$datapath), error = function(e) e)
      if (inherits(x, "error")) return(list(data = NULL, msg = conditionMessage(x), sym = "CSV"))
      return(list(data = x, msg = "Loaded uploaded CSV.", sym = "CSV"))
    }
    if (input$source == "Yahoo Finance") {
      x <- fetch_stock(sym, from, to)
      if (!is.null(x)) return(list(data = x, msg = paste("Loaded", sym, "from Yahoo Finance."), sym = sym))
      return(list(data = sample_stock(from, to), sym = sym,
                  msg = paste("Yahoo Finance unavailable for", sym, "- showing sample data.")))
    }
    list(data = sample_stock(from, to), msg = "Showing built-in sample data.", sym = "SAMPLE")
  }, ignoreNULL = FALSE)

  output$status <- renderUI({
    r <- raw_data()
    col <- if (is.null(r$data)) "#c0392b" else if (grepl("sample", r$msg)) "#b9770e" else "#1e8449"
    div(style = paste0("color:", col, "; font-weight:bold; margin-bottom:8px;"), r$msg)
  })

  # ---- Step 2: filter by date range and time frame --------------------------
  frame <- reactive({
    r <- raw_data(); req(r$data)
    x <- r$data
    filtered_data <- x[index(x) >= input$date_range[1] & index(x) <= input$date_range[2], ]
    validate(need(NROW(filtered_data) > 2, "Not enough data in the selected range."))
    filtered_data <- change_time_frame(filtered_data, input$time_frame)
    validate(need(input$short_n < input$long_n, "Short MA period must be smaller than Long MA period."))
    build_frame(filtered_data, input$short_n, input$long_n, input$rsi_n,
                input$rsi_levels[1], input$rsi_levels[2], input$rule)
  })

  # ---- KPI boxes ------------------------------------------------------------
  kpi <- function(label, value, color = "#1f3b73")
    div(class = "well", style = "padding:8px;",
        div(style = "color:#666;", label),
        div(style = paste0("font-size:20px;font-weight:bold;color:", color), value))
  output$kpi_last  <- renderUI(kpi("Last Close", sprintf("$%.2f", tail(frame()$Close, 1))))
  output$kpi_chg   <- renderUI({ d <- frame(); ch <- 100 * (tail(d$Close, 1) / d$Close[1] - 1)
                                 kpi("Change in Range", sprintf("%+.2f%%", ch), ifelse(ch >= 0, "#1e8449", "#c0392b")) })
  output$kpi_sig   <- renderUI({ d <- frame(); s <- d$Trade[d$Trade != "Hold"]
                                 kpi("Latest Signal", ifelse(length(s), tail(s, 1), "Hold")) })
  output$kpi_count <- renderUI({ d <- frame()
                                 kpi("Buy / Sell signals", paste(sum(d$Trade == "Buy"), "/", sum(d$Trade == "Sell"))) })

  # ---- Step 2 + 3 + 4: main price chart ------------------------------------
  output$stock_chart <- renderPlot({
    d <- frame()
    p <- ggplot(d, aes(x = Date))

    # Chart type
    if (input$chart_type == "Line") {
      p <- p + geom_line(aes(y = Close), color = "#1f3b73", linewidth = 0.8)
    } else if (input$chart_type == "Area") {
      p <- p + geom_area(aes(y = Close), fill = "#5dade2", alpha = 0.4) +
               geom_line(aes(y = Close), color = "#1f618d") +
               coord_cartesian(ylim = range(c(d$Low, d$High), na.rm = TRUE))
    } else {                                          # Candlestick
      d$Dir <- ifelse(d$Close >= d$Open, "Up", "Down")
      w <- as.numeric(median(diff(d$Date))) * 0.6
      p <- p + geom_segment(data = d, aes(xend = Date, y = Low, yend = High, color = Dir)) +
               geom_rect(data = d, aes(xmin = Date - w / 2, xmax = Date + w / 2,
                                       ymin = pmin(Open, Close), ymax = pmax(Open, Close), fill = Dir)) +
               scale_fill_manual(values = c(Up = "#27ae60", Down = "#e74c3c"), guide = "none") +
               scale_color_manual(values = c(Up = "#27ae60", Down = "#e74c3c"), guide = "none")
    }

    # Step 3: overlay Moving Averages (toggle)
    if ("Moving Averages" %in% input$technical_indicators) {
      ma <- rbind(data.frame(Date = d$Date, Value = d$ShortMA, Line = paste0("SMA ", input$short_n)),
                  data.frame(Date = d$Date, Value = d$LongMA,  Line = paste0("SMA ", input$long_n)))
      p <- p + geom_line(data = na.omit(ma), aes(y = Value, linetype = Line, group = Line),
                         color = c("#f39c12"), linewidth = 0.9) +
               scale_linetype_manual(values = c("solid", "dashed"), name = "Moving Averages")
    }

    # Step 4: annotate the bars with trading signals
    if (input$show_signals) {
      sig <- d[d$Trade != "Hold", ]
      if (nrow(sig)) {
        sig$y   <- ifelse(sig$Trade == "Buy", sig$Low * 0.985, sig$High * 1.015)
        sig$col <- ifelse(sig$Trade == "Buy", "#1e8449", "#c0392b")
        p <- p + geom_point(data = sig, aes(y = y), shape = ifelse(sig$Trade == "Buy", 24, 25),
                            fill = sig$col, color = sig$col, size = 3.5) +
                 geom_text(data = sig, aes(y = y, label = Trade), color = sig$col, fontface = "bold",
                           vjust = ifelse(sig$Trade == "Buy", 1.8, -1.2), size = 3.6)
      }
    }
    if (input$show_state) {
      st <- d[!is.na(d$State), ]
      p <- p + geom_text(data = st, aes(y = Close, label = State), vjust = 1.5,
                         color = "blue", size = 2.4)          # as in instruction example
    }

    p + labs(title = paste(raw_data()$sym, "-", input$chart_type, "chart (", input$time_frame, ")"),
             subtitle = paste("Rule:", input$rule), x = NULL, y = "Price (USD)") +
        theme_minimal(base_size = 13) + theme(legend.position = "top")
  })

  # ---- Step 3: RSI panel (toggle) ------------------------------------------
  output$rsi_chart <- renderPlot({
    d <- frame()
    ggplot(d, aes(Date, RSI)) +
      annotate("rect", xmin = min(d$Date), xmax = max(d$Date), ymin = input$rsi_levels[1],
               ymax = input$rsi_levels[2], fill = "#d6eaf8", alpha = 0.5) +
      geom_hline(yintercept = input$rsi_levels, linetype = "dashed", color = c("#1e8449", "#c0392b")) +
      geom_line(color = "#8e44ad", na.rm = TRUE) +
      coord_cartesian(ylim = c(0, 100)) +
      labs(title = paste0("RSI (", input$rsi_n, ")"), x = NULL, y = NULL) + theme_minimal()
  })

  # ---- Step 3: MACD panel (toggle) -----------------------------------------
  output$macd_chart <- renderPlot({
    d <- frame()
    ggplot(d, aes(Date)) +
      geom_col(aes(y = Hist, fill = Hist >= 0), na.rm = TRUE, show.legend = FALSE) +
      scale_fill_manual(values = c(`TRUE` = "#27ae60", `FALSE` = "#e74c3c")) +
      geom_line(aes(y = MACD, color = "MACD"), na.rm = TRUE) +
      geom_line(aes(y = Signal, color = "Signal"), na.rm = TRUE) +
      scale_color_manual(values = c(MACD = "#2471a3", Signal = "#f39c12"), name = NULL) +
      labs(title = "MACD (12, 26, 9)", x = NULL, y = NULL) + theme_minimal() +
      theme(legend.position = "top")
  })

  # ---- Signal table ---------------------------------------------------------
  output$signal_table <- renderTable({
    d <- frame(); s <- d[d$Trade != "Hold", c("Date", "Close", "ShortMA", "LongMA", "RSI", "Trade")]
    if (!nrow(s)) return(data.frame(Message = "No Buy/Sell signals in this range - Hold."))
    s$Date <- format(s$Date); s
  }, digits = 2)
}

shinyApp(ui, server)
