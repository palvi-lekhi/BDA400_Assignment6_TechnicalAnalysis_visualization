# =====================================================================
# BDA400 - Assignment 6: Technical Analysis using R (Visualization Phase)
# Portfolio dashboard built with R Shiny, ggplot2 and quantmod
# =====================================================================

# ---------------------------------------------------------------------
# STEP 1: Data collection and setup
# ---------------------------------------------------------------------
# Install once (uncomment if needed):
# install.packages(c("shiny", "ggplot2", "quantmod"))
library(shiny)
library(ggplot2)
library(quantmod)   # getSymbols() from Yahoo Finance + TTR indicators (SMA, RSI, MACD)

# Fetch historical data from Yahoo Finance with error handling.
# Returns NULL (instead of crashing the app) on a bad symbol or no connection.
load_stock_data <- function(symbol, from, to) {
  tryCatch({
    x <- suppressWarnings(
      getSymbols(symbol, src = "yahoo", from = from, to = to, auto.assign = FALSE)
    )
    x <- na.omit(x[, 1:5])                      # keep Open, High, Low, Close, Volume
    if (NROW(x) < 2) stop("Not enough data returned")
    colnames(x) <- c("Open", "High", "Low", "Close", "Volume")
    x
  }, error = function(e) NULL)
}

# Convert daily data to weekly / monthly bars
change_time_frame <- function(x, time_frame) {
  out <- switch(time_frame,
                "Daily"   = x,
                "Weekly"  = to.weekly(x),
                "Monthly" = to.monthly(x))
  out <- out[, 1:5]
  colnames(out) <- c("Open", "High", "Low", "Close", "Volume")
  out
}

# ---------------------------------------------------------------------
# STEP 4 (helper): Moving average crossover trading rule
#   short MA crosses ABOVE long MA -> "Buy"
#   short MA crosses BELOW long MA -> "Sell"
#   otherwise                      -> "Hold"
# ---------------------------------------------------------------------
generate_signals <- function(short_ma, long_ma) {
  n <- length(short_ma)
  signals <- rep("Hold", n)
  if (n >= 2) {
    now  <- 2:n
    prev <- 1:(n - 1)
    buy  <- which(short_ma[now] > long_ma[now] & short_ma[prev] <= long_ma[prev]) + 1
    sell <- which(short_ma[now] < long_ma[now] & short_ma[prev] >= long_ma[prev]) + 1
    signals[buy]  <- "Buy"    # which() skips NA values from the MA warm-up period
    signals[sell] <- "Sell"
  }
  signals
}

# ---------------------------------------------------------------------
# STEP 2: Shiny UI (widgets)
# ---------------------------------------------------------------------
ui <- fluidPage(
  titlePanel("Portfolio Dashboard - Technical Analysis"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      textInput("symbol", "Stock Symbol:", value = "AAPL"),
      dateRangeInput("date_range", "Select Date Range:",
                     start = "2023-01-01", end = "2023-07-01"),
      selectInput("time_frame", "Select Time Frame:",
                  choices = c("Daily", "Weekly", "Monthly")),
      radioButtons("chart_type", "Chart Type:",
                   choices = c("Line", "Area", "Candlestick")),
      # STEP 3: toggles for the indicator overlays
      checkboxGroupInput("technical_indicators", "Technical Indicators:",
                         choices = c("Moving Averages", "RSI", "MACD"),
                         selected = "Moving Averages"),
      hr(),
      h5("Trading rule (MA crossover)"),
      numericInput("short_n", "Short MA period:", value = 20, min = 2, max = 200),
      numericInput("long_n",  "Long MA period:",  value = 50, min = 3, max = 400),
      checkboxInput("show_signals", "Annotate Buy/Sell signals", value = TRUE),
      helpText("Tip: with short time ranges or Monthly bars, use smaller MA periods.")
    ),
    mainPanel(
      width = 9,
      plotOutput("stock_chart", height = "450px"),
      conditionalPanel("input.technical_indicators.indexOf('RSI') > -1",
                       plotOutput("rsi_chart", height = "200px")),
      conditionalPanel("input.technical_indicators.indexOf('MACD') > -1",
                       plotOutput("macd_chart", height = "220px")),
      h4("Latest signals"),
      tableOutput("signal_table")
    )
  )
)

# ---------------------------------------------------------------------
# Server logic
# ---------------------------------------------------------------------
server <- function(input, output) {

  # Reactive: download extra history before the chosen start date so the
  # moving averages / RSI / MACD are already "warmed up" when the chart begins.
  analysis <- reactive({
    req(input$symbol, input$date_range)
    validate(need(input$short_n < input$long_n,
                  "Short MA period must be smaller than long MA period."))

    raw <- load_stock_data(toupper(trimws(input$symbol)),
                           from = input$date_range[1] - 600,
                           to   = input$date_range[2])
    validate(need(!is.null(raw),
                  "Could not load data. Check the symbol and your internet connection."))

    x  <- change_time_frame(raw, input$time_frame)
    cl <- as.numeric(Cl(x))

    df <- data.frame(Date = index(x), coredata(x))
    df$ShortMA <- as.numeric(SMA(cl, n = input$short_n))
    df$LongMA  <- as.numeric(SMA(cl, n = input$long_n))
    df$RSI     <- as.numeric(RSI(cl, n = 14))
    if (length(cl) > 35) {                      # MACD needs ~35 observations
      m <- MACD(cl, nFast = 12, nSlow = 26, nSig = 9)
      df$MACD   <- m[, "macd"]
      df$Signal <- m[, "signal"]
      df$Hist   <- df$MACD - df$Signal
    } else {
      df$MACD <- df$Signal <- df$Hist <- NA_real_
    }
    df$TradeSignal <- generate_signals(df$ShortMA, df$LongMA)

    # Filter to the date range requested by the user
    df <- df[df$Date >= input$date_range[1] & df$Date <= input$date_range[2], ]
    validate(need(nrow(df) > 1, "No data in the selected date range."))
    df
  })

  # ---- Main price chart (Step 2 + Step 3 + Step 4) --------------------
  output$stock_chart <- renderPlot({
    df <- analysis()
    p <- ggplot(df, aes(x = Date))

    # Chart type chosen by the user
    if (input$chart_type == "Line") {
      p <- p + geom_line(aes(y = Close), color = "steelblue", linewidth = 0.8)
    } else if (input$chart_type == "Area") {
      p <- p + geom_area(aes(y = Close), fill = "steelblue", alpha = 0.3) +
        geom_line(aes(y = Close), color = "steelblue")
    } else {
      df$Up <- df$Close >= df$Open
      p <- ggplot(df, aes(x = Date)) +
        geom_linerange(aes(ymin = Low, ymax = High, color = Up)) +
        geom_linerange(aes(ymin = pmin(Open, Close), ymax = pmax(Open, Close),
                           color = Up), linewidth = 2) +
        scale_color_manual(values = c("TRUE" = "darkgreen", "FALSE" = "red"),
                           guide = "none")
    }

    # Overlay: moving averages (toggle)
    if ("Moving Averages" %in% input$technical_indicators) {
      p <- p +
        geom_line(aes(y = ShortMA, linetype = "Short MA"), color = "orange", na.rm = TRUE) +
        geom_line(aes(y = LongMA,  linetype = "Long MA"),  color = "purple", na.rm = TRUE) +
        scale_linetype_manual(name = "", values = c("Short MA" = "solid", "Long MA" = "dashed"))
    }

    # Annotations: Buy / Sell markers + labels on the bars
    if (isTRUE(input$show_signals)) {
      sig <- df[df$TradeSignal != "Hold", ]
      if (nrow(sig) > 0) {
        p <- p +
          geom_point(data = sig, aes(y = Close, shape = TradeSignal, fill = TradeSignal),
                     size = 4, color = "black") +
          scale_shape_manual(name = "Signal", values = c(Buy = 24, Sell = 25)) +
          scale_fill_manual(name = "Signal", values = c(Buy = "green3", Sell = "red")) +
          geom_text(data = sig, aes(y = Close, label = TradeSignal),
                    vjust = ifelse(sig$TradeSignal == "Buy", 2.2, -1.2),
                    color = "blue", size = 3.5)
      }
    }

    p + labs(title = paste(toupper(input$symbol), "-", input$time_frame, "prices"),
             x = NULL, y = "Price (USD)") +
      theme_minimal(base_size = 13)
  })

  # ---- RSI panel -------------------------------------------------------
  output$rsi_chart <- renderPlot({
    df <- analysis()
    ggplot(df, aes(Date, RSI)) +
      geom_hline(yintercept = c(30, 70), linetype = "dashed", color = "red") +
      geom_line(color = "darkorange", na.rm = TRUE) +
      ylim(0, 100) + labs(title = "RSI (14)", x = NULL, y = "RSI") +
      theme_minimal(base_size = 12)
  })

  # ---- MACD panel ------------------------------------------------------
  output$macd_chart <- renderPlot({
    df <- analysis()
    ggplot(df, aes(Date)) +
      geom_col(aes(y = Hist), fill = "grey60", na.rm = TRUE) +
      geom_line(aes(y = MACD,   color = "MACD"),   na.rm = TRUE) +
      geom_line(aes(y = Signal, color = "Signal"), na.rm = TRUE) +
      scale_color_manual(name = "", values = c(MACD = "blue", Signal = "red")) +
      labs(title = "MACD (12, 26, 9)", x = NULL, y = NULL) +
      theme_minimal(base_size = 12)
  })

  # ---- Table of the most recent Buy / Sell signals --------------------
  output$signal_table <- renderTable({
    df <- analysis()
    sig <- df[df$TradeSignal != "Hold", c("Date", "Close", "TradeSignal")]
    sig$Date <- format(sig$Date)
    if (nrow(sig) == 0) return(data.frame(Message = "No crossovers in this range."))
    tail(sig, 10)
  })
}

shinyApp(ui, server)
