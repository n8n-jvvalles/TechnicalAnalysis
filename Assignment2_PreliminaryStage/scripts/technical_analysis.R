library(quantmod)

load_stock_data <- function(
    portfolio_file = "Assignment2_PreliminaryStage/data/portfolio.txt",
    from = Sys.Date() - 365,
    to = Sys.Date()
) {
  if (!file.exists(portfolio_file)) {
    stop("Portfolio file not found: ", portfolio_file)
  }
  
  symbols <- readLines(portfolio_file, warn = FALSE)
  symbols <- trimws(symbols)
  symbols <- symbols[nzchar(symbols)]
  
  stock_list <- list()
  
  for (sym in symbols) {
    message("Loading data for: ", sym)
    tryCatch({
      xts_data <- getSymbols(
        sym,
        src = "yahoo",
        from = from,
        to = to,
        auto.assign = FALSE
      )
      
      if (is.null(xts_data) || nrow(xts_data) == 0) {
        warning("No data returned for ", sym)
        next
      }
      
      df <- data.frame(
        Date = index(xts_data),
        coredata(xts_data),
        check.names = FALSE
      )
      
      names(df) <- gsub(paste0("^", sym, "\\."), "", names(df))
      names(df)[1] <- "Date"
      
      assign(sym, df, envir = .GlobalEnv)
      stock_list[[sym]] <- df
      
    }, error = function(e) {
      warning("Error loading ", sym, ": ", conditionMessage(e))
    })
  }
  
  return(stock_list)
}
# Helper: statistical mode for numeric vectors
get_mode <- function(x, na.rm = TRUE, digits = 2) {
  if (na.rm) x <- x[!is.na(x)]
  x <- round(x, digits)
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

# Calculate basic statistics and 20-day moving average for one stock data frame
calculate_statistics <- function(stock_df, symbol = "Stock", ma_period = 20) {
  if (!is.data.frame(stock_df) || nrow(stock_df) == 0) {
    stop("stock_df must be a non-empty data frame")
  }
  
  price_col <- if ("Close" %in% names(stock_df)) "Close" else names(stock_df)[ncol(stock_df)]
  prices <- stock_df[[price_col]]
  
  # Moving average (20-day SMA on Close price)
  ma_values <- TTR::SMA(prices, n = ma_period)
  latest_ma <- tail(na.omit(ma_values), 1)
  mean_ma <- mean(ma_values, na.rm = TRUE)
  
  stats_df <- data.frame(
    Symbol = symbol,
    Observations = nrow(stock_df),
    Price_Column = price_col,
    Mean = mean(prices, na.rm = TRUE),
    Mode = get_mode(prices, na.rm = TRUE, digits = 2),
    Median = median(prices, na.rm = TRUE),
    SD = sd(prices, na.rm = TRUE),
    MA_Period = ma_period,
    Latest_MA = ifelse(length(latest_ma) == 0, NA, as.numeric(latest_ma)),
    Mean_MA = mean_ma,
    stringsAsFactors = FALSE
  )
  
  return(stats_df)
}

# Calculate statistics for all loaded stocks and return a combined data frame
calculate_all_statistics <- function(stock_list, ma_period = 20) {
  results <- lapply(names(stock_list), function(sym) {
    calculate_statistics(stock_list[[sym]], symbol = sym, ma_period = ma_period)
  })
  combined <- do.call(rbind, results)
  rownames(combined) <- NULL
  return(combined)
}
# ------------------------------------------------------------
# Display utilities
# ------------------------------------------------------------

# Display one stock's data in multiple presentation formats
display_stock_data <- function(stock_df, symbol = "Stock") {
  cat("\n====================================================\n")
  cat("Stock Data Display:", symbol, "\n")
  cat("====================================================\n")
  
  cat("\n1. Structure / Columns:\n")
  print(names(stock_df))
  
  cat("\n2. First 5 rows (Recent market view):\n")
  print(head(stock_df, 5))
  
  cat("\n3. Last 5 rows:\n")
  print(tail(stock_df, 5))
  
  cat("\n4. Summary Statistics (Close price):\n")
  if ("Close" %in% names(stock_df)) {
    print(summary(stock_df$Close))
  } else {
    print(summary(stock_df))
  }
  
  cat("\n5. Dimensions:\n")
  cat("Rows:", nrow(stock_df), " Columns:", ncol(stock_df), "\n")
  
  invisible(stock_df)
}

# Display all stocks in a list using display_stock_data()
display_all_stocks <- function(stock_list) {
  for (sym in names(stock_list)) {
    display_stock_data(stock_list[[sym]], symbol = sym)
  }
}

# Plot price with 20-day SMA and volume for one stock
plot_stock_analysis <- function(stock_df, symbol = "Stock", ma_period = 20) {
  if (!all(c("Date", "Close") %in% names(stock_df))) {
    stop("stock_df must contain Date and Close columns")
  }
  
  dates <- as.Date(stock_df$Date)
  close_prices <- stock_df$Close
  sma_values <- TTR::SMA(close_prices, n = ma_period)
  
  # Two-panel layout: price+SMA on top, volume below
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par))
  
  par(mfrow = c(2, 1), mar = c(4, 4, 3, 2))
  
  # Price and SMA chart
  plot(
    dates, close_prices,
    type = "l",
    col = "steelblue",
    lwd = 1.5,
    xlab = "Date",
    ylab = "Price (USD)",
    main = paste(symbol, "- Close Price and", ma_period, "Day SMA")
  )
  lines(dates, sma_values, col = "darkorange", lwd = 2)
  legend(
    "topleft",
    legend = c("Close", paste0(ma_period, "-Day SMA")),
    col = c("steelblue", "darkorange"),
    lty = 1, lwd = 2, bty = "n"
  )
  grid()
  
  # Volume chart if available
  if ("Volume" %in% names(stock_df)) {
    barplot(
      stock_df$Volume,
      col = "grey70",
      border = NA,
      names.arg = rep("", length(dates)),
      xlab = "Date",
      ylab = "Volume",
      main = paste(symbol, "- Trading Volume")
    )
  } else {
    plot.new()
    title(main = paste(symbol, "- Volume data not available"))
  }
}

# Plot all stocks
plot_all_stocks <- function(stock_list, ma_period = 20) {
  for (sym in names(stock_list)) {
    plot_stock_analysis(stock_list[[sym]], symbol = sym, ma_period = ma_period)
  }
}