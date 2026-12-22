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