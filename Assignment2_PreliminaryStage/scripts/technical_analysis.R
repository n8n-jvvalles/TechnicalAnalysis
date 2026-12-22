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