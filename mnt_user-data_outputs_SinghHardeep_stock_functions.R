# BDA400 Assignment 2 - Hardeep Singh
# Creates one data frame per symbol in the workspace, named SYMBOL_df.

library(quantmod)

load_stock_data <- function(portfolio_file = "portfolio.txt") {
  symbols <- trimws(scan(portfolio_file, what = "", sep = "\n", quiet = TRUE))
  symbols <- symbols[symbols != ""]
  loaded  <- character(0)

  for (i in seq_along(symbols)) {
    sym <- symbols[i]
    raw <- tryCatch(
      getSymbols(sym, src = "yahoo", from = "2025-01-01", auto.assign = FALSE),
      error = function(e) NULL
    )
    if (is.null(raw)) {
      cat(sprintf("[%d/%d] %s: download failed\n", i, length(symbols), sym))
      next
    }
    df <- data.frame(Date = index(raw), coredata(raw))
    colnames(df) <- c("Date", "Open", "High", "Low", "Close", "Volume", "Adjusted")
    assign(paste0(sym, "_df"), df, envir = .GlobalEnv)
    loaded <- c(loaded, sym)
    cat(sprintf("[%d/%d] %s: %d rows stored as %s_df\n", i, length(symbols), sym, nrow(df), sym))
  }
  invisible(loaded)
}

# Moving average written with base R only (stats::filter, trailing window)
calculate_statistics <- function(df, n = 15) {
  close <- df$Close
  ma    <- as.numeric(stats::filter(close, rep(1 / n, n), sides = 1))
  nearest5 <- table(round(close / 5) * 5)       # mode of prices rounded to the nearest $5

  list(
    mean          = mean(close),
    median        = median(close),
    mode          = as.numeric(names(nearest5)[which.max(nearest5)]),
    sd            = sd(close),
    moving_avg    = ma,
    daily_returns = diff(close) / head(close, -1)
  )
}
