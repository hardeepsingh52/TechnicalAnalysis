# BDA400 Assignment 2 - Hardeep Singh - output
source("stock_functions.R")

symbols <- load_stock_data("portfolio.txt")

show_one <- function(sym) {
  df <- get(paste0(sym, "_df"))
  st <- calculate_statistics(df)
  cat("\n", sym, "\n", strrep("=", nchar(sym)), "\n", sep = "")
  cat(sprintf("%-8s %10.2f\n", "Mean",   st$mean))
  cat(sprintf("%-8s %10.2f\n", "Median", st$median))
  cat(sprintf("%-8s %10.2f\n", "Mode",   st$mode))
  cat(sprintf("%-8s %10.2f\n", "SD",     st$sd))
  invisible(st)
}

all_stats <- lapply(symbols, show_one)
names(all_stats) <- symbols

# Two charts per stock: price with 15-day average, and distribution of daily returns
layout(matrix(1:(2 * length(symbols)), ncol = 2, byrow = TRUE))
for (sym in symbols) {
  df <- get(paste0(sym, "_df"))
  plot(df$Date, df$Close, type = "l", main = paste(sym, "price"), xlab = "", ylab = "Close")
  lines(df$Date, all_stats[[sym]]$moving_avg, col = "darkgreen", lwd = 2)
  hist(all_stats[[sym]]$daily_returns, breaks = 25, main = paste(sym, "daily returns"),
       xlab = "", col = "lightblue")
}
layout(1)
