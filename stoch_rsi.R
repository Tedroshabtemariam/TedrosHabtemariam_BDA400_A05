# Stochastic RSI (StochRSI)
# Source sma.R and rsi.R before calling this function.
stoch_rsi <- function(data, period, k_period, d_period) {
  if (!exists("rsi", mode = "function") || !exists("sma", mode = "function")) {
    stop("rsi() and sma() are required; source rsi.R and sma.R first")
  }
  periods <- c(period, k_period, d_period)
  if (any(!is.finite(periods)) || any(periods < 1) ||
      any(periods != as.integer(periods))) {
    stop("period, k_period, and d_period must be positive integers")
  }

  rsi_values <- rsi(data, as.integer(period))
  valid_rsi <- rsi_values[is.finite(rsi_values)]
  if (length(valid_rsi) < k_period) {
    stop("not enough valid RSI values for k_period")
  }

  min_rsi <- min(valid_rsi)
  max_rsi <- max(valid_rsi)
  if (max_rsi == min_rsi) {
    normalized_rsi <- rep(0, length(valid_rsi))
  } else {
    normalized_rsi <- (valid_rsi - min_rsi) / (max_rsi - min_rsi)
  }

  k_line <- sma(normalized_rsi, as.integer(k_period))
  if (length(k_line) < d_period) {
    stop("not enough %K values for d_period")
  }
  d_line <- sma(k_line, as.integer(d_period))

  result <- list(k_line = k_line, d_line = d_line)
  return(result)
}
