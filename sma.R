# Simple Moving Average (SMA)
# Uses only base R functions.
sma <- function(data, period) {
  if (!is.numeric(data) || length(data) == 0L) {
    stop("data must be a non-empty numeric vector")
  }
  if (any(!is.finite(data))) {
    stop("data must contain only finite numeric values")
  }
  if (length(period) != 1L || !is.numeric(period) || !is.finite(period) ||
      period < 1 || period != as.integer(period)) {
    stop("period must be a positive integer")
  }
  period <- as.integer(period)
  if (length(data) < period) {
    stop("Data length should be greater than or equal to the period")
  }

  sma_values <- numeric(length(data) - period + 1L)
  for (i in seq_along(sma_values)) {
    current_window <- data[i:(i + period - 1L)]
    sma_values[i] <- sum(current_window) / period
  }
  return(sma_values)
}
