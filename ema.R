# Exponential Moving Average (EMA)
# Uses the first observation as the initial EMA, as specified in the pseudocode.
ema <- function(data, period) {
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
  multiplier <- 2 / (period + 1)
  ema_values <- numeric(length(data))
  ema_values[1] <- data[1]

  if (length(data) > 1L) {
    for (i in 2:length(data)) {
      ema_values[i] <- (data[i] - ema_values[i - 1L]) * multiplier +
        ema_values[i - 1L]
    }
  }
  return(ema_values)
}
