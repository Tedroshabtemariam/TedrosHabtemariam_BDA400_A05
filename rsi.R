# Relative Strength Index (RSI) using Wilder smoothing.
rsi <- function(data, period) {
  if (!is.numeric(data) || length(data) == 0L || any(!is.finite(data))) {
    stop("data must be a non-empty vector of finite numeric values")
  }
  if (length(period) != 1L || !is.numeric(period) || !is.finite(period) ||
      period < 1 || period != as.integer(period)) {
    stop("period must be a positive integer")
  }
  period <- as.integer(period)
  if (length(data) <= period) {
    stop("data must contain more observations than period")
  }

  diff_values <- diff(data)
  gains <- ifelse(diff_values > 0, diff_values, 0)
  losses <- ifelse(diff_values < 0, -diff_values, 0)
  rsi_values <- rep(NA_real_, length(data))

  avg_gain <- sum(gains[1:period]) / period
  avg_loss <- sum(losses[1:period]) / period

  calculate_rsi <- function(gain, loss) {
    if (loss == 0 && gain == 0) return(50)
    if (loss == 0) return(100)
    if (gain == 0) return(0)
    rs <- gain / loss
    return(100 - (100 / (1 + rs)))
  }

  rsi_values[period + 1L] <- calculate_rsi(avg_gain, avg_loss)

  if (length(data) > period + 1L) {
    for (i in (period + 2L):length(data)) {
      avg_gain <- (avg_gain * (period - 1L) + gains[i - 1L]) / period
      avg_loss <- (avg_loss * (period - 1L) + losses[i - 1L]) / period
      rsi_values[i] <- calculate_rsi(avg_gain, avg_loss)
    }
  }
  return(rsi_values)
}
