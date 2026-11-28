# Simple linear regression over the selected portion of a numeric series.
linreg <- function(regressionSource, regressionLength, regressionOffset) {
  if (!is.numeric(regressionSource) || length(regressionSource) < 2L ||
      any(!is.finite(regressionSource))) {
    stop("regressionSource must contain at least two finite numeric values")
  }
  arguments <- c(regressionLength, regressionOffset)
  if (any(!is.finite(arguments)) || any(arguments != as.integer(arguments))) {
    stop("regressionLength and regressionOffset must be integers")
  }

  regressionLength <- as.integer(regressionLength)
  regressionOffset <- as.integer(regressionOffset)
  n <- length(regressionSource)

  if (regressionLength < 2L) {
    stop("regressionLength must be at least 2")
  }
  if (regressionLength > n) {
    stop("regressionLength cannot be greater than the number of elements in regressionSource")
  }
  if (regressionOffset < 0L || regressionOffset >= regressionLength) {
    stop("regressionOffset must be non-negative and less than regressionLength")
  }

  start_index <- max(1L, n - regressionLength + regressionOffset)
  end_index <- min(n, n - regressionOffset)
  if (end_index - start_index + 1L < 2L) stop("Regression window must contain at least two points")
  source_subset <- regressionSource[start_index:end_index]
  index_values <- seq_along(source_subset)

  mean_index <- sum(index_values) / length(index_values)
  mean_source <- sum(source_subset) / length(source_subset)
  numerator <- sum((index_values - mean_index) *
                     (source_subset - mean_source))
  denominator <- sum((index_values - mean_index)^2)
  if (denominator == 0) {
    stop("linear regression denominator is zero")
  }

  slope <- numerator / denominator
  intercept <- mean_source - slope * mean_index
  predicted_values <- slope * index_values + intercept

  result <- list(
    slope = slope,
    intercept = intercept,
    predicted_values = predicted_values
  )
  return(result)
}
