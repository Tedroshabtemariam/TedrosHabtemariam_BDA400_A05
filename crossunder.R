# Crossunder signals between equal-length numeric arrays.
# Returns character values to match the assignment pseudocode.
crossunder <- function(arr1, arr2) {
  if (!is.numeric(arr1) || !is.numeric(arr2) ||
      any(!is.finite(arr1)) || any(!is.finite(arr2))) {
    stop("arr1 and arr2 must contain only finite numeric values")
  }
  if (length(arr1) != length(arr2)) {
    stop("Both arrays should have the same length")
  }
  if (length(arr1) == 0L) {
    stop("arrays must not be empty")
  }

  crossunder_signals <- rep("False", length(arr1))
  crossunder_signals[1] <- "None"
  if (length(arr1) > 1L) {
    for (i in 2:length(arr1)) {
      if (arr1[i] < arr2[i] && arr1[i - 1L] >= arr2[i - 1L]) {
        crossunder_signals[i] <- "True"
      }
    }
  }
  return(crossunder_signals)
}
