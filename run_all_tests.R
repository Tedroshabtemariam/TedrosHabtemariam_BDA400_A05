# BDA400 Assignment 5 verification suite
# Run from the folder containing the R scripts:
#   source("run_all_tests.R")

source("sma.R")
source("ema.R")
source("macd.R")
source("stdev.R")
source("linreg.R")
source("rsi.R")
source("stoch_rsi.R")
source("crossover.R")
source("crossunder.R")

near <- function(actual, expected, tolerance = 1e-8) {
  isTRUE(all.equal(actual, expected, tolerance = tolerance,
                   check.attributes = FALSE))
}

data1 <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)

# SMA
stopifnot(near(sma(data1, 3), c(12.3333333333, 15.6666666667, 17.6666666667,
                                20, 21.6666666667, 23.6666666667, 23.3333333333)))

# EMA
stopifnot(near(ema(c(10, 12, 15), 3), c(10, 11, 13)))

# MACD identity checks
macd_result <- macd(c(100, 105, 110, 115, 120, 125, 130), 3, 5, 2)
stopifnot(length(macd_result$macd_line) == 7L)
stopifnot(near(macd_result$histogram,
               macd_result$macd_line - macd_result$signal_line))

# Population standard deviation
stopifnot(near(stdev(c(1, 2, 3, 4, 5)), sqrt(2)))

# Linear regression: y = 2x + 1
lr_result <- linreg(c(3, 5, 7, 9, 11), 5, 0)
stopifnot(near(lr_result$slope, 2))
stopifnot(near(lr_result$intercept, 1))
stopifnot(near(lr_result$predicted_values, c(3, 5, 7, 9, 11)))

# RSI
rsi_result <- rsi(c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62), 5)
stopifnot(length(rsi_result) == 10L)
stopifnot(all(is.na(rsi_result[1:5])))
stopifnot(all(rsi_result[6:10] >= 0 & rsi_result[6:10] <= 100))
stopifnot(rsi(rep(10, 7), 5)[6] == 50)

# StochRSI
srsi_result <- stoch_rsi(c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62,
                           64, 68, 66, 70, 72, 69, 73, 75, 74, 78), 5, 3, 3)
stopifnot(all(srsi_result$k_line >= 0 & srsi_result$k_line <= 1))
stopifnot(all(srsi_result$d_line >= 0 & srsi_result$d_line <= 1))

# Crossover and crossunder
arr1 <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
arr2 <- c(18, 20, 22, 18, 15, 12, 10, 11, 13)
stopifnot(crossover(arr1, arr2)[4] == "Up")
stopifnot(crossunder(c(3, 2, 1), c(2, 2, 2))[3] == "True")

# Error handling
stopifnot(inherits(try(sma(1:2, 3), silent = TRUE), "try-error"))
stopifnot(inherits(try(crossover(1:3, 1:2), silent = TRUE), "try-error"))

# Additional independent numerical and edge-case checks (AI-assisted).
stopifnot(near(rsi(c(10, 12, 11, 14, 12), 2),
               c(NA, NA, 200/3, 800/9, 800/17)))
stopifnot(all(rsi(1:8, 3)[4:8] == 100))
stopifnot(all(rsi(8:1, 3)[4:8] == 0))
stopifnot(all(rsi(rep(10, 8), 3)[4:8] == 50))
# For period 1, RSI alternates 100, 0, 100, 0, 100.
sr <- stoch_rsi(c(10, 12, 10, 12, 10, 12), 1, 1, 2)
stopifnot(near(sr$k_line, c(1, 0, 1, 0, 1)))
stopifnot(near(sr$d_line, rep(0.5, 4)))
flat <- stoch_rsi(rep(10, 8), 2, 2, 2)
stopifnot(near(flat$k_line, rep(0, 5)))
stopifnot(near(flat$d_line, rep(0, 4)))
# Compare the assignment-specific offset window with base R lm().
y <- c(2, 9, 4, 12, 7, 15, 8, 20)
window <- y[4:7]
reference <- lm(window ~ seq_along(window))
actual <- linreg(y, 5, 1)
stopifnot(near(actual$slope, unname(coef(reference)[2])))
stopifnot(near(actual$intercept, unname(coef(reference)[1])))
stopifnot(near(actual$predicted_values, unname(fitted(reference))))
expect_error <- function(expr) inherits(try(expr, silent = TRUE), "try-error")
stopifnot(expect_error(rsi(c(1, NA, 3), 2)))
stopifnot(expect_error(rsi(1:3, 3)))
stopifnot(expect_error(stoch_rsi(1:5, 3, 3, 2)))
stopifnot(expect_error(linreg(c(1, NA, 3), 2, 0)))
stopifnot(expect_error(linreg(1:5, 2, 1)))
cat("Additional numerical and edge-case checks passed.\n")
cat("All BDA400 Assignment 5 tests passed.\n")
