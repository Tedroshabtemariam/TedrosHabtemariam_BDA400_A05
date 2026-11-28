# Demonstration of every Assignment 5 indicator.
source("sma.R")
source("ema.R")
source("macd.R")
source("stdev.R")
source("linreg.R")
source("rsi.R")
source("stoch_rsi.R")
source("crossover.R")
source("crossunder.R")

prices <- c(100, 102, 101, 105, 107, 106, 110, 112, 111, 115,
            117, 116, 119, 121, 120, 123, 125, 124, 128, 130)

print(sma(prices, 5))
print(ema(prices, 5))
print(macd(prices, 3, 7, 3))
print(stdev(prices))
print(linreg(prices, 10, 0))
print(rsi(prices, 5))
print(stoch_rsi(prices, 5, 3, 3))
print(crossover(ema(prices, 3), ema(prices, 7)))
print(crossunder(ema(prices, 3), ema(prices, 7)))
