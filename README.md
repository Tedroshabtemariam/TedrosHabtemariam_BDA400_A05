# Tedros Habtemariam BDA400 Assignment 5

This repository folder implements all nine technical-analysis requirements using
base R only. No technical-analysis or statistical libraries are required.

## Files

- `sma.R` - Simple Moving Average
- `ema.R` - Exponential Moving Average
- `macd.R` - Moving Average Convergence Divergence
- `stdev.R` - population standard deviation
- `linreg.R` - simple linear regression
- `rsi.R` - Relative Strength Index with Wilder smoothing
- `stoch_rsi.R` - Stochastic RSI
- `crossover.R` - crossover signals
- `crossunder.R` - crossunder signals
- `demo.R` - demonstration using a synthetic price vector
- `run_all_tests.R` - deterministic tests and edge-case checks

## Run the project

1. Install R or RStudio.
2. Open this folder as the working directory.
3. Run `source("run_all_tests.R")` to execute the verification suite.
4. Run `source("demo.R")` to display example results.

The expected final test message is:

`All BDA400 Assignment 5 tests passed.`


## Historical demonstration
Run `source("historical_demo.R")` from this folder. The included ohlcv.csv has 11,574 rows; ticker and original provider are unconfirmed. The script reproduces the manually executed historical demonstration.

## Repository link
https://github.com/Tedroshabtemariam/TedrosHabtemariam_BDA400_A05
