# ============================================================
# Northwestern Account - Raw Fund Performance Using Current Weights
# Ignores contributions/withdrawals
# ============================================================

# install.packages(c("quantmod", "xts", "PerformanceAnalytics", "dplyr"))
library(quantmod)
library(xts)
library(PerformanceAnalytics)
library(dplyr)

# -----------------------------
# 1) INPUT CURRENT HOLDINGS
# -----------------------------
holdings <- data.frame(
  ticker   = c("GFACX", "NEWCX", "AFICX", "BFACX", "NPFCX"),
  quantity = c(43.532, 20.974, 18.325, 115.148, 19.524),
  stringsAsFactors = FALSE
)

account_start <- as.Date("2025-01-01")
analysis_end  <- Sys.Date()

# annual risk-free rate assumption
risk_free_annual <- 0.04
risk_free_monthly <- (1 + risk_free_annual)^(1/12) - 1

# -----------------------------
# 2) DOWNLOAD ADJUSTED PRICES
# -----------------------------
get_adjusted_prices <- function(tickers, from, to) {
  price_list <- lapply(tickers, function(tk) {
    x <- tryCatch(
      getSymbols(tk, src = "yahoo", from = from, to = to, auto.assign = FALSE),
      error = function(e) NULL
    )
    
    if (is.null(x)) {
      warning(paste("Could not download data for", tk))
      return(NULL)
    }
    
    adj <- Ad(x)
    colnames(adj) <- tk
    adj
  })
  
  price_list <- Filter(Negate(is.null), price_list)
  
  if (length(price_list) == 0) stop("No price data downloaded.")
  
  prices <- do.call(merge, price_list)
  prices <- na.locf(prices, fromLast = FALSE)
  prices <- na.locf(prices, fromLast = TRUE)
  return(prices)
}

prices_daily <- get_adjusted_prices(holdings$ticker, account_start, analysis_end)
prices_monthly <- to.monthly(prices_daily, indexAt = "lastof", OHLC = FALSE)

# -----------------------------
# 3) CURRENT WEIGHTS
# -----------------------------
latest_prices <- as.numeric(last(prices_monthly))
names(latest_prices) <- colnames(prices_monthly)

holdings$latest_price <- latest_prices[holdings$ticker]
holdings$market_value <- holdings$quantity * holdings$latest_price
holdings$weight <- holdings$market_value / sum(holdings$market_value)

print("Current weights:")
print(holdings[, c("ticker", "market_value", "weight")])

# -----------------------------
# 4) FUND RETURNS
# -----------------------------
asset_returns <- na.omit(Return.calculate(prices_monthly, method = "discrete"))

# keep columns in same order as holdings
asset_returns <- asset_returns[, holdings$ticker]

# weighted portfolio returns using current weights
w <- as.matrix(holdings$weight)
portfolio_returns <- xts(asset_returns %*% w, order.by = index(asset_returns))
colnames(portfolio_returns) <- "Portfolio"

# create growth of $1 series
portfolio_growth <- cumprod(1 + portfolio_returns)
colnames(portfolio_growth) <- "GrowthOf1"

# -----------------------------
# 5) RISK / PERFORMANCE METRICS
# -----------------------------
cumulative_return <- as.numeric(last(portfolio_growth) - 1)
annualized_return <- as.numeric(Return.annualized(portfolio_returns, scale = 12))
annualized_sd     <- as.numeric(StdDev.annualized(portfolio_returns, scale = 12))
sharpe_ratio      <- as.numeric(SharpeRatio.annualized(portfolio_returns, Rf = risk_free_monthly, scale = 12))
max_drawdown      <- as.numeric(maxDrawdown(portfolio_returns))
var_95            <- as.numeric(VaR(portfolio_returns, p = 0.95, method = "historical"))
es_95             <- as.numeric(ES(portfolio_returns, p = 0.95, method = "historical"))
best_month        <- as.numeric(max(portfolio_returns))
worst_month       <- as.numeric(min(portfolio_returns))
skewness_val      <- as.numeric(PerformanceAnalytics::skewness(portfolio_returns))
kurtosis_val      <- as.numeric(PerformanceAnalytics::kurtosis(portfolio_returns))
downside_dev      <- as.numeric(DownsideDeviation(portfolio_returns))
sortino_ratio     <- as.numeric(SortinoRatio(portfolio_returns, MAR = 0))
calmar_ratio      <- as.numeric(CalmarRatio(portfolio_returns))
omega_ratio       <- as.numeric(Omega(portfolio_returns, Rf = 0))

metrics <- data.frame(
  Metric = c(
    "Cumulative Return",
    "Annualized Return",
    "Annualized Volatility",
    "Sharpe Ratio",
    "Sortino Ratio",
    "Calmar Ratio",
    "Omega Ratio",
    "Max Drawdown",
    "Monthly VaR (95%)",
    "Monthly ES/CVaR (95%)",
    "Best Month",
    "Worst Month",
    "Downside Deviation",
    "Skewness",
    "Kurtosis"
  ),
  Value = c(
    cumulative_return,
    annualized_return,
    annualized_sd,
    sharpe_ratio,
    sortino_ratio,
    calmar_ratio,
    omega_ratio,
    max_drawdown,
    var_95,
    es_95,
    best_month,
    worst_month,
    downside_dev,
    skewness_val,
    kurtosis_val
  )
)

metrics$Value <- round(metrics$Value, 4)
print(metrics)


# -----------------------------
# 6) BENCHMARK COMPARISON + CORRELATION MATRIX
# -----------------------------

benchmark_ticker <- "SPY"

# download benchmark
benchmark_daily <- tryCatch(
  getSymbols(benchmark_ticker,
             src = "yahoo",
             from = account_start,
             to = analysis_end,
             auto.assign = FALSE),
  error = function(e) NULL
)

if (is.null(benchmark_daily)) {
  stop("Could not download benchmark data for SPY")
}

benchmark_monthly <- to.monthly(Ad(benchmark_daily), indexAt = "lastof", OHLC = FALSE)
colnames(benchmark_monthly) <- benchmark_ticker

benchmark_returns <- na.omit(Return.calculate(benchmark_monthly, method = "discrete"))

# align portfolio + benchmark
comparison_returns <- na.omit(merge(portfolio_returns, benchmark_returns, join = "inner"))
colnames(comparison_returns) <- c("Portfolio", benchmark_ticker)

# benchmark stats
benchmark_metrics <- data.frame(
  Metric = c(
    "Cumulative Return",
    "Annualized Return",
    "Annualized Volatility",
    "Sharpe Ratio",
    "Max Drawdown",
    "Best Month",
    "Worst Month"
  ),
  Portfolio = c(
    as.numeric(last(cumprod(1 + comparison_returns$Portfolio)) - 1),
    as.numeric(Return.annualized(comparison_returns$Portfolio, scale = 12)),
    as.numeric(StdDev.annualized(comparison_returns$Portfolio, scale = 12)),
    as.numeric(SharpeRatio.annualized(comparison_returns$Portfolio, Rf = risk_free_monthly, scale = 12)),
    as.numeric(maxDrawdown(comparison_returns$Portfolio)),
    as.numeric(max(comparison_returns$Portfolio)),
    as.numeric(min(comparison_returns$Portfolio))
  ),
  Benchmark = c(
    as.numeric(last(cumprod(1 + comparison_returns[, benchmark_ticker])) - 1),
    as.numeric(Return.annualized(comparison_returns[, benchmark_ticker], scale = 12)),
    as.numeric(StdDev.annualized(comparison_returns[, benchmark_ticker], scale = 12)),
    as.numeric(SharpeRatio.annualized(comparison_returns[, benchmark_ticker], Rf = risk_free_monthly, scale = 12)),
    as.numeric(maxDrawdown(comparison_returns[, benchmark_ticker])),
    as.numeric(max(comparison_returns[, benchmark_ticker])),
    as.numeric(min(comparison_returns[, benchmark_ticker]))
  )
)

benchmark_metrics[, 2:3] <- round(benchmark_metrics[, 2:3], 4)
print(benchmark_metrics)

# excess / relative stats
# -----------------------------
# Manual Up / Down Capture
# -----------------------------

portfolio_excess  <- comparison_returns[, "Portfolio"]
benchmark_excess  <- comparison_returns[, benchmark_ticker]

# months when benchmark is up
up_idx <- benchmark_excess > 0

# months when benchmark is down
down_idx <- benchmark_excess < 0

# geometric up/down capture
up_capture <- as.numeric(
  (prod(1 + portfolio_excess[up_idx]) - 1) /
    (prod(1 + benchmark_excess[up_idx]) - 1)
)

down_capture <- as.numeric(
  (prod(1 + portfolio_excess[down_idx]) - 1) /
    (prod(1 + benchmark_excess[down_idx]) - 1)
)

tracking_error <- sd(comparison_returns$Portfolio - comparison_returns[, benchmark_ticker]) * sqrt(12)
information_ratio <- as.numeric(Return.annualized(comparison_returns$Portfolio - comparison_returns[, benchmark_ticker], scale = 12) / tracking_error)
beta_val <- CAPM.beta(comparison_returns$Portfolio, comparison_returns[, benchmark_ticker], Rf = risk_free_monthly)
alpha_val <- CAPM.alpha(comparison_returns$Portfolio, comparison_returns[, benchmark_ticker], Rf = risk_free_monthly, scale = 12)
correlation_pb <- cor(coredata(comparison_returns$Portfolio), coredata(comparison_returns[, benchmark_ticker]), use = "complete.obs")

relative_metrics <- data.frame(
  Metric = c(
    "Correlation vs SPY",
    "Beta vs SPY",
    "Alpha vs SPY (annualized)",
    "Tracking Error",
    "Information Ratio",
    "Up Capture",
    "Down Capture"
  ),
  Value = c(
    as.numeric(correlation_pb),
    as.numeric(beta_val),
    as.numeric(alpha_val),
    as.numeric(tracking_error),
    as.numeric(information_ratio),
    as.numeric(up_capture),
    as.numeric(down_capture)
  )
)

relative_metrics$Value <- round(relative_metrics$Value, 4)
print(relative_metrics)

# growth chart: portfolio vs benchmark
charts.PerformanceSummary(comparison_returns,
                          main = "Portfolio vs SPY")

# -----------------------------
# 7) CORRELATION MATRIX OF FUNDS
# -----------------------------

correlation_matrix <- cor(asset_returns, use = "complete.obs")
correlation_matrix <- round(correlation_matrix, 4)

print("Fund Correlation Matrix:")
print(correlation_matrix)

# optional covariance matrix too
covariance_matrix <- cov(asset_returns, use = "complete.obs")
covariance_matrix <- round(covariance_matrix, 6)

print("Fund Covariance Matrix:")
print(covariance_matrix)


# -----------------------------
# 8) OPTIONAL INDIVIDUAL FUND METRICS
# -----------------------------
fund_summary <- data.frame(
  Ticker = colnames(asset_returns),
  Annualized_Return = apply(asset_returns, 2, function(x) as.numeric(Return.annualized(x, scale = 12))),
  Annualized_Vol     = apply(asset_returns, 2, function(x) as.numeric(StdDev.annualized(x, scale = 12))),
  Sharpe             = apply(asset_returns, 2, function(x) as.numeric(SharpeRatio.annualized(x, Rf = risk_free_monthly, scale = 12))),
  Max_Drawdown       = apply(asset_returns, 2, function(x) as.numeric(maxDrawdown(x)))
)

fund_summary[, -1] <- round(fund_summary[, -1], 4)
print(fund_summary)

# -----------------------------
# 9) CHARTS
# -----------------------------
charts.PerformanceSummary(portfolio_returns,
                          main = "Northwestern Funds Portfolio - Current Weight Performance")

chart.Drawdown(portfolio_returns,
               main = "Portfolio Drawdown")

