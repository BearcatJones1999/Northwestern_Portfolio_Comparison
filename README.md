# Northwestern Portfolio Risk & Performance Analysis (R)

This project analyzes the performance and risk characteristics of a personal investment portfolio using **R**. The script pulls historical fund prices, applies **current portfolio weights**, and evaluates how the portfolio has behaved over time relative to a benchmark.

## Overview

The analysis is based on the portfolio’s **current holdings and current weights**, not on the exact timing of deposits or withdrawals. In other words, this project answers:

> **How has this mix of funds performed since August 2023?**

rather than:

> **What exact return did my real account earn after every contribution and withdrawal?**

That makes the results more useful for **risk analysis, benchmark comparison, and portfolio behavior**, while avoiding distortions caused by cash flows.

## Features

The script includes:

- Historical price download using Yahoo Finance
- Portfolio construction using **current fund weights**
- Monthly return calculation
- Portfolio-level performance metrics
- Portfolio-level risk metrics
- Benchmark comparison against **SPY**
- Relative performance statistics
- Fund-level correlation matrix
- Fund-level covariance matrix

## Metrics Included

### Portfolio Performance / Risk
- Cumulative Return
- Annualized Return
- Annualized Volatility
- Sharpe Ratio
- Sortino Ratio
- Calmar Ratio
- Omega Ratio
- Max Drawdown
- Monthly VaR (95%)
- Monthly ES / CVaR (95%)
- Best Month
- Worst Month
- Downside Deviation
- Skewness
- Kurtosis

### Benchmark Comparison
- Correlation vs SPY
- Beta vs SPY
- Alpha vs SPY (annualized)
- Tracking Error
- Information Ratio
- Up Capture
- Down Capture

### Fund-Level Diagnostics
- Correlation Matrix
- Covariance Matrix

## Portfolio Holdings

The script is currently set up for the following holdings:

- GFACX
- NEWCX
- AFICX
- BFACX
- NPFCX
(These can be changed as needed)

Current fund weights are calculated from the number of shares held and the latest downloaded prices.

## Important Methodology Note

This analysis **does not incorporate contributions or withdrawals**. That is intentional.

Including external cash flows directly in the return series can make performance statistics misleading by treating deposits as gains. Instead, this project uses a cleaner framework:

1. Download historical adjusted prices for each fund
2. Compute monthly fund returns
3. Apply current portfolio weights to create a portfolio return series
4. Compare the result against SPY

This means the output reflects the behavior of the **portfolio mix itself**, not the exact money-weighted experience of the account owner.

## Requirements

Install the following R packages before running the script:

```r
install.packages(c("quantmod", "xts", "PerformanceAnalytics", "dplyr"))
