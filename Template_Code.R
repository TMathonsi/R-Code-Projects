# *********************************
# Code Template for Mini R project
# Fairtree Risk
# ********************************

# Setup: Uncomment the lines below and run to install needed packages.

 install.packages("Rsymphony", type = "binary")
 install.packages("MASS", type = "binary")
 install.packages("tidyverse", type = "binary")
 install.packages("lubridate", type = "binary")
 install.packages("TTR", type = "binary")
 install.packages("PerformanceAnalytics", type = "binary")
 install.packages("PortfolioAnalytics", type = "binary")
 install.packages("ROI", type = "binary")
 install.packages("ROI.plugin.glpk", type = "binary")
 install.packages("ROI.plugin.quadprog", type = "binary")
 install.packages("xts", type = "binary")
 install.packages("readr", type = "binary")
 install.packages("dplyr", type = "binary")
 install.packages("ggrepel", type = "binary")
 install.packages("tibble")
 install.packages("ggplot2")
 
 
# Load Packages:

library(Rsymphony)
library(MASS)
library(tidyverse)
library(lubridate)
library(TTR)
library(PerformanceAnalytics)
library(PortfolioAnalytics)
library(ROI)
library(ROI.plugin.glpk)
library(ROI.plugin.quadprog)
library(xts)
library(readr)
library(dplyr)
library(ggrepel)
library(tibble)
library(ggplot2)
 
set.seed(1234) # do not delete

# Exercise: 

# Replace '...' with your code.
# Feel free to use more lines of code to solve the problem.
# Just save the final output in the suggested variables.

# -----------------------------------

## Question 1:Import AAPL raw dataset
# -----------------------------------
AAPL_raw = read_csv("AAPL.csv")

# This is the raw Apple dataset directly from CSV.

# -----------------------------------

## Question 2 :Extract values on a specific date
q2 = AAPL_raw %>%
  filter(Date == ymd("2020-03-20")) %>%
  select(Date, `AAPL.Open`, `AAPL.Close`, `AAPL.Adjusted`)

print("Q2 Result:")
print(q2)
# Selects the open, close, and adjusted values for Apple on 2020-03-20.
# -----------------------------------

## Question 3 :Standardize AAPL dataset
# -----------------------------------
AAPL = AAPL_raw %>%
  rename(
    Open = `AAPL.Open`,
    High = `AAPL.High`,
    Low = `AAPL.Low`,
    Close = `AAPL.Close`,
    Volume = `AAPL.Volume`,
    Adjusted = `AAPL.Adjusted`
  ) %>%
  mutate(Ticker = "AAPL") %>%
  select(Date, Ticker, everything()) 

# Adds a Ticker column and keeps consistent column names.

q3 = AAPL %>%
  filter(Date == ymd("2020-03-20")) %>%
  select(Date, Ticker, Open, Close, Adjusted)

# -----------------------------------
## Question 4: Identify and remove duplicates
# -----------------------------------

AAPL_duplicates = AAPL %>%
  filter(duplicated(Date)) %>%
  select(Date) %>%
  distinct()

# Remove duplicates if any
AAPL = AAPL %>%
  distinct(Date, .keep_all = TRUE)

print("Q4 Result (duplicates found):")
print(AAPL_duplicates)

# -----------------------------------

## Question 5 : Calculate daily returns
# -----------------------------------
AAPL_returns = AAPL %>%
  arrange(Date) %>%
  mutate(Returns = (Adjusted / lag(Adjusted)) - 1)
q5 = AAPL_returns %>%
  filter(Date == ymd("2020-01-22")) %>%
  select(Date, Ticker, Adjusted, Returns)

# Adds a column with daily returns.

print("Q5 Result:")
print(q5)

# -----------------------------------

# (Optional) Plots for Submission
# ==============================

# Adjusted Closing Prices
AAPL_returns %>%
  ggplot(aes(x = Date, y = Adjusted)) +
  geom_line(color = "blue") +
  labs(title = "AAPL Adjusted Closing Prices", y = "Price ($)", x = "Date")

# Daily Returns
AAPL_returns %>%
  ggplot(aes(x = Date, y = Returns)) +
  geom_line(color = "orange") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(title = "AAPL Daily Returns", y = "Return", x = "Date")

# Cumulative Returns
AAPL_returns %>%
  mutate(Cumulative_Returns = cumprod(1 + coalesce(Returns, 0))) %>%
  ggplot(aes(x = Date, y = Cumulative_Returns)) +
  geom_line(color = "darkgreen") +
  labs(title = "AAPL Cumulative Returns", y = "Growth of $1", x = "Date")

# -----------------------------------

## Question 6 : Import other stocks with same column names
# -----------------------------------
my_cols <- c("date", "Open", "High", "Low", "Close", "Volume", "Adjusted")

AAPL <- read_csv("AAPL.csv", col_names = my_cols, skip = 1) %>%
  mutate(Ticker = "AAPL") %>%
  distinct(date, .keep_all = TRUE)
MSFT <- read_csv("MSFT.csv", col_names = my_cols, skip = 1) %>%
  mutate(Ticker = "MSFT") %>%
  distinct(date, .keep_all = TRUE)

AMZN <- read_csv("AMZN.csv", col_names = my_cols, skip = 1) %>%
  mutate(Ticker = "AMZN") %>%
  distinct(date, .keep_all = TRUE)

GOOG <- read_csv("GOOG.csv", col_names = my_cols, skip = 1) %>%
  mutate(Ticker = "GOOG") %>%
  distinct(date, .keep_all = TRUE)

META <- read_csv("META.csv", col_names = my_cols, skip = 1) %>%
  mutate(Ticker = "META") %>%
  distinct(date, .keep_all = TRUE)

NFLX <- read_csv("NFLX.csv", col_names = my_cols, skip = 1) %>%
  mutate(Ticker = "NFLX") %>%
  distinct(date, .keep_all = TRUE)

NVDA <- read_csv("NVDA.csv", col_names = my_cols, skip = 1) %>%
  mutate(Ticker = "NVDA") %>%
  distinct(date, .keep_all = TRUE)

# -----------------------------------

## Question 7 : Combine all stocks into one dataset
# -----------------------------------
stock_data_raw = bind_rows(AAPL, MSFT, AMZN, GOOG, META, NFLX, NVDA) %>%
  arrange(Ticker, date)

## Question 7 : Combine all stocks into one dataset
q7 = stock_data_raw %>%
  count(Ticker, name = "rows_per_ticker")

# Check how many rows per ticker.

# -----------------------------------

## Question 8 : First row of data for each stock
# -----------------------------------
q8 = stock_data_raw %>%
  group_by(Ticker) %>%
  slice(1) %>%
  ungroup()

q8

# -----------------------------------

## Question 9 : Min and max date per stock
# -----------------------------------
q9 = stock_data_raw %>%
  group_by(Ticker) %>%
  summarise(
    min_date = min(date, na.rm = TRUE),
    max_date = max(date, na.rm = TRUE),
    .groups = "drop"
  )

q9

# -----------------------------------

## Question 10 : Common overlap date range
# -----------------------------------
# Find the overlap start and end dates
overlap_start <- max(q9$min_date)
overlap_end   <- min(q9$max_date)

# Filter stock_data_raw to only keep rows within the overlap
stock_data <- stock_data_raw %>%
  filter(date >= overlap_start, date <= overlap_end)

stock_data

# Restrict to the date range where all stocks have data.

# -----------------------------------

## Question 11 : Plot Adjusted prices for all stocks
# -----------------------------------
q1_plot = ggplot(stock_data, aes(x = date, y = Adjusted, colour = Ticker)) +
  geom_line() +
  labs(title = "Adjusted Price Over Time (Overlap Range)",
       x = "Date", y = "Adjusted Price") +
  theme_minimal()

# The template prints q11_plot, so mirror the object name:
q11_plot <- q1_plot
q11_plot

# -----------------------------------

#****************
# BONUS QUESTIONS
#****************

# Question 12 (Bonus 1): Faceted plot
# -----------------------------------
q12 = ggplot(stock_data, aes(x = date, y = Adjusted, colour = Ticker)) +
  geom_line() +
  facet_wrap(~ Ticker, scales = "free_y") +
  labs(
    title = "Adjusted Prices by Ticker (Common Overlap Range)",
    x = "Date",
    y = "Adjusted Price"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

q12

# -----------------------------------

# Question 13 (Bonus 2): Useful table of returns
# -----------------------------------
q13 = stock_data %>%
  arrange(Ticker, date) %>%
  group_by(Ticker) %>%
  mutate(ret = Adjusted / lag(Adjusted) - 1) %>%
  summarise(
    mean_daily_return = mean(ret, na.rm = TRUE),
    vol_daily         = sd(ret, na.rm = TRUE),
    min_return        = min(ret, na.rm = TRUE),
    max_return        = max(ret, na.rm = TRUE),
    mean_annual_return = 252 * mean_daily_return,
    vol_annual         = sqrt(252) * vol_daily,
    .groups = "drop"
  )

q13

# -----------------------------------

## (Optional) quick “risk–return” scatter for intuition
q13_plot <- ggplot(q13, aes(x = vol_annual, y = mean_annual_return, label = Ticker)) +
  geom_point() +
  ggrepel::geom_text_repel() +
  labs(
    title = "Annualized Risk vs Return (Overlap Range)",
    x = "Annualized Volatility",
    y = "Annualized Mean Return"
  ) +
  theme_minimal()

# print(q13_plot)
print(q13_plot)

# -----------------------------------

# Question 14 (Bonus 3): Portfolio optimization
# -----------------------------------

# 1) Build wide price matrix (Adjusted) -> xts
price_wide <- stock_data %>%
  select(date, Ticker, Adjusted) %>%
  tidyr::pivot_wider(names_from = Ticker, values_from = Adjusted) %>%
  arrange(date)

# 2) Convert to xts and compute daily returns
price_xts <- xts(as.matrix(price_wide[,-1]), order.by = price_wide$date)
ret_xts   <- Return.calculate(price_xts, method = "discrete")
ret_xts   <- na.omit(ret_xts)

# 3) Set up portfolio spec (assets = column names of ret_xts)
assets <- colnames(ret_xts)

port_spec <- portfolio.spec(assets = assets)
port_spec <- add.constraint(portfolio = port_spec, type = "full_investment")  # sum(weights) = 1
port_spec <- add.constraint(portfolio = port_spec, type = "long_only")        # weights >= 0

# Objectives:
# - Maximize mean return
# - Minimize variance
port_spec <- add.objective(portfolio = port_spec, type = "return", name = "mean")
port_spec <- add.objective(portfolio = port_spec, type = "risk",   name = "var")

# 4) Optimize with ROI
set.seed(1234)
opt <- optimize.portfolio(
  R = ret_xts,
  portfolio = port_spec,
  optimize_method = "ROI",
  trace = FALSE
)

# 5) Extract optimal weights (named numeric vector)
portfolio_optimal_weights <- extractWeights(opt)
portfolio_optimal_weights

# (Optional) diagnostics
# chart.Weights(opt)        # visualize weights
# chart.RiskReward(opt)     # show mean-variance position of solution
# extractObjectiveMeasures(opt)

## optimization problem
## Constraints: Full Investment and Long only
## Objectives: Minimum Variance portfolio and Maximum portfolio Return

### use xts to convert data from a dataframe to a time series
### Remember to use the optimize_method = "ROI"

# *********************************
# End of Fairtree Risk Mini R Project
# All questions (Q1–Q14) completed
# *********************************





