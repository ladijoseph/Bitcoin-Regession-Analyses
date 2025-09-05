# Install necessary packages if not installed
install.packages(c("tidyverse", "readr", "kableExtra", "zoo", "lmtest", "car","zoom", "broom", "tseries", "performance","lubridate","purrr","tibble"))

# Load libraries
library(tidyverse)   #Provides a cohesive framework for data import, cleaning, transformation, and visualization.
library(readr)       #used to import csv files more efficiently (part of tidyverse)
library(kableExtra)  #used to format and print summary statistics table in a polished way
library(quantmod)    #helpful for retrieving financial data and time charting series
library(dplyr)       #used for filtering, summarising, merging and transforming data
library(ggplot2)     #used to create professional graphs and plots
library(data.table)  #helpful for large data sets
library(lmtest)      # Breusch-Pagan, Durbin-Watson test - test for heteroscedasticity
library(car)         # Variance Inflation Factor (VIF) - test for multicollinearity
library(zoo)         # Time series handling - used to fill in missing values, align data and manage dates
library(broom)       # Clean regression output
library(tseries)     # Augmented Dickey-Fuller Test (Stationarity Check)
library(performance) # Model diagnostics - quality and assumptions
library(lubridate)   #simplifies working with dates and times.
library(purrr)       #makes working with lsts and applying functions across elements easier and faster
library(tibble)      #creates dataframes that are easier to read, work with and less error-prone (modern version of data.frame())

# Set folder path to where your CSV files are stored
folder_path <- "C:/Users/josep/Dropbox/My PC (DESKTOP-RVOVV0E)/Documents/Investment Analysis MSc/Research Methods/Data Sources/csv files/"

# Import each CSV file into R
btc_data <- read_csv(paste0(folder_path, "bitcoin_returns.csv"))
nasdaq_data <- read_csv(paste0(folder_path, "nasdaq.csv"))
sp500_data <- read_csv(paste0(folder_path, "sp500.csv"))
cpi_data <- read_csv(paste0(folder_path, "inflation.csv"))
gdp_data <- read_csv(paste0(folder_path, "gdp_growth.csv"))
global_economy_data <- read_csv(paste0(folder_path, "global_economy.csv"))
usd_index_data <- read_csv(paste0(folder_path, "usd_index.csv"))
gold_data <- read_csv(paste0(folder_path, "gold_prices.csv"))
pce_data <- read_csv(paste0(folder_path, "pce.csv"))

#Rename the columns for gdp_data and usd_index_data
gdp_data <- gdp_data %>% rename(GDP_growth = A191RL1Q225SBEA)
usd_index_data <- usd_index_data %>% rename(USD_index = DTWEXBGS)


# Convert Date column in all datasets to Date format
btc_data <- btc_data %>% mutate(Date = as.Date(Date))
nasdaq_data <- nasdaq_data %>% mutate(Date = as.Date(Date, format = "%d/%m/%Y"))
sp500_data <- sp500_data %>% mutate(Date = as.Date(Date, format = "%d/%m/%Y"))
cpi_data <- cpi_data %>% mutate(Date = as.Date(Date, format = "%d/%m/%Y"))
gdp_data <- gdp_data %>% mutate(Date = as.Date(Date, format = "%d/%m/%Y"))
global_economy_data <- global_economy_data %>% mutate(Date = as.Date(Date, format = "%d/%m/%Y"))
usd_index_data <- usd_index_data %>% mutate(Date = as.Date(Date, format = "%d/%m/%Y"))
gold_data <- gold_data %>% mutate(Date = as.Date(Date, format = "%d/%m/%Y"))
pce_data <- pce_data %>% mutate(Date = as.Date(Date, format = "%d/%m/%Y"))

#Create new dataset which measures inflation rate using CPI
Inflation_YoY_data <- cpi_data %>%
  arrange(Date) %>% # Ensure the dates are in chronological order
  mutate(Inflation_YoY = (CPIAUCSL / lag(CPIAUCSL, 12) - 1) * 100) %>%
  select(Date, Inflation_YoY)

#Remove first 12 months as these will have NA values
Inflation_YoY_data <- Inflation_YoY_data %>%
  filter(!is.na(Inflation_YoY))

#view first few rows
head(btc_data)
str(cpi_data)
head(cpi_data)
head(Inflation_YoY_data)

# Helper function to convert daily log returns to monthly
convert_daily_to_monthly <- function(data, return_column) {
  data %>%
    mutate(Month = floor_date(Date, "month")) %>%
    group_by(Month) %>%
    summarise(
      Monthly_Return = sum(!!sym(return_column), na.rm = TRUE)
    ) %>%
    rename(Date = Month)
}

# Function to select the 1st day of each month, or nearest available date if the 1st is missing
convert_daily_to_monthly_nearest <- function(data, date_col, value_col) {
  data %>%
    mutate(Date = as.Date(!!sym(date_col)),
           Month = floor_date(Date, "month")) %>%
    filter(Date >= as.Date("2016-01-01") & Date <= as.Date("2023-12-01")) %>%
    group_by(Month) %>%
    slice_min(Date, n = 1) %>%  # Selects the earliest date in each month
    ungroup() %>%
    select(Date, !!sym(value_col))
}

# Apply the function to each dataset converting daily data to monthly data from 2016 to 2023

btc_data_monthly <- convert_daily_to_monthly_nearest(btc_data, "Date", "price")
nasdaq_data_monthly <- convert_daily_to_monthly_nearest(nasdaq_data, "Date", "NASDAQ100")
sp500_data_monthly <- convert_daily_to_monthly_nearest(sp500_data, "Date", "SP500")
gold_data_monthly <- convert_daily_to_monthly_nearest(gold_data, "Date", "Price")
usd_index_data_monthly <- convert_daily_to_monthly_nearest(usd_index_data, "Date", "USD_index")

#Rename the columns for gdp_data and usd_index_data for easier readability when merging data
btc_data_monthly <- btc_data_monthly %>% rename(BTC = price)
gold_data_monthly <- gold_data_monthly %>% rename(Gold = Price)

# View an example result
head(btc_data_monthly)

#Step 1: Check gdp data types
str(gdp_data)

# Step 2: Create a complete monthly sequence of dates
monthly_dates <- tibble(Date = seq(min(gdp_data$Date), max(gdp_data$Date), by = "month"))

# Step 3: Merge monthly sequence with GDP data
gdp_data_monthly <- monthly_dates %>%
  left_join(gdp_data, by = "Date") %>%
  arrange(Date)

# Step 4: Linear interpolation to fill monthly gaps
gdp_data_monthly <- gdp_data_monthly %>%
  mutate(GDP_growth = approx(Date, GDP_growth, Date, method = "linear", rule = 2)$y)

# View result
head(gdp_data_monthly)

#Merge all data sets by date
combined_data <- btc_data_monthly %>%
  left_join(nasdaq_data_monthly, by = "Date") %>%
  left_join(sp500_data_monthly, by = "Date") %>%
  left_join(cpi_data, by = "Date") %>%
  left_join(Inflation_YoY_data, by = 'Date') %>%
  left_join(gdp_data_monthly, by = "Date") %>%
  left_join(global_economy_data, by = "Date") %>%
  left_join(usd_index_data_monthly, by = "Date") %>%
  left_join(gold_data_monthly, by = "Date") %>%
  left_join(pce_data, by = "Date") %>%              
  arrange(Date)

# Ensure Date is in Date format after merging
combined_data <- combined_data %>% mutate(Date = as.Date(Date)) 

# Apply LOCF to the specific columns with NA values
combined_data <- combined_data %>%
  mutate(
    SP500 = na.locf(SP500, na.rm = FALSE),
    NASDAQ100 = na.locf(NASDAQ100, na.rm = FALSE),
    USD_index = na.locf(USD_index, na.rm = FALSE),
    Gold = na.locf(Gold, na.rm = FALSE)
  )

# View the result
head(combined_data)

# Create a new dataset with log-transformed values and rename the columns
combined_data_log <- combined_data %>%
  mutate(
    BTC = log(BTC),
    NASDAQ100 = log(NASDAQ100),
    SP500 = log(SP500),
    Gold = log(Gold)
  ) %>%
  rename_with(~ paste0("log(", ., ")"), .cols = c("BTC", "NASDAQ100", "SP500", "Gold"))

# View the result
head(combined_data_log)

# Summary statistics for all numeric variables in combined_data_log
summary_table <- combined_data_log %>%
  summarise(
    across(where(is.numeric), list(
      non_missing_observations = ~sum(!is.na(.)),
      mean = ~mean(., na.rm = TRUE),
      sd = ~sd(., na.rm = TRUE),
      min = ~min(., na.rm = TRUE),
      max = ~max(., na.rm = TRUE)
    ), .names = "{.col}_{.fn}")
  ) %>%
  pivot_longer(
    everything(),
    names_to = c("Variable", ".value"),
    names_pattern = "^(.*)_(non_missing_observations|mean|sd|min|max)$"
  ) %>%
  select(Variable, non_missing_observations, mean, sd, min, max)

# Add variable descriptions and data sources manually
variable_descriptions <- tribble(
  ~Variable, ~Description, ~Source,
  "log(BTC)", "Natural logarithm of Bitcoin price", "CoinGecko",
  "log(NASDAQ100)", "Natural logarithm of NASDAQ 100 index value", "FRED",
  "log(SP500)", "Natural logarithm of S&P 500 index value", "FRED",
  "log(Gold)", "Natural logarithm of Gold price per ounce", "FRED",
  "USD_index", "Trade-weighted US Dollar index", "FRED",
  "CPIAUCSL", "Inflation Measure (CPI for All Urban Consumers: US Average)", "FRED",
  "GDP_growth", "Quarterly GDP growth rate (Interpolated Monthly)", "FRED",
  "IGREA", "Global Real Economic Activity Index", "FRED",
  "PCE", "Monthly Personal Consumption Expenditure Growth", "FRED",
  "Inflation_YoY", "Inflation Rate dervived from CPI", "FRED"
)

# Merge descriptions and sources with summary stats
final_summary_table <- summary_table %>%
  left_join(variable_descriptions, by = "Variable") %>%
  relocate(Variable, Description, Source, non_missing_observations, mean, sd, min, max)

# Display the final summary table
library(kableExtra)

final_summary_table %>%
  kbl(caption = "Summary Statistics of Variables") %>%
  kable_styling(bootstrap_options = c("striped", "hover", "condensed"))

#Create a graph for Bitcoin Price (log scale) vs. NASDAQ Index (log scale) vs. SP500 Index (log scale) vs Gold (log scale) Over Time
ggplot(data = combined_data_log, aes(x = Date)) +
  geom_line(aes(y = `log(BTC)`, color = "Bitcoin (log)"), size = 1) +
  geom_line(aes(y = `log(NASDAQ100)`, color = "NASDAQ 100 (log)"), size = 1) +
  geom_line(aes(y = `log(SP500)`, color = "S&P 500 (log)"), size = 1) +
  geom_line(aes(y = `log(Gold)`, color = "Gold (log)"), size = 1) +
  labs(
    title = "Bitcoin vs. NASDAQ vs. S&P 500 vs. Gold Over Time",
    x = "Date",
    y = "Log Prices",
    color = "Series"
  ) +
  scale_color_manual(values = c(
    "Bitcoin (log)" = "blue",
    "NASDAQ 100 (log)" = "red",
    "S&P 500 (log)" = "green",
    "Gold (log)" = "gold"
  )) +
  theme_minimal()

#Create a graph for Bitcoin Price (log scale) vs. SP500 Index (log scale) Over Time
# Filter data to remove missing values
scatter_data <- combined_data_log %>%
  select(`log(BTC)`, `log(SP500)`) %>%
  drop_na()

# Scatter plot between Bitcoin Returns vs. SP500 Returns
ggplot(scatter_data, aes(x = `log(SP500)`, y = `log(BTC)`)) +
  geom_point(color = "darkblue", alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "red", linetype = "dashed") +
  labs(
    title = "Scatter Plot: Bitcoin Returns vs. SP500 Returns",
    x = "SP 500 Returns (Log)",
    y = "Bitcoin Returns (Log)"
  ) +
  theme_minimal()

#Create a graph for Bitcoin Price (log scale) vs. NASDAQ100 Index (log scale) Over Time
# Filter data to remove missing values
scatter_data1 <- combined_data_log %>%
  select(`log(BTC)`, `log(NASDAQ100)`) %>%
  drop_na()

# Scatter plot between Bitcoin Returns vs. NASDAQ Returns
ggplot(scatter_data1, aes(x = `log(NASDAQ100)`, y = `log(BTC)`)) +
  geom_point(color = "darkblue", alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "red", linetype = "dashed") +
  labs(
    title = "Scatter Plot: Bitcoin Returns vs. NASDAQ100 Returns",
    x = "NASDAQ 100 Returns (Log)",
    y = "Bitcoin Returns (Log)"
  ) +
  theme_minimal()

#Bitcoin vs Gold returns (log values) (Scatter Plot)
# Filter data to remove missing values
scatter_data2 <- combined_data_log %>%
  select(`log(BTC)`, `log(Gold)`) %>%
  drop_na()

# create scatter plot
ggplot(scatter_data2, aes(x = `log(Gold)`, y = `log(BTC)`)) +
  geom_point(color = "darkblue", alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "red", linetype = "dashed") +
  labs(
    title = "Scatter Plot: Bitcoin Returns vs. Gold Returns",
    x = "Gold Returns (Log)",
    y = "Bitcoin Returns (Log)"
  ) +
  theme_minimal()

#Bitcoin Returns vs. YoY Inflation Over Time (Line Chart)
# Plot Bitcoin Returns vs. Inflation YoY % Over Time
ggplot(combined_data_log, aes(x = Date)) +
  geom_line(aes(y = `log(BTC)`, color = "Bitcoin Returns (Log Values)"), size = 1) +
  geom_line(aes(y = Inflation_YoY, color = "Inflation (YoY %)"), size = 1) +
  labs(
    title = "Bitcoin Returns vs. Inflation (YoY % Change) Over Time",
    x = "Date",
    y = "Value",
    color = "Legend"
  ) +
  scale_color_manual(values = c("Bitcoin Returns (Log Values)" = "blue", "Inflation (YoY %)" = "red")) +
  theme_minimal()

#Bitcoin Returns vs. USD Strength (Scatter Plot)
ggplot(combined_data_log, aes(x = `USD_index`, y = `log(BTC)`)) +
  geom_point(color = "blue", alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "red", linetype = "dashed") +
  labs(title = "Scatter Plot: Bitcoin Returns vs. Trade-Weighted USD Index",
       x = "USD Index", y = "Bitcoin Returns") +
  theme_minimal()

#Bitcoin Returns vs. Personal Consumption Expenditure (PCE))(Histogram)
ggplot(combined_data_log, aes(x = `log(BTC)`, fill = PCE > median(PCE))) +
  geom_density(alpha = 0.5) +
  labs(title = "Bitcoin Returns Distribution in High vs. Low PCE Growth Periods",
       x = "Bitcoin Returns", y = "Density", fill = "PCE Growth (Above/Below Median)") +
  scale_fill_manual(values = c("TRUE" = "blue", "FALSE" = "red")) +
  theme_minimal()

#Bitcoin Returns vs Time
ggplot(data = btc_data, aes(x = Date, y = price)) +
  geom_line(color = "blue", size = 1) +
  labs(
    title = "Bitcoin Returns Over Time",
    x = "Year",
    y = "Bitcoin Returns ($)"
  ) +
  theme_minimal()

#Bitcoin Market Cap vs Time
ggplot(data = btc_data, aes(x = Date, y = market_cap)) +
  geom_line(color = "blue", size = 1) +
  labs(
    title = "Bitcoin Market Capitalisation Over Time",
    x = "Year",
    y = "Bitcoin Market Capitalisation ($)"
  ) +
  theme_minimal()

# Ensure combined_data_log dataset exists and is cleaned
# Keep only relevant columns
regression_data <- combined_data_log %>%
  select(`log(BTC)`, `log(NASDAQ100)`, `log(SP500)`, Inflation_YoY, GDP_growth, 
         IGREA, USD_index, `log(Gold)`, `PCE`) %>%
  drop_na()  # Remove rows with missing values

# Rename dependent variable for clarity
colnames(regression_data)[1] <- "BTC_Returns"

# Run Multiple Linear Regression
btc_regression <- lm(BTC_Returns ~ `log(NASDAQ100)` + `log(SP500)` + `Inflation_YoY` + 
                       `GDP_growth` + `IGREA` + `USD_index` + `log(Gold)` + `PCE`, 
                     data = regression_data)

# Summary of Regression Model
summary(btc_regression)

# Check for Multicollinearity (Variance Inflation Factor - VIF)
vif_values <- vif(btc_regression)
print(vif_values)  # Values above 5 indicate multicollinearity issues

# Check for Heteroskedasticity using Breusch-Pagan Test
bptest(btc_regression)

# Residual Diagnostics - Check Normality of Residuals
shapiro.test(resid(btc_regression))  # p < 0.05 means residuals are not normal

# Run correlation between variables to confirm relationships
cor(regression_data %>% select(-BTC_Returns)) 

# Run Multiple Linear Regression
btc_regression1 <- lm(BTC_Returns ~ `log(NASDAQ100)` + `Inflation_YoY` + 
                       `GDP_growth` + `IGREA` + `USD_index` + `log(Gold)`, 
                     data = regression_data)

# Summary of Regression Model
summary(btc_regression1)

# Check for Multicollinearity (Variance Inflation Factor - VIF)
vif_values1 <- vif(btc_regression1)
print(vif_values1)  # Values above 5 indicate multicollinearity issues

# Check for Heteroskedasticity using Breusch-Pagan Test
bptest(btc_regression1)

# Residual Diagnostics - Check Normality of Residuals
shapiro.test(resid(btc_regression1))  # p < 0.05 means residuals are not normal

#Check correlation between log(NASDAQ100) and log(Gold)
cor(regression_data$`log(NASDAQ100)`, regression_data$`log(Gold)`)

# Run Multiple Linear Regression
btc_regression2 <- lm(BTC_Returns ~ `log(NASDAQ100)` + 
                        `GDP_growth` + `IGREA` + `USD_index`, 
                      data = regression_data)

# Summary of Regression Model
summary(btc_regression2)

#Check for multicollinearity
vif(btc_regression2)

# Check for Heteroskedasticity using Breusch-Pagan Test
bptest(btc_regression2)

# Residual Diagnostics - Check Normality of Residuals
shapiro.test(resid(btc_regression2))  # p < 0.05 means residuals are not normal

# Apply robust standard errors
install.packages(c("sandwich"))
library(sandwich)
coeftest(btc_regression2, vcov = vcovHC(btc_regression2, type = "HC"))

# Histogram of Residuals
ggplot(data = data.frame(residuals = resid(btc_regression2)), aes(x = residuals)) +
  geom_histogram(binwidth = 0.1, fill = "blue", alpha = 0.7) +
  labs(title = "Histogram of Residuals", x = "Residuals", y = "Frequency") +
  theme_minimal()

# Q-Q Plot
qqnorm(resid(btc_regression2))
qqline(resid(btc_regression2), col = "red")

#Residuals vs Fitted Plot 
ggplot(data = data.frame(fitted = fitted(btc_regression2), residuals = resid(btc_regression2)), aes(x = fitted, y = residuals)) +
  geom_point(color = "blue", alpha = 0.6) +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  labs(title = "Residuals vs. Fitted Values", x = "Fitted Values", y = "Residuals") +
  theme_minimal()

#Scale-Location (Homoskedasticity Plot)
ggplot(data = data.frame(fitted = fitted(btc_regression2), sqrt_resid = sqrt(abs(resid(btc_regression2)))), aes(x = fitted, y = sqrt_resid)) +
  geom_point(color = "blue", alpha = 0.6) +
  geom_smooth(method = "loess", color = "red") +
  labs(title = "Scale-Location Plot", x = "Fitted Values", y = "√|Residuals|") +
  theme_minimal()


#Perform VAR(Vector Autoregression) or VECM(Vector Error Correction Model) Analysis
#Download and install libraries to convert data to time series
install.packages(c("vars","forecast","urca"))
library(vars)
library(forecast)
library(urca)

# Convert to time series (Assume monthly data)
regression_ts <- ts(regression_data[, c("BTC_Returns", "log(NASDAQ100)", "GDP_growth", "IGREA", "USD_index")], 
                    start = c(2016, 1), frequency = 12)  # Modify start date accordingly

# Perform Augmented Dickey-Fuller (ADF) Test
adf.test(regression_ts[, "BTC_Returns"])  # Test Bitcoin returns
adf.test(regression_ts[, "log(NASDAQ100)"])  # Test Nasdaq
adf.test(regression_ts[, "GDP_growth"])  # Test GDP
adf.test(regression_ts[, "IGREA"])  # Test IGREA
adf.test(regression_ts[, "USD_index"])  # Test USD Index

# Apply first differencing to non-stationary variables
regression_ts_diff <- diff(regression_ts)

# Re-run the ADF test after differencing
adf.test(regression_ts_diff[, "BTC_Returns"])  # Test Bitcoin returns
adf.test(regression_ts_diff[, "log(NASDAQ100)"])  # Test Nasdaq 100
adf.test(regression_ts_diff[, "IGREA"])  # Test IGREA
adf.test(regression_ts_diff[, "USD_index"])  # Test USD Index

# Perform Johansen Cointegration Test to decide whether to use VAR or VECM
coint_test <- ca.jo(regression_ts, type = "trace", K = 2, ecdet = "const")

# View test results
summary(coint_test)

# Load the necessary package
install.packages(c("tsDyn"))
library(tsDyn)

# Fit the VECM model with 1 cointegrating relationship (r = 1) and 2 lags
vecm_model <- VECM(regression_ts, lag = 2, r = 1, estim = "ML")

# View model summary
summary(vecm_model)

# Convert the VECM model into a VAR representation as VECM() does not support IRF computation directly
var_model <- vec2var(coint_test)  # coint_test is your Johansen cointegration test object

colnames(var_model$y)  # Display names of endogenous variables

# Compute impulse response functions for all independent variables
irf_nasdaq <- irf(var_model, impulse = "log.NASDAQ100.", response = "BTC_Returns", n.ahead = 12, boot = TRUE)
irf_gdp <- irf(var_model, impulse = "GDP_growth", response = "BTC_Returns", n.ahead = 12, boot = TRUE)
irf_igrea <- irf(var_model, impulse = "IGREA", response = "BTC_Returns", n.ahead = 12, boot = TRUE)
irf_usd <- irf(var_model, impulse = "USD_index", response = "BTC_Returns", n.ahead = 12, boot = TRUE)

# Save Nasdaq IRF as PNG
png("IRF_Nasdaq100.png", width = 800, height = 600, res = 150)
plot(irf_nasdaq, main = "IRF: Shock to Nasdaq 100 on BTC Returns")
dev.off()

# Save GDP Growth IRF as PNG
png("IRF_GDP_Growth.png", width = 800, height = 600, res = 150)
plot(irf_gdp, main = "IRF: Shock to GDP Growth on BTC Returns")
dev.off()

# Save IGREA IRF as PNG
png("IRF_IGREA.png", width = 800, height = 600, res = 150)
plot(irf_igrea, main = "IRF: Shock to Global Economic Activity on BTC Returns")
dev.off()

# Save USD Index IRF as PNG
png("IRF_USD_Index.png", width = 800, height = 600, res = 150)
plot(irf_usd, main = "IRF: Shock to USD Index on BTC Returns")
dev.off()


