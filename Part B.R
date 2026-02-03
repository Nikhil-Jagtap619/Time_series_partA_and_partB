# Load necessary library
library(forecast)
library(tseries)

# Inputting the Sales data (Lakhs) from Jan 2016 to Dec 2020
sales_data <- c(120, 118, 125, 130, 135, 145, 145, 148, 150, 165, 180, 190, # 2016
                125, 122, 130, 135, 140, 145, 150, 152, 155, 170, 185, 195, # 2017
                130, 128, 135, 140, 145, 150, 155, 158, 160, 175, 190, 200, # 2018
                135, 132, 140, 145, 150, 155, 160, 162, 165, 180, 195, 210, # 2019
                140, 138, 145, 120, 125, 140, 150, 155, 158, 170, 185, 195) # 2020

# Create time series object (Frequency = 12 for monthly data)
sales_ts <- ts(sales_data, start=c(2016, 1), frequency=12)

# Plot the time series
plot(sales_ts, main="Monthly Retail Sales (2016-2020)", ylab="Sales (Lakhs)", xlab="Year", col="blue", lwd=2)

# Seasonal and Non-seasonal differencing
# Seasonal differencing (D=1)
sales_seasonal_diff <- diff(sales_ts, lag=12)

# Non-seasonal differencing (d=1) to remove trend
sales_final_diff <- diff(sales_seasonal_diff)

# Check for stationarity
plot(sales_final_diff, main="Stationary Differenced Data")
adf.test(sales_final_diff)

# ACF and PACF Plots
par(mfrow=c(1,2))
acf(sales_final_diff, main="ACF Plot")
pacf(sales_final_diff, main="PACF Plot")

# Fit SARIMA Model
fit <- auto.arima(sales_ts, seasonal=TRUE)
summary(fit)

# Residual Diagnostics
checkresiduals(fit)


# Forecast for the next 12 monthsŚŚ
par(mfrow=c(1,1))
forecast_2021 <- forecast(fit, h=12)
plot(forecast_2021, main="Sales Forecast for 2021", ylab="Sales (Lakhs)")
print(forecast_2021)
