#AMFE PROJECT - NIFTY 50 CLOSING PRICE DATA....

#installing readxl package for reading excel files
install.packages('readxl')
library(readxl)
#reading the data set
nifty_50_historical <- read_excel("/Users/samrat/Desktop/New Folder with Items/FINAL DATA.xlsx")
View(nifty_50_historical)
data <- nifty_50_historical
View(data)
#plotting the level data
par(mfrow = c(1, 1))
plot(nifty_50_historical, type = "l",              # Type of plot (line)
               col = "red",            # Line color
               lwd = 2,                 # Line width
               pch = 16,                # Point character (for data points)
               xlab = "Years",   # X-axis label
               ylab = "Nifty 50",   # Y-axis label
               main = "Nifty 50 Closing Prices",  # Title
)
#installing package for time series
install.packages('tseries')
library(tseries)
#checking for stationarity in the level data
data <- ts(data$Price, start = c(as.numeric(format(min(data$Date), "%Y")), as.numeric(format(min(data$Date), "%m"))), frequency = 365)
result <- adf.test(data)
View(result)
#the level data is not stationary
#so using first difference
diff_data <- diff(data)
result <- adf.test(diff_data)
View(result)
#first difference is stationary
install.packages('ggplot')
library(ggplot2)
options(repr.plot.width = 15, repr.plot.height = 5, repr.plot.res = 120)
par(mfrow = c(1, 3))
#plot the acf and pacf plots
plot(diff_data, main = '1st Differencing')
acf(diff_data, main = 'PACF of 1st Differencing', ylim = c(0, 5))
acf(diff_data, main = 'ACF of 1st Differencing', ylim = c(0, 1.2))
#we see no significant spikes 
hist(diff_data)
#confirming it is a white noise following mean 0 and variance sigma sq.

# Ljung-Box test with lag 10 
lag_value <- 10
result <- Box.test(diff_data, lag = lag_value, type = "Ljung-Box")
print(result)
#confirming it is a white noise

#checking with auto arima
library(forecast)
best_arima_model <- auto.arima(diff_data)
print(best_arima_model)
#(0,0,0) confirms the white noise
#seasonal arima (0,0,2)[12] is observed
forecast_values <- forecast(best_arima_model, h = 12)  # Forecast for the next 5 periods
#forecasting using the sarimax model
print(forecast_values)


#repeating the steps for checking if a different transformation can be modelled.

#calculating returns in the same dataset
data$returns <- round((data$Price / lag(data$Price)) - 1, digits = 6)
View(data)

#alternatively importing the return dataset
nifty_50_returns <- read_excel("/Users/samrat/Downloads/finaldata2.xlsx")
View(nifty_50_returns)
data <-nifty_50_returns
returns <- ts(data$returns, start = c(as.numeric(format(min(data$Date), "%Y")), as.numeric(format(min(data$Date), "%m"))), frequency = 365)
result <- adf.test(returns)
View(result)
#returns are stationary

#acf and pacf plots of returns
layout(matrix(c(1,2,1,3), nrow = 2))
#plot the acf and pacf plots
plot(returns, main = 'returns')
acf(returns, main = 'PACF of returns', ylim = c(0, 5))
acf(returns, main = 'ACF of returns', ylim = c(0, 1.2))


#end of code
























