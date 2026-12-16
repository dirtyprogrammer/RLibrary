#Program 9: Time Series Analysis using ARIMA and Seasonal Decomposition
library(forecast)
library(tseries)
library(TSA)

data("milk", package="TSA")

analyse <- function(x, name, type) {
  print(summary(x))
  cat("Start:", start(x), "End:", end(x),
      "Frequency:", frequency(x), "Missing:", sum(is.na(x)))
  
  plot(x, main=paste(name, "- Time Series"),
       col="steelblue", lwd=2)
  
  par(mfrow=c(1,2))
  acf(x, lag.max=36)
  pacf(x, lag.max=36)
  par(mfrow=c(1,1))
  
  plot(decompose(x, type=type))
  
  p <- c(adf.test(x)$p.value, adf.test(diff(x))$p.value)
  
  print(data.frame(
    Series=c("Original", "First difference"),
    ADF_p_value=round(p,4),
    Stationary=p < 0.05
  ))
  
  n <- length(x)
  train <- window(x, end=time(x)[n-12])
  test <- window(x, start=time(x)[n-11])
  
  model <- auto.arima(train, seasonal=FALSE)
  print(model)
  
  f <- forecast(model, h=12)
  print(accuracy(f, test)["Test set", c("RMSE","MAE","MAPE")])
  
  plot(f, main=paste(name, "- ARIMA"))
  lines(test, col="red", lwd=2)
}

analyse(AirPassengers, "AirPassengers", "multiplicative")
analyse(milk, "Milk Production", "additive")
