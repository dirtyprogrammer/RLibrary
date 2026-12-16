#Program 9: Time Series Analysis using ARIMA and Seasonal Decomposition
packages <- c("forecast", "ggplot2", "TSA", "tseries")

for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
  }
}

library(forecast)
library(ggplot2)
library(TSA)
library(tseries)

perform_eda <- function(ts_data, dataset_name) {
  cat("\nExploratory Data Analysis for", dataset_name, "\n")
  print(summary(ts_data))
  
  plot(ts_data, xlab = "Time", ylab = "Values",
       col = "blue", lwd = 2)
  title(main = paste(dataset_name, "Time Series"))
  
  acf(ts_data, main = paste("ACF of", dataset_name))
  pacf(ts_data, main = paste("PACF of", dataset_name))
}

decompose_ts <- function(ts_data, dataset_name) {
  cat("\nDecomposing Time Series for", dataset_name, "\n")
  decomposition <- decompose(ts_data)
  plot(decomposition)
  title(main = paste("Time Series Decomposition -", dataset_name))
  return(decomposition)
}

fit_arima <- function(ts_data, dataset_name) {
  cat("\nFitting ARIMA Model for", dataset_name, "\n")
  
  adf_result <- adf.test(ts_data)
  cat("ADF Test p-value:", adf_result$p.value, "\n")
  
  if (adf_result$p.value > 0.05) {
    cat("The series may be non-stationary.\n")
  } else {
    cat("ADF test rejects the unit-root null hypothesis.\n")
  }
  
  auto_model <- auto.arima(
    ts_data,
    seasonal = FALSE,
    stepwise = FALSE,
    approximation = FALSE
  )
  
  print(summary(auto_model))
  return(auto_model)
}

fit_sarima <- function(ts_data, dataset_name) {
  cat("\nFitting SARIMA Model for", dataset_name, "\n")
  
  auto_sarima <- auto.arima(
    ts_data,
    seasonal = TRUE,
    stepwise = FALSE,
    approximation = FALSE
  )
  
  print(summary(auto_sarima))
  return(auto_sarima)
}

compare_models <- function(arima_model, sarima_model,
                           test_data, dataset_name) {
  cat("\nComparing ARIMA and SARIMA Models for",
      dataset_name, "\n")
  
  h <- length(test_data)
  
  arima_forecast <- forecast(arima_model, h = h)
  sarima_forecast <- forecast(sarima_model, h = h)
  
  arima_accuracy <- accuracy(arima_forecast, test_data)
  sarima_accuracy <- accuracy(sarima_forecast, test_data)
  
  cat("\nARIMA Forecast Accuracy:\n")
  print(arima_accuracy)
  
  cat("\nSARIMA Forecast Accuracy:\n")
  print(sarima_accuracy)
  
  return(list(
    arima_forecast = arima_forecast,
    sarima_forecast = sarima_forecast,
    arima_accuracy = arima_accuracy,
    sarima_accuracy = sarima_accuracy
  ))
}

plot_forecast_comparison <- function(actual_values,
                                     arima_forecast,
                                     sarima_forecast,
                                     dataset_name) {
  actual <- as.numeric(actual_values)
  arima_pred <- as.numeric(arima_forecast)
  sarima_pred <- as.numeric(sarima_forecast)
  
  if (length(actual) != length(arima_pred) ||
      length(actual) != length(sarima_pred)) {
    stop("Actual and forecast values must have equal lengths.")
  }
  
  arima_rmse <- sqrt(mean((actual - arima_pred)^2))
  sarima_rmse <- sqrt(mean((actual - sarima_pred)^2))
  
  if (arima_rmse < sarima_rmse) {
    arima_color <- "green"
    sarima_color <- "red"
  } else {
    arima_color <- "red"
    sarima_color <- "green"
  }
  
  time_index <- seq_along(actual)
  
  plot(
    x = time_index,
    y = actual,
    type = "b",
    col = "blue",
    pch = 16,
    lwd = 2,
    xlab = "Test Period",
    ylab = "Values",
    main = paste("Forecast Comparison -", dataset_name)
  )
  
  lines(time_index, arima_pred, type = "l",
        col = arima_color, lty = 2, lwd = 2)
  
  lines(time_index, sarima_pred, type = "l",
        col = sarima_color, lty = 3, lwd = 2)
  
  legend(
    "topleft",
    legend = c(
      "Actual Values",
      paste("ARIMA RMSE =", round(arima_rmse, 2)),
      paste("SARIMA RMSE =", round(sarima_rmse, 2))
    ),
    col = c("blue", arima_color, sarima_color),
    lty = c(1, 2, 3),
    lwd = c(2, 2, 2),
    pch = c(16, NA, NA)
  )
  
  cat("\nForecast Comparison Results:\n")
  cat("ARIMA RMSE:", arima_rmse, "\n")
  cat("SARIMA RMSE:", sarima_rmse, "\n")
  
  if (arima_rmse < sarima_rmse) {
    cat("ARIMA performs better on test data.\n")
  } else {
    cat("SARIMA performs better on test data.\n")
  }
}

analyze_dataset <- function(ts_data, dataset_name) {
  cat("\n====================================\n")
  cat("ANALYSIS OF", dataset_name, "\n")
  cat("====================================\n")
  
  perform_eda(ts_data, dataset_name)
  
  decomposition <- decompose_ts(ts_data, dataset_name)
  
  h <- 12
  train_data <- head(ts_data, length(ts_data) - h)
  test_data <- tail(ts_data, h)
  
  arima_model <- fit_arima(train_data, dataset_name)
  sarima_model <- fit_sarima(train_data, dataset_name)
  
  comparison <- compare_models(
    arima_model,
    sarima_model,
    test_data,
    dataset_name
  )
  
  plot_forecast_comparison(
    test_data,
    comparison$arima_forecast$mean,
    comparison$sarima_forecast$mean,
    dataset_name
  )
  
  final_arima <- fit_arima(
    ts_data,
    paste(dataset_name, "Full Data")
  )
  
  final_sarima <- fit_sarima(
    ts_data,
    paste(dataset_name, "Full Data")
  )
  
  future_arima <- forecast(final_arima, h = 12)
  future_sarima <- forecast(final_sarima, h = 12)
  
  plot(future_arima, col = "blue")
  title(main = paste(dataset_name, "ARIMA Forecast"))
  
  plot(future_sarima, col = "red")
  title(main = paste(dataset_name, "SARIMA Forecast"))
  
  return(list(
    decomposition = decomposition,
    arima_model = final_arima,
    sarima_model = final_sarima,
    comparison = comparison,
    future_arima = future_arima,
    future_sarima = future_sarima
  ))
}

data("AirPassengers")
air_data <- AirPassengers

cat("\n---------- AIRPASSENGERS DATASET ----------\n")

air_results <- analyze_dataset(
  air_data,
  "AirPassengers"
)

cat("\nAirPassengers ARIMA Forecast:\n")
print(air_results$future_arima)

cat("\nAirPassengers SARIMA Forecast:\n")
print(air_results$future_sarima)

data("milk", package = "TSA")
milk_data <- milk

cat("\n---------- MILK PRODUCTION DATASET ----------\n")

milk_results <- analyze_dataset(
  milk_data,
  "Monthly Milk Production"
)

cat("\nMilk Production ARIMA Forecast:\n")
print(milk_results$future_arima)

cat("\nMilk Production SARIMA Forecast:\n")
print(milk_results$future_sarima)

cat("\nTIME SERIES ANALYSIS COMPLETED SUCCESSFULLY!\n")
