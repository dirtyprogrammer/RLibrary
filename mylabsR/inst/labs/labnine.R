# ==========================================================
# TIME SERIES ANALYSIS USING ARIMA AND SARIMA
# R VERSION 4.6.1
# DATASETS: AIRPASSENGERS AND MILK PRODUCTION
# ==========================================================

# 1. INSTALL AND LOAD REQUIRED PACKAGES
# ==========================================================
packages &lt;- c(&quot;forecast&quot;, &quot;ggplot2&quot;, &quot;TSA&quot;, &quot;tseries&quot;)
for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
  }
}
## Registered S3 methods overwritten by &#39;TSA&#39;:
## method from
## fitted.Arima forecast
## plot.Arima forecast
## Registered S3 method overwritten by &#39;quantmod&#39;:
## method from
## as.zoo.data.frame zoo
library(forecast)
library(ggplot2)
library(TSA)
##
## Attaching package: &#39;TSA&#39;
## The following objects are masked from &#39;package:stats&#39;:
##
## acf, arima
## The following object is masked from &#39;package:utils&#39;:
##
## tar
library(tseries)

# ==========================================================
# 2. EXPLORATORY DATA ANALYSIS FUNCTION
# ==========================================================
perform_eda &lt;- function(ts_data, dataset_name) {
  cat(&quot;\nExploratory Data Analysis for&quot;, dataset_name, &quot;\n&quot;)
  print(summary(ts_data))
  
  # Time series plot
  plot(
    ts_data,
    xlab = &quot;Time&quot;,
    ylab = &quot;Values&quot;,
    col = &quot;blue&quot;,
    lwd = 2
  )
  title(main = paste(dataset_name, &quot;Time Series&quot;))
  # ACF plot
  acf(
    ts_data,
    main = paste(&quot;ACF of&quot;, dataset_name)
  )
  # PACF plot
  pacf(
    ts_data,
    main = paste(&quot;PACF of&quot;, dataset_name)
  )
}

# ==========================================================
# 3. TIME SERIES DECOMPOSITION FUNCTION
# ==========================================================
decompose_ts &lt;- function(ts_data, dataset_name) {
  cat(&quot;\nDecomposing Time Series for&quot;, dataset_name, &quot;\n&quot;)
  decomposition &lt;- decompose(ts_data)
  # Plot decomposition
  plot(decomposition)
  title(
    main = paste(&quot;Time Series Decomposition -&quot;, dataset_name)
  )
  return(decomposition)
}

# ==========================================================
# 4. ARIMA MODEL FUNCTION
# ==========================================================
fit_arima &lt;- function(ts_data, dataset_name) {
  cat(&quot;\nFitting ARIMA Model for&quot;, dataset_name, &quot;\n&quot;)
  # ADF test
  adf_result &lt;- adf.test(ts_data)
  cat(&quot;ADF Test p-value:&quot;, adf_result$p.value, &quot;\n&quot;)
  if (adf_result$p.value &gt; 0.05) {
    
    cat(&quot;The series may be non-stationary.\n&quot;)
  } else {
    cat(&quot;ADF test rejects the unit-root null hypothesis.\n&quot;)
  }
  # Automatic ARIMA model selection
  auto_model &lt;- auto.arima(
    ts_data,
    seasonal = FALSE,
    stepwise = FALSE,
    approximation = FALSE
  )
  print(summary(auto_model))
  return(auto_model)
}

# ==========================================================
# 5. SARIMA MODEL FUNCTION
# ==========================================================
fit_sarima &lt;- function(ts_data, dataset_name) {
  cat(&quot;\nFitting SARIMA Model for&quot;, dataset_name, &quot;\n&quot;)
  auto_sarima &lt;- auto.arima(
    ts_data,
    seasonal = TRUE,
    stepwise = FALSE,
    approximation = FALSE
  )
  print(summary(auto_sarima))
  return(auto_sarima)
}

# ==========================================================
# 6. MODEL COMPARISON FUNCTION
# ==========================================================
compare_models &lt;- function(
    arima_model,
    sarima_model,
    test_data,
    dataset_name
) {
  cat(&quot;\nComparing ARIMA and SARIMA Models for&quot;,
      dataset_name, &quot;\n&quot;)
  h &lt;- length(test_data)
  # ARIMA forecast
  arima_forecast &lt;- forecast(
    arima_model,
    h = h
    
  )
  # SARIMA forecast
  sarima_forecast &lt;- forecast(
    sarima_model,
    h = h
  )
  # Calculate accuracy
  arima_accuracy &lt;- accuracy(
    arima_forecast,
    test_data
  )
  sarima_accuracy &lt;- accuracy(
    sarima_forecast,
    test_data
  )
  cat(&quot;\nARIMA Forecast Accuracy:\n&quot;)
  print(arima_accuracy)
  cat(&quot;\nSARIMA Forecast Accuracy:\n&quot;)
  print(sarima_accuracy)
  return(list(
    arima_forecast = arima_forecast,
    sarima_forecast = sarima_forecast,
    arima_accuracy = arima_accuracy,
    sarima_accuracy = sarima_accuracy
  ))
}

# ==========================================================
# 7. CORRECTED FORECAST COMPARISON PLOT FUNCTION
# ==========================================================
plot_forecast_comparison &lt;- function(
    actual_values,
    arima_forecast,
    sarima_forecast,
    dataset_name
) {
  # Convert time series into numeric vectors
  actual &lt;- as.numeric(actual_values)
  arima_pred &lt;- as.numeric(arima_forecast)
  sarima_pred &lt;- as.numeric(sarima_forecast)
  # Check lengths
  if (length(actual) != length(arima_pred) ||
      length(actual) != length(sarima_pred)) {
    stop(&quot;Actual and forecast values must have equal lengths.&quot;)
  }
  # Calculate RMSE
  arima_rmse &lt;- sqrt(
    
    mean((actual - arima_pred)^2)
  )
  sarima_rmse &lt;- sqrt(
    mean((actual - sarima_pred)^2)
  )
  # Select colors
  if (arima_rmse &lt; sarima_rmse) {
    arima_color &lt;- &quot;green&quot;
    sarima_color &lt;- &quot;red&quot;
  } else {
    arima_color &lt;- &quot;red&quot;
    sarima_color &lt;- &quot;green&quot;
  }
  # Create numeric time index
  time_index &lt;- seq_along(actual)
  # Plot actual values
  plot(
    x = time_index,
    y = actual,
    type = &quot;b&quot;,
    col = &quot;blue&quot;,
    pch = 16,
    lwd = 2,
    xlab = &quot;Test Period&quot;,
    ylab = &quot;Values&quot;,
    main = paste(&quot;Forecast Comparison -&quot;, dataset_name)
  )
  # Add ARIMA forecast
  lines(
    x = time_index,
    y = arima_pred,
    type = &quot;l&quot;,
    col = arima_color,
    lty = 2,
    lwd = 2
  )
  # Add SARIMA forecast
  lines(
    x = time_index,
    y = sarima_pred,
    type = &quot;l&quot;,
    col = sarima_color,
    lty = 3,
    lwd = 2
  )
  # Add legend
  legend(
    &quot;topleft&quot;,
    legend = c(
      &quot;Actual Values&quot;,
      paste(&quot;ARIMA RMSE =&quot;, round(arima_rmse, 2)),
      paste(&quot;SARIMA RMSE =&quot;, round(sarima_rmse, 2))
    ),
    
    col = c(&quot;blue&quot;, arima_color, sarima_color),
    lty = c(1, 2, 3),
    lwd = c(2, 2, 2),
    pch = c(16, NA, NA)
  )
  # Print RMSE
  cat(&quot;\nForecast Comparison Results:\n&quot;)
  cat(&quot;ARIMA RMSE:&quot;, arima_rmse, &quot;\n&quot;)
  cat(&quot;SARIMA RMSE:&quot;, sarima_rmse, &quot;\n&quot;)
  if (arima_rmse &lt; sarima_rmse) {
    cat(&quot;ARIMA performs better on test data.\n&quot;)
  } else {
    cat(&quot;SARIMA performs better on test data.\n&quot;)
  }
}

# ==========================================================
# 8. COMPLETE DATASET ANALYSIS FUNCTION
# ==========================================================
analyze_dataset &lt;- function(ts_data, dataset_name) {
  cat(&quot;\n====================================\n&quot;)
  cat(&quot;ANALYSIS OF&quot;, dataset_name, &quot;\n&quot;)
  cat(&quot;====================================\n&quot;)
  # Step 1: EDA
  perform_eda(ts_data, dataset_name)
  # Step 2: Decomposition
  decomposition &lt;- decompose_ts(
    ts_data,
    dataset_name
  )
  # Step 3: Training and testing split
  h &lt;- 12
  train_data &lt;- head(
    ts_data,
    length(ts_data) - h
  )
  test_data &lt;- tail(
    ts_data,
    h
  )
  # Step 4: Fit ARIMA
  arima_model &lt;- fit_arima(
    train_data,
    dataset_name
  )
  # Step 5: Fit SARIMA
  
  sarima_model &lt;- fit_sarima(
    train_data,
    dataset_name
  )
  # Step 6: Compare models
  comparison &lt;- compare_models(
    arima_model,
    sarima_model,
    test_data,
    dataset_name
  )
  # Step 7: Forecast comparison plot
  plot_forecast_comparison(
    test_data,
    comparison$arima_forecast$mean,
    comparison$sarima_forecast$mean,
    dataset_name
  )
  # Step 8: Fit final ARIMA using complete data
  final_arima &lt;- fit_arima(
    ts_data,
    paste(dataset_name, &quot;Full Data&quot;)
  )
  # Step 9: Fit final SARIMA using complete data
  final_sarima &lt;- fit_sarima(
    ts_data,
    paste(dataset_name, &quot;Full Data&quot;)
  )
  # Step 10: Forecast next 12 periods
  future_arima &lt;- forecast(
    final_arima,
    h = 12
  )
  future_sarima &lt;- forecast(
    final_sarima,
    h = 12
  )
  # Step 11: Plot ARIMA forecast
  plot(
    future_arima,
    col = &quot;blue&quot;
  )
  title(
    main = paste(dataset_name, &quot;ARIMA Forecast&quot;)
  )
  # Step 12: Plot SARIMA forecast
  plot(
    future_sarima,
    col = &quot;red&quot;
  )
  
  title(
    main = paste(dataset_name, &quot;SARIMA Forecast&quot;)
  )
  # Return results
  return(list(
    decomposition = decomposition,
    arima_model = final_arima,
    sarima_model = final_sarima,
    comparison = comparison,
    future_arima = future_arima,
    future_sarima = future_sarima
  ))
}

# ==========================================================
# PART A: AIRPASSENGERS DATASET
# ==========================================================
data(&quot;AirPassengers&quot;)
air_data &lt;- AirPassengers
cat(&quot;\n---------- AIRPASSENGERS DATASET ----------\n&quot;)
##
## ---------- AIRPASSENGERS DATASET ----------
air_results &lt;- analyze_dataset(
  air_data,
  &quot;AirPassengers&quot;
)
##
## ====================================
## ANALYSIS OF AirPassengers
## ====================================
##
## Exploratory Data Analysis for AirPassengers
## Min. 1st Qu. Median Mean 3rd Qu. Max.
## 104.0 180.0 265.5 280.3 360.5 622.0

##
## Decomposing Time Series for AirPassengers

##
## Fitting ARIMA Model for AirPassengers
## Warning in adf.test(ts_data): p-value smaller than printed p-value
## ADF Test p-value: 0.01
## ADF test rejects the unit-root null hypothesis.
## Series: ts_data
## ARIMA(2,1,3)
##
## Coefficients:
## ar1 ar2 ma1 ma2 ma3
## 1.6253 -0.8874 -1.6288 0.5528 0.2155
## s.e. 0.0495 0.0519 0.1114 0.2169 0.1140
##
## sigma^2 = 613.8: log likelihood = -606.15
## AIC=1224.3 AICc=1224.98 BIC=1241.56
##
## Training set error measures:
## ME RMSE MAE MPE MAPE MASE ACF1
## Training set 5.097992 24.20596 18.77332 1.504532 6.977536 0.6165293 -0.06364736
##
## Fitting SARIMA Model for AirPassengers
## Series: ts_data
## ARIMA(0,1,3)(0,1,0)[12]
##
## Coefficients:
## ma1 ma2 ma3
## -0.2532 0.1373 -0.2420
## s.e. 0.0906 0.1052 0.0994
##
## sigma^2 = 106.7: log likelihood = -445.35
## AIC=898.7 AICc=899.05 BIC=909.81
##
## Training set error measures:
## ME RMSE MAE MPE MAPE MASE ACF1
## Training set 0.7015035 9.685517 7.337961 0.1706538 2.81247 0.240984 0.0112041
##

## Comparing ARIMA and SARIMA Models for AirPassengers
##
## ARIMA Forecast Accuracy:
## ME RMSE MAE MPE MAPE MASE
## Training set 5.0979925 24.20596 18.77332 1.504532 6.977536 0.6165293
## Test set -0.3467885 59.75203 48.41782 -1.735515 9.885678 1.5900762
## ACF1 Theil&#39;s U
## Training set -0.06364736 NA
## Test set 0.65882430 1.114138
##
## SARIMA Forecast Accuracy:
## ME RMSE MAE MPE MAPE MASE
## Training set 0.7015035 9.685517 7.337961 0.1706538 2.812470 0.2409840
## Test set -15.7199641 22.961895 17.906932 -3.6832134 4.054089 0.5880766
## ACF1 Theil&#39;s U
## Training set 0.01120410 NA
## Test set 0.08414148 0.5126851

##
## Forecast Comparison Results:
## ARIMA RMSE: 59.75203
## SARIMA RMSE: 22.96189
## SARIMA performs better on test data.
##
## Fitting ARIMA Model for AirPassengers Full Data
## Warning in adf.test(ts_data): p-value smaller than printed p-value
## ADF Test p-value: 0.01
## ADF test rejects the unit-root null hypothesis.
## Series: ts_data
## ARIMA(0,1,4)
##
## Coefficients:
## ma1 ma2 ma3 ma4
## 0.3188 -0.2120 -0.2313 -0.4455
## s.e. 0.0760 0.0964 0.0688 0.0947
##

## sigma^2 = 816.2: log likelihood = -680.93
## AIC=1371.85 AICc=1372.29 BIC=1386.67
##
## Training set error measures:
## ME RMSE MAE MPE MAPE MASE ACF1
## Training set 5.712871 28.06834 21.46989 1.655755 7.533037 0.6702992 -0.04891044
##
## Fitting SARIMA Model for AirPassengers Full Data
## Series: ts_data
## ARIMA(2,1,1)(0,1,0)[12]
##
## Coefficients:
## ar1 ar2 ma1
## 0.5960 0.2143 -0.9819
## s.e. 0.0888 0.0880 0.0292
##
## sigma^2 = 132.3: log likelihood = -504.92
## AIC=1017.85 AICc=1018.17 BIC=1029.35
##
## Training set error measures:
## ME RMSE MAE MPE MAPE MASE ACF1
## Training set 1.3423 10.84619 7.86754 0.420698 2.800458 0.245628 -0.00124847

# Display future forecasts
cat(&quot;\nAirPassengers ARIMA Forecast:\n&quot;)
##
## AirPassengers ARIMA Forecast:
print(air_results$future_arima)
## Point Forecast Lo 80 Hi 80 Lo 95 Hi 95
## Jan 1961 482.4866 445.8744 519.0989 426.4930 538.4803
## Feb 1961 475.9787 415.3837 536.5737 383.3067 568.6507
## Mar 1961 491.5056 418.6095 564.4016 380.0207 602.9905
## Apr 1961 471.2272 391.5956 550.8588 349.4411 593.0133
## May 1961 471.2272 390.0544 552.4000 347.0841 595.3703
## Jun 1961 471.2272 388.5419 553.9125 344.7710 597.6834
## Jul 1961 471.2272 387.0566 555.3978 342.4994 599.9550

## Aug 1961 471.2272 385.5971 556.8573 340.2672 602.1872
## Sep 1961 471.2272 384.1620 558.2924 338.0725 604.3819
## Oct 1961 471.2272 382.7502 559.7042 335.9133 606.5411
## Nov 1961 471.2272 381.3606 561.0938 333.7881 608.6663
## Dec 1961 471.2272 379.9921 562.4623 331.6952 610.7592
cat(&quot;\nAirPassengers SARIMA Forecast:\n&quot;)
##
## AirPassengers SARIMA Forecast:
print(air_results$future_sarima)
## Point Forecast Lo 80 Hi 80 Lo 95 Hi 95
## Jan 1961 445.6349 430.8903 460.3795 423.0851 468.1847
## Feb 1961 420.3950 403.0907 437.6993 393.9304 446.8596
## Mar 1961 449.1983 429.7726 468.6240 419.4892 478.9074
## Apr 1961 491.8399 471.0270 512.6529 460.0092 523.6707
## May 1961 503.3945 481.5559 525.2330 469.9953 536.7937
## Jun 1961 566.8624 544.2637 589.4612 532.3007 601.4242
## Jul 1961 654.2602 631.0820 677.4383 618.8122 689.7081
## Aug 1961 638.5975 614.9704 662.2246 602.4630 674.7320
## Sep 1961 540.8837 516.9028 564.8647 504.2081 577.5594
## Oct 1961 494.1266 469.8624 518.3909 457.0177 531.2356
## Nov 1961 423.3327 398.8381 447.8273 385.8715 460.7939
## Dec 1961 465.5076 440.8229 490.1923 427.7556 503.2596
# ==========================================================
# PART B: MILK PRODUCTION DATASET
# ==========================================================
data(&quot;milk&quot;, package = &quot;TSA&quot;)
milk_data &lt;- milk
cat(&quot;\n---------- MILK PRODUCTION DATASET ----------\n&quot;)
##
## ---------- MILK PRODUCTION DATASET ----------
milk_results &lt;- analyze_dataset(
  milk_data,
  &quot;Monthly Milk Production&quot;
)
##
## ====================================
## ANALYSIS OF Monthly Milk Production
## ====================================
##
## Exploratory Data Analysis for Monthly Milk Production
## milk
## Min. :1236
## 1st Qu.:1420
## Median :1504
## Mean :1504
## 3rd Qu.:1588
## Max. :1760

##
## Decomposing Time Series for Monthly Milk Production

##
## Fitting ARIMA Model for Monthly Milk Production
## Warning in adf.test(ts_data): p-value smaller than printed p-value
## ADF Test p-value: 0.01
## ADF test rejects the unit-root null hypothesis.
## Series: ts_data
## ARIMA(3,1,2) with drift
##
## Coefficients:
## ar1 ar2 ar3 ma1 ma2 drift
## 0.9626 0.2132 -0.6061 -1.7965 0.8961 2.0331
## s.e. 0.0724 0.1091 0.0750 0.0407 0.0382 0.9892
##
## sigma^2 = 2459: log likelihood = -696.1
## AIC=1406.19 AICc=1407.1 BIC=1426.32
##
## Training set error measures:
## ME RMSE MAE MPE MAPE MASE
## Training set 0.08820526 48.25865 36.91278 -0.08106887 2.504042 1.281323
## ACF1
## Training set -0.1725724
##
## Fitting SARIMA Model for Monthly Milk Production
## Series: ts_data
## ARIMA(2,0,0)(2,1,1)[12] with drift
##
## Coefficients:
## ar1 ar2 sar1 sar2 sma1 drift
## 0.7077 0.1499 -0.2331 -0.2913 -0.696 2.1419
## s.e. 0.0905 0.0951 0.1307 0.1108 0.131 0.1656
##
## sigma^2 = 144.8: log likelihood = -474.43
## AIC=962.85 AICc=963.85 BIC=982.36
##
## Training set error measures:
## ME RMSE MAE MPE MAPE MASE

## Training set 0.1395364 11.1812 8.501431 0.008577891 0.5689098 0.2951032
## ACF1
## Training set 0.005612714
##
## Comparing ARIMA and SARIMA Models for Monthly Milk Production
##
## ARIMA Forecast Accuracy:
## ME RMSE MAE MPE MAPE MASE
## Training set 0.08820526 48.25865 36.91278 -0.08106887 2.504042 1.281323
## Test set 32.13254323 65.93752 55.79451 1.82338458 3.370764 1.936749
## ACF1 Theil&#39;s U
## Training set -0.17257238 NA
## Test set -0.09914439 0.797894
##
## SARIMA Forecast Accuracy:
## ME RMSE MAE MPE MAPE MASE
## Training set 0.1395364 11.18120 8.501431 0.008577891 0.5689098 0.2951032
## Test set 16.7907568 23.71504 20.341444 0.996680916 1.2282015 0.7060958
## ACF1 Theil&#39;s U
## Training set 0.005612714 NA
## Test set 0.715567806 0.2864571

##
## Forecast Comparison Results:
## ARIMA RMSE: 65.93752
## SARIMA RMSE: 23.71504
## SARIMA performs better on test data.
##
## Fitting ARIMA Model for Monthly Milk Production Full Data
## Warning in adf.test(ts_data): p-value smaller than printed p-value
## ADF Test p-value: 0.01
## ADF test rejects the unit-root null hypothesis.
## Series: ts_data
## ARIMA(4,1,1)
##
## Coefficients:

## ar1 ar2 ar3 ar4 ma1
## 0.1477 0.4354 -0.0571 -0.3645 -0.8527
## s.e. 0.0827 0.0825 0.0804 0.0804 0.0404
##
## sigma^2 = 2955: log likelihood = -772.56
## AIC=1557.13 AICc=1557.74 BIC=1574.9
##
## Training set error measures:
## ME RMSE MAE MPE MAPE MASE ACF1
## Training set 11.95149 53.21109 43.18355 0.6891638 2.857523 1.3903 -0.06537946
##
## Fitting SARIMA Model for Monthly Milk Production Full Data
## Series: ts_data
## ARIMA(1,0,0)(2,1,2)[12] with drift
##
## Coefficients:
## ar1 sar1 sar2 sma1 sma2 drift
## 0.8638 0.0607 -0.4074 -1.0121 0.4831 2.1882
## s.e. 0.0475 0.1862 0.1173 0.1994 0.1881 0.2174
##
## sigma^2 = 137.9: log likelihood = -518.84
## AIC=1051.67 AICc=1052.57 BIC=1071.85
##
## Training set error measures:
## ME RMSE MAE MPE MAPE MASE
## Training set -0.1211196 10.98512 8.342375 -0.01115387 0.5520753 0.2685838
## ACF1
## Training set -0.08850265

# Display future forecasts
cat(&quot;\nMilk Production ARIMA Forecast:\n&quot;)
##
## Milk Production ARIMA Forecast:
print(milk_results$future_arima)
## Point Forecast Lo 80 Hi 80 Lo 95 Hi 95
## Jan 2006 1642.161 1572.501 1711.820 1535.626 1748.696
## Feb 2006 1658.715 1586.087 1731.342 1547.641 1769.789
## Mar 2006 1664.433 1579.711 1749.154 1534.862 1794.003
## Apr 2006 1647.796 1560.347 1735.245 1514.054 1781.538
## May 2006 1654.478 1566.831 1742.125 1520.433 1788.522
## Jun 2006 1641.860 1553.577 1730.144 1506.843 1776.878
## Jul 2006 1641.772 1553.446 1730.098 1506.689 1776.855

## Aug 2006 1641.948 1553.403 1730.493 1506.530 1777.366
## Sep 2006 1640.221 1551.381 1729.061 1504.352 1776.090
## Oct 2006 1644.647 1555.208 1734.085 1507.861 1781.432
## Nov 2006 1644.571 1553.785 1735.357 1505.725 1783.416
## Dec 2006 1646.521 1554.603 1738.439 1505.945 1787.097
cat(&quot;\nMilk Production SARIMA Forecast:\n&quot;)
##
## Milk Production SARIMA Forecast:
print(milk_results$future_sarima)
## Point Forecast Lo 80 Hi 80 Lo 95 Hi 95
## Jan 2006 1701.884 1686.831 1716.937 1678.862 1724.906
## Feb 2006 1579.577 1559.688 1599.467 1549.159 1609.996
## Mar 2006 1752.849 1730.008 1775.689 1717.917 1787.780
## Apr 2006 1716.680 1691.865 1741.495 1678.729 1754.631
## May 2006 1768.730 1742.539 1794.921 1728.674 1808.786
## Jun 2006 1686.851 1659.678 1714.023 1645.294 1728.408
## Jul 2006 1685.284 1657.401 1713.166 1642.641 1727.926
## Aug 2006 1664.319 1635.919 1692.719 1620.885 1707.754
## Sep 2006 1598.597 1569.816 1627.377 1554.581 1642.613
## Oct 2006 1643.553 1614.492 1672.614 1599.108 1687.998
## Nov 2006 1599.011 1569.742 1628.279 1554.249 1643.773
## Dec 2006 1673.470 1644.048 1702.892 1628.473 1718.467
# ==========================================================
# END OF PROGRAM
# ==========================================================
cat(&quot;\nTIME SERIES ANALYSIS COMPLETED SUCCESSFULLY!\n&quot;)
##
## TIME SERIES ANALYSIS COMPLETED SUCCESSFULLY!