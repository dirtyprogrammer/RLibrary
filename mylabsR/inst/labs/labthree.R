library(dplyr)
## Warning: package 'dplyr' was built under R version 4.4.3
##
## Attaching package: 'dplyr'
## The following objects are masked from 'package:stats':
##
## filter, lag
## The following objects are masked from 'package:base':
##
## intersect, setdiff, setequal, union
library(ggplot2)
## Warning: package 'ggplot2' was built under R version 4.4.2
library(moments)
library(palmerpenguins)
## Warning: package 'palmerpenguins' was built under R version 4.4.3
data(iris)
data(penguins)
# Function to calculate mode
cal_mode <- function(x) {
  return(as.numeric(names(sort(table(x), decreasing = TRUE)[1])))
}
print("--- Iris Dataset Analysis ---")
## [1] "--- Iris Dataset Analysis ---"
# Mean
iris_mean <- sapply(iris[, 1:4], mean, na.rm = TRUE)
print(paste("Mean of Iris dataset:", iris_mean))
## [1] "Mean of Iris dataset: 5.84333333333333"
## [2] "Mean of Iris dataset: 3.05733333333333"
## [3] "Mean of Iris dataset: 3.758"
## [4] "Mean of Iris dataset: 1.19933333333333"

# Median
iris_median <- sapply(iris[, 1:4], median, na.rm = TRUE)
print(paste("Median of Iris dataset:", iris_median))
## [1] "Median of Iris dataset: 5.8" "Median of Iris dataset: 3"
## [3] "Median of Iris dataset: 4.35" "Median of Iris dataset: 1.3"
# Mode
iris_mode <- sapply(iris[, 1:4], cal_mode)
print(paste("Mode of Iris dataset:", iris_mode))
## [1] "Mode of Iris dataset: 5" "Mode of Iris dataset: 3"
## [3] "Mode of Iris dataset: 1.4" "Mode of Iris dataset: 0.2"
# Skewness
iris_skewness <- sapply(iris[, 1:4], skewness, na.rm = TRUE)
print(paste("Skewness of Iris dataset:", iris_skewness))
## [1] "Skewness of Iris dataset: 0.311753058502296"
## [2] "Skewness of Iris dataset: 0.315767106338938"
## [3] "Skewness of Iris dataset: -0.272127666456721"
## [4] "Skewness of Iris dataset: -0.101934206565599"
# Kurtosis
iris_kurtosis <- sapply(iris[, 1:4], kurtosis, na.rm = TRUE)
print(paste("Kurtosis of Iris dataset:", iris_kurtosis))
## [1] "Kurtosis of Iris dataset: 2.42643205107502"
## [2] "Kurtosis of Iris dataset: 3.18097631752247"
## [3] "Kurtosis of Iris dataset: 1.60446411360099"
## [4] "Kurtosis of Iris dataset: 1.66393259476845"
# T-test: Setosa vs Versicolor
iris_test <- subset(iris, Species %in% c("setosa", "versicolor"))
t_test <- t.test(Sepal.Length ~ Species, data = iris_test)
print(t_test)
##
## Welch Two Sample t-test
##
## data: Sepal.Length by Species
## t = -10.521, df = 86.538, p-value < 2.2e-16
## alternative hypothesis: true difference in means between group setosa and
group versicolor is not equal to 0
## 95 percent confidence interval:
## -1.1057074 -0.7542926
## sample estimates:
## mean in group setosa mean in group versicolor
## 5.006 5.936

# Histogram of Sepal Length
ggplot(iris, aes(x = Sepal.Length)) +
  geom_histogram(
    binwidth = 0.3,
    fill = "blue",
    color = "black"
  ) +
  ggtitle("Histogram of Sepal Length in Iris Dataset") +
  xlab("Sepal Length") +
  ylab("Frequency")

# Boxplot of Sepal Length by Species
ggplot(iris, aes(
  x = Species,
  y = Sepal.Length,
  fill = Species
)) +
  geom_boxplot() +
  ggtitle("Boxplot of Sepal Length by Species in Iris Dataset") +
  xlab("Species") +
  ylab("Sepal Length")

# Load Palmer Penguins dataset
penguins <- palmerpenguins::penguins
# Remove rows containing missing values
penguins_clean <- na.omit(penguins)
print("--- Palmer Penguins Dataset Analysis ---")
## [1] "--- Palmer Penguins Dataset Analysis ---"
penguins_mean <- sapply(
  penguins_clean[, 3:6],
  mean,
  na.rm = TRUE
)
print(paste(
  "Mean of Penguins dataset:",
  penguins_mean
))
## [1] "Mean of Penguins dataset: 43.9927927927928"
## [2] "Mean of Penguins dataset: 17.1648648648649"
## [3] "Mean of Penguins dataset: 200.966966966967"
## [4] "Mean of Penguins dataset: 4207.05705705706"

ggplot(
  penguins_clean,
  aes(x = flipper_length_mm)
) +
  geom_histogram(
    binwidth = 3,
    fill = "green",
    color = "black"
  ) +
  ggtitle("Histogram of Flipper Length in Palmer Penguins") +
  xlab("Flipper Length (mm)") +
  ylab("Frequency")