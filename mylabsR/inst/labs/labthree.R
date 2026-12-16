#Program 3: Basic Statistical Operations on Open-Source Datasets
library(dplyr)
library(ggplot2)
library(moments)
library(palmerpenguins)

data(iris)
data(penguins)

cal_mode <- function(x) {
  return(as.numeric(names(sort(table(x), decreasing = TRUE)[1])))
}

print("--- Iris Dataset Analysis ---")

iris_mean <- sapply(iris[, 1:4], mean, na.rm = TRUE)
print(paste("Mean of Iris dataset:", iris_mean))

iris_median <- sapply(iris[, 1:4], median, na.rm = TRUE)
print(paste("Median of Iris dataset:", iris_median))

iris_mode <- sapply(iris[, 1:4], cal_mode)
print(paste("Mode of Iris dataset:", iris_mode))

iris_skewness <- sapply(iris[, 1:4], skewness, na.rm = TRUE)
print(paste("Skewness of Iris dataset:", iris_skewness))

iris_kurtosis <- sapply(iris[, 1:4], kurtosis, na.rm = TRUE)
print(paste("Kurtosis of Iris dataset:", iris_kurtosis))

iris_test <- subset(iris, Species %in% c("setosa", "versicolor"))

t_test <- t.test(Sepal.Length ~ Species, data = iris_test)

print(t_test)

ggplot(iris, aes(x = Sepal.Length)) +
  geom_histogram(
    binwidth = 0.3,
    fill = "blue",
    color = "black"
  ) +
  ggtitle("Histogram of Sepal Length in Iris Dataset") +
  xlab("Sepal Length") +
  ylab("Frequency")

ggplot(iris, aes(
  x = Species,
  y = Sepal.Length,
  fill = Species
)) +
  geom_boxplot() +
  ggtitle("Boxplot of Sepal Length by Species in Iris Dataset") +
  xlab("Species") +
  ylab("Sepal Length")

penguins <- palmerpenguins::penguins

penguins_clean <- na.omit(penguins)

print("--- Palmer Penguins Dataset Analysis ---")

penguins_mean <- sapply(
  penguins_clean[, 3:6],
  mean,
  na.rm = TRUE
)

print(paste(
  "Mean of Penguins dataset:",
  penguins_mean
))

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
