#Program 3: Basic Statistical Operations on Open-Source Datasets
library(ggplot2)
library(moments)
library(palmerpenguins)

mode <- function(x) {
  as.numeric(names(sort(table(x), decreasing=TRUE)[1]))
}

stats <- function(x) {
  round(data.frame(
    Mean=sapply(x, mean),
    Median=sapply(x, median),
    Mode=sapply(x, mode),
    Variance=sapply(x, var),
    SD=sapply(x, sd),
    Skewness=sapply(x, skewness),
    Kurtosis=sapply(x, kurtosis)
  ), 3)
}

p <- na.omit(penguins)

print(stats(iris[,1:4]))

setosa <- subset(iris, Species=="setosa")$Sepal.Length
versicolor <- subset(iris, Species=="versicolor")$Sepal.Length

print(t.test(setosa, versicolor))

ggplot(iris, aes(Sepal.Length)) +
  geom_histogram(binwidth=0.3, fill="steelblue", color="black") +
  ggtitle("Histogram of Sepal Length (Iris)") +
  theme_bw()

ggplot(iris, aes(Species, Sepal.Length, fill=Species)) +
  geom_boxplot() +
  ggtitle("Sepal Length by Species (Iris)") +
  theme_bw()

print(stats(p[,3:6]))

adelie <- subset(p, species=="Adelie")$flipper_length_mm
gentoo <- subset(p, species=="Gentoo")$flipper_length_mm

print(t.test(adelie, gentoo))

ggplot(p, aes(flipper_length_mm)) +
  geom_histogram(binwidth=3, fill="seagreen", color="black") +
  ggtitle("Histogram of Flipper Length (Penguins)") +
  theme_bw()

ggplot(p, aes(species, flipper_length_mm, fill=species)) +
  geom_boxplot() +
  ggtitle("Flipper Length by Species (Penguins)") +
  theme_bw()
