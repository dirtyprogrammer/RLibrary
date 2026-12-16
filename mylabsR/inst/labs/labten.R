#Program 10: Interactive Visualization with plotly and Dynamic Reports with RMarkdown
packages <- c("gapminder", "dplyr", "plotly")

for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE))
    install.packages(pkg)
}

library(gapminder)
library(dplyr)
library(plotly)

data("gapminder")

head(gapminder)
str(gapminder)
summary(gapminder)

# Scatter Plot
scatter_plot <- plot_ly(
  data = gapminder,
  x = ~gdpPercap,
  y = ~lifeExp,
  color = ~continent,
  size = ~pop,
  sizes = c(5, 40),
  type = "scatter",
  mode = "markers",
  text = ~paste("Country:", country,
                "<br>Continent:", continent,
                "<br>GDP:", round(gdpPercap, 2),
                "<br>Life Expectancy:", lifeExp),
  hoverinfo = "text"
)

scatter_plot <- layout(
  scatter_plot,
  title = "GDP vs Life Expectancy by Continent",
  xaxis = list(title = "GDP per Capita"),
  yaxis = list(title = "Life Expectancy")
)

scatter_plot

# Bar Chart
gapminder_2007 <- gapminder %>%
  filter(year == 2007)

bar_chart <- plot_ly(
  data = gapminder_2007,
  x = ~country,
  y = ~lifeExp,
  type = "bar",
  marker = list(color = "steelblue"),
  text = ~paste("Country:", country,
                "<br>Life Expectancy:", lifeExp),
  hoverinfo = "text"
)

bar_chart <- layout(
  bar_chart,
  title = "Life Expectancy by Country in 2007",
  xaxis = list(title = "Country", tickangle = -90),
  yaxis = list(title = "Life Expectancy")
)

bar_chart

# Line Chart
asia_data <- gapminder %>%
  filter(continent == "Asia")

line_chart <- plot_ly(
  data = asia_data,
  x = ~year,
  y = ~lifeExp,
  color = ~country,
  type = "scatter",
  mode = "lines",
  text = ~paste("Country:", country,
                "<br>Year:", year,
                "<br>Life Expectancy:", lifeExp),
  hoverinfo = "text"
)

line_chart <- layout(
  line_chart,
  title = "Life Expectancy Trend in Asia",
  xaxis = list(title = "Year"),
  yaxis = list(title = "Life Expectancy")
)

line_chart

# Combined Dashboard
dashboard <- subplot(
  scatter_plot,
  bar_chart,
  line_chart,
  nrows = 1,
  margin = 0.05
)

dashboard <- layout(
  dashboard,
  title = "Gapminder Data Visualization Dashboard",
  showlegend = TRUE
)

dashboard

# Program Completion
cat("Program 10 executed successfully!\n")
cat("Scatter plot created successfully!\n")
cat("Bar chart created successfully!\n")
cat("Line chart created successfully!\n")
cat("Combined dashboard created successfully!\n")
