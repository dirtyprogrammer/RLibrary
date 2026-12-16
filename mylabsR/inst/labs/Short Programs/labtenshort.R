#Program 10: Interactive Visualization with plotly and Dynamic Reports with RMarkdown
library(plotly)
library(gapminder)
library(dplyr)
library(ggplot2)

g <- filter(gapminder, year==2007)

s <- plot_ly(gapminder, x=~gdpPercap, y=~lifeExp,
             color=~continent, size=~pop, type="scatter",
             mode="markers", text=~country) %>%
  layout(title="GDP vs Life Expectancy",
         xaxis=list(type="log"))

b <- plot_ly(g, x=~reorder(country,-lifeExp), y=~lifeExp,
             color=~continent, type="bar", text=~country) %>%
  layout(title="Life Expectancy by Country (2007)")

l <- plot_ly(filter(gapminder, continent=="Asia"),
             x=~year, y=~lifeExp, color=~country,
             type="scatter", mode="lines") %>%
  layout(title="Life Expectancy Trend in Asia")

dashboard <- subplot(s,b,l,nrows=2,margin=0.08) %>%
  layout(title="Gapminder Data Visualization Dashboard")

dashboard

htmlwidgets::saveWidget(dashboard, "gapminder_dashboard.html")

print(g %>%
        group_by(continent) %>%
        summarise(Countries=n(),
                  Mean_LifeExp=round(mean(lifeExp),1),
                  Median_GDP=round(median(gdpPercap)),
                  Total_Pop_M=round(sum(as.numeric(pop))/1e6)))

ggplot(gapminder, aes(gdpPercap,lifeExp,color=continent,size=pop)) +
  geom_point(alpha=0.5) +
  scale_x_log10() +
  scale_size(guide="none") +
  labs(title="GDP vs Life Expectancy by Continent",
       x="GDP per Capita (log scale)", y="Life Expectancy") +
  theme_bw() +
  theme(legend.position="bottom")

ggplot(slice_max(g,lifeExp,n=20),
       aes(reorder(country,lifeExp),lifeExp,fill=continent)) +
  geom_col() +
  coord_flip(ylim=c(70,84)) +
  labs(title="Top 20 Countries by Life Expectancy (2007)",
       x="", y="Life Expectancy") +
  theme_bw()

ggplot(filter(gapminder, country %in%
                c("India","China","Japan","Bangladesh","Pakistan","Indonesia")),
       aes(year,lifeExp,color=country)) +
  geom_line(linewidth=1) +
  geom_point() +
  labs(title="Life Expectancy Trend - Selected Asian Countries",
       x="Year", y="Life Expectancy") +
  theme_bw()
