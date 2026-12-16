#Program 5: Advanced Data Manipulation with dplyr and Complex Grouping
library(dplyr)
library(nycflights13)
library(ggplot2)
library(zoo)

theme_set(theme_minimal())

s <- starwars %>%
  select(name, species, height, mass) %>%
  filter(!is.na(species), height > 100) %>%
  arrange(desc(height))

print(head(as.data.frame(s), 10))

ggplot(head(s, 20), aes(reorder(name, height), height, fill=species)) +
  geom_col() + coord_flip() +
  labs(title="20 Tallest Star Wars Characters",
       x="Character", y="Height (cm)") +
  theme(legend.position="bottom", legend.text=element_text(size=7))

g <- starwars %>%
  filter(!is.na(species)) %>%
  group_by(species) %>%
  summarise(avg_height=mean(height, na.rm=TRUE),
            avg_mass=mean(mass, na.rm=TRUE),
            count=n()) %>%
  arrange(desc(count))

print(head(as.data.frame(g), 10))

ggplot(filter(g, !is.nan(avg_height)),
       aes(reorder(species, avg_height), avg_height)) +
  geom_col(fill="steelblue") + coord_flip() +
  labs(title="Average Height by Species",
       x="Species", y="Average Height (cm)") +
  theme(axis.text.y=element_text(size=7))

s <- starwars %>%
  mutate(height_category=ifelse(height > 180, "Tall", "Short"))

print(head(as.data.frame(select(s, name, height, height_category)), 8))
print(table(s$height_category, useNA="ifany"))

ggplot(filter(s, !is.na(height_category)),
       aes(height_category, fill=height_category)) +
  geom_bar(show.legend=FALSE) +
  labs(title="Distribution of Height Categories",
       x="Category", y="Count")

i <- inner_join(flights, airlines, by="carrier")
o <- full_join(flights, airlines, by="carrier")

cat("Rows - flights:", nrow(flights),
    "inner join:", nrow(i), "full join:", nrow(o), "\n")

print(head(as.data.frame(select(i, year, month, day,
                                carrier, name, flight))))

f <- flights %>%
  arrange(year, month, day, sched_dep_time) %>%
  mutate(arr_delay=ifelse(is.na(arr_delay), 0, arr_delay),
         rolling_avg_delay=rollmean(arr_delay, 5, fill=NA),
         cumulative_delay=cumsum(arr_delay))

print(head(as.data.frame(select(f, month, day, carrier,
                                arr_delay, rolling_avg_delay, cumulative_delay)), 8))

d <- f %>%
  mutate(date=as.Date(paste(year, month, day, sep="-"))) %>%
  group_by(date) %>%
  summarise(mean_delay=mean(arr_delay)) %>%
  mutate(rolling_7day=rollmean(mean_delay, 7, fill=NA, align="right"),
         cumulative=cumsum(mean_delay))

ggplot(d, aes(date)) +
  geom_line(aes(y=mean_delay, color="Daily mean delay"), alpha=0.5) +
  geom_line(aes(y=rolling_7day, color="7-day rolling average"), linewidth=1) +
  scale_color_manual(values=c("Daily mean delay"="grey50",
                              "7-day rolling average"="blue")) +
  labs(title="Arrival Delay of NYC Flights (2013)",
       x="Date", y="Delay (minutes)", color="") +
  theme(legend.position="bottom")

ggplot(d, aes(date, cumulative)) +
  geom_line(color="red", linewidth=1) +
  labs(title="Cumulative Sum of Daily Mean Delay",
       x="Date", y="Minutes")
