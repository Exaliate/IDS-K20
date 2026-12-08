library(tidyverse)  

neet <- read_csv("youth-not-in-education-employment-training.csv") |>
  rename(neet = `Share of youth not in education, employment or training, total (% of youth population)`)

continents <- read_csv("continents-according-to-our-world-in-data.csv")


# Add continents to the NEET data 
neetbycountry <- neet |>
  inner_join(select(continents, Code, Continent), by = "Code") |>
  filter(Continent != "Antarctica")
neetbycountry


#Change in NEET rate per country
#Beginning: each country's latest year between 2013 and 2015
beginning <- neetbycountry |>
  filter(Year >= 2013, Year <= 2015) |>
  group_by(Code) |>
  filter(Year == max(Year)) |>
  select(Code, Entity, Continent, year_base = Year, neet_base = neet)

# end: each country's latest year between 2018 and 2020
end <- neetbycountry |>
  filter(Year >= 2018, Year <= 2020) |>
  group_by(Code) |>
  filter(Year == max(Year)) |>
  select(Code, year_end = Year, neet_end = neet)

# Join them and work out the change
change <- inner_join(beginning, end, by = "Code") |>
  mutate(diff_pp = neet_end - neet_base,
         reduced = diff_pp < 0)

# Summary table per continent
content_summary <- change |>
  group_by(Continent) |>
  summarise(n = n(),
            median_change = median(diff_pp),
            share_reduced = mean(reduced))


#Boxplot of the change per continent
graph <- ggplot(change, aes(x = Continent, y = diff_pp)) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.15, alpha = 0.5) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "red") +
  labs(title = "Change in youth NEET rate per continent from 2015 to 2020",
       x = NULL,
       y = "change in percentage points")
print(graph)


# Histogram of the change, one panel per continent
ggplot(change, aes(x = diff_pp)) +
  geom_histogram(binwidth = 2) +
  geom_vline(xintercept = 0, colour = "red") +
  facet_wrap(~ Continent)


# NEET over time for each continent
# Average NEET rate per continent per year (worked out once for all continents)
averages <- neetbycountry |>
  group_by(Continent, Year) |>
  summarise(neet = mean(neet, na.rm = TRUE))

# A function so we don't have to copy the same plot 5 times
plot_continent <- function(cont, avg_colour) {
  ggplot(filter(neetbycountry, Continent == cont), aes(x = Year, y = neet)) +
    # grey line for every country
    geom_line(aes(group = Entity, colour = "Individual countries"), alpha = 0.6) +
    # thick coloured line for the continent average
    geom_line(data = filter(averages, Continent == cont),
              aes(colour = "Continent average"), linewidth = 1) +
    # pick the colours (this also makes the legend)
    scale_colour_manual(values = c("Individual countries" = "grey70",
                                   "Continent average"    = avg_colour)) +
    labs(title = paste("Youth NEET rate in", cont),
         x = NULL, y = "NEET rate (%)", colour = NULL)
}

print(plot_continent("Europe", "green"))
print(plot_continent("Africa", "orange"))
print(plot_continent("Asia", "red"))
print(plot_continent("North America", "blue"))
print(plot_continent("South America", "pink"))


# GDP per capita and NEET rate link 
gdp <- read_csv("gdp-per-capita-worldbank.csv") |>
  rename(gdp = `GDP per capita, PPP (constant 2017 international $)`)

# Each country's latest year between 2015 and 2020 that has both NEET and GDP
neet_gdp <- neetbycountry |>
  inner_join(select(gdp, Code, Year, gdp), by = c("Code", "Year")) |>
  filter(Year >= 2015, Year <= 2020) |>
  group_by(Code) |>
  filter(Year == max(Year)) |>
  ungroup()

gdp_graph <- ggplot(neet_gdp, aes(x = gdp, y = neet)) +
  geom_point(aes(colour = Continent), size = 2) +
  geom_smooth(method = "lm", se = FALSE, colour = "black") +
  scale_x_log10(labels = scales::dollar) +
  labs(title = "Link between GDP and youth in NEET",
       x = "GDP per capita, PPP (2017 $, log scale)",
       y = "NEET rate (%)")
print(gdp_graph)

#highest and lowest youth NEET rate in each continent
neet_2020<-neetbycountry|>
  filter(Year==2020)
highest<-neet_2020|>
  group_by(Continent)|>
  filter(neet==max(neet))|>
  select(Continent, Entity, highest=neet)

lowest<-neet_2020|>
  group_by(Continent)|>
  filter(neet==min(neet))|>
  select(Continent, Entity, lowest=neet)
print(highest)
print(lowest)

# Which countries cut their NEET rate the most?
# change is still grouped by Code, so ungroup before sorting the whole table
biggest_fall <- change |>
  ungroup() |>
  arrange(diff_pp) |>
  slice_head(n = 7)

# Biggest fall in each continent
biggest_fall_continent <- change |>
  group_by(Continent) |>
  slice_min(diff_pp, n = 1)

# GDP per capita in the same baseline and endline years, to link the fall to the economy
gdp_small <- select(gdp, Code, Year, gdp)
reducers <- biggest_fall |>
  left_join(gdp_small, by = c("Code", "year_base" = "Year")) |>
  rename(gdp_base = gdp) |>
  left_join(gdp_small, by = c("Code", "year_end" = "Year")) |>
  rename(gdp_end = gdp) |>
  mutate(gdp_growth = (gdp_end / gdp_base - 1) * 100)

# Covid check: did their NEET rate jump in 2020?
covid_check <- neetbycountry |>
  filter(Code %in% reducers$Code, Year %in% c(2019, 2020)) |>
  select(Entity, Year, neet) |>
  pivot_wider(names_from = Year, values_from = neet, names_prefix = "neet_")

print(select(reducers, Entity, Continent, year_base, year_end, neet_base, neet_end, diff_pp, gdp_growth))
print(biggest_fall_continent)
print(covid_check)
