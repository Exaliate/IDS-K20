library(tidyverse)
library(ggplot2)
neet<-read_csv('youth-not-in-education-employment-training.csv')
continents<-read_csv('continents-according-to-our-world-in-data.csv')
neet<-neet|>rename(neet='Share of youth not in education, employment or training, total (% of youth population)')

neetbycountry<-neet|>inner_join(continents|>select(Code,Continent), by = 'Code')|>filter(Continent != 'Antarctica')
neetbycountry

baseline<-neetbycountry|>
  filter(Year >= 2013, Year <= 2015)|>
  group_by(Code)|>
  slice_max(Year)|>
  select(Code, Continent, neet_base = neet)

endline<-neetbycountry|>
  filter(Year >= 2018, Year <= 2020)|>
  group_by(Code)|>
  slice_max(Year)|>
  select(Code, neet_end = neet)

change<-inner_join(baseline, endline, by = 'Code')|>
  mutate(diff_pp=neet_end-neet_base,
         reduced=diff_pp<0)
content_summary<-change|>
  group_by(Continent)|>
  summarise(n=n(),
            median_change=median(diff_pp),
            share_reduced=mean(reduced))

graph<-ggplot(change, aes(x=Continent, y=diff_pp))+
  geom_boxplot(outlier.shape=NA)+
  geom_jitter(width=0.15, alpha=0.5)+
  geom_hline(yintercept=0, linetype='dashed', colour='red')+
  labs(title='Change in youth NEET rate per continent from 2015 to 2020',
       x=NULL,
       y='change in percentage points')
print(graph)


ggplot(change, aes(x = diff_pp)) +
  geom_histogram(binwidth = 2) +
  geom_vline(xintercept = 0, colour = "red") +
  facet_wrap(~ Continent)

plot_continent <- function(cont, avg_colour) {
  d   <- neetbycountry |> filter(Continent == cont)
  avg <- d |> group_by(Year) |> summarise(neet = mean(neet, na.rm = TRUE), n = n())
  
  ggplot(d, aes(x = Year, y = neet)) +
    geom_line(aes(group = Entity, colour = "Individual countries"), alpha = 0.6) +
    geom_line(data = avg, aes(colour = "Continent average"), linewidth = 1) +
    scale_colour_manual(values = c("Individual countries" = "grey70",
                                   "Continent average" = avg_colour)) +
    labs(title = paste("Youth NEET rate in", cont),
         x = NULL, y = "NEET rate (%)", colour = NULL)
}

print(plot_continent("Europe","green"))
print(plot_continent("Africa","orange"))
print(plot_continent("Asia","red"))
print(plot_continent("North America","blue"))
print(plot_continent("South America","pink"))


gdp <- read_csv('gdp-per-capita-worldbank.csv') |>
  rename(gdp = 'GDP per capita, PPP (constant 2017 international $)')

neet_gdp <- neetbycountry |>
  inner_join(gdp |> select(Code, Year, gdp), by = c('Code', 'Year')) |>
  filter(Year >= 2015, Year <= 2020) |>
  group_by(Code) |>
  slice_max(Year) |>
  ungroup()

gdp_graph <- ggplot(neet_gdp, aes(x = gdp, y = neet, colour = Continent)) +
  geom_point(size = 2) +
  geom_smooth(method = 'lm', se = FALSE, colour = 'black', aes(group = 1)) +
  scale_x_log10(labels = scales::dollar) +
  labs(title = 'Link between GDP and youth in NEET',
       x = 'GDP per capita, PPP (2017 $, log scale)',
       y = 'NEET rate (%)')
print(gdp_graph)
