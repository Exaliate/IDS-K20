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


european_youth<-neetbycountry|>
  filter(Continent=='Europe')
euro_avg<-european_youth|>
  group_by(Year)|>
  summarise(neet=mean(neet, na.rm=TRUE))

europe<-ggplot(european_youth, aes(x = Year, y = neet)) +
  geom_line(aes(group = Entity, colour = "Individual Countries")) +
  geom_line(data = euro_avg, aes(colour = "European Average"), linewidth = 1) +
  labs(title = "Progression in the share of youth not in education, employment or training in Europe",
       x = NULL, y = "NEET rate (%)", colour = NULL) +
  scale_color_manual(values = c("Individual Countries" = "grey",
                                "European Average" = "green"))
print(europe)



african_youth<-neetbycountry|>
  filter(Continent=='Africa')
afr_avg<-african_youth|>
  group_by(Year)|>
  summarise(neet=mean(neet, na.rm=TRUE))

africa<-ggplot(african_youth, aes(x = Year, y = neet)) +
  geom_line(aes(group = Entity, colour = "Individual Countries")) +
  geom_line(data = afr_avg, aes(colour = "African Average"), linewidth = 1) +
  labs(title = "Progression in the share of youth not in education, employment or training in Africa",
       x = NULL, y = "NEET rate (%)", colour = NULL) +
  scale_color_manual(values = c("Individual Countries" = "grey",
                                "African Average" = "yellow"))
print(africa)



asian_youth<-neetbycountry|>
  filter(Continent=='Asia')
asia_avg<-asian_youth|>
  group_by(Year)|>
  summarise(neet=mean(neet, na.rm=TRUE))

asia<-ggplot(asian_youth, aes(x = Year, y = neet)) +
  geom_line(aes(group = Entity, colour = "Individual Countries")) +
  geom_line(data = asia_avg, aes(colour = "Asian Average"), linewidth = 1) +
  labs(title = "Progression in the share of youth not in education, employment or training in Asia",
       x = NULL, y = "NEET rate (%)", colour = NULL) +
  scale_color_manual(values = c("Individual Countries" = "grey",
                                "Asian Average" = "green"))
print(asia)


north_american_youth<-neetbycountry|>
  filter(Continent=='North America')
na_avg<-north_american_youth|>
  group_by(Year)|>
  summarise(neet=mean(neet, na.rm=TRUE))

north_america<-ggplot(north_american_youth, aes(x = Year, y = neet)) +
  geom_line(aes(group = Entity, colour = "Individual Countries")) +
  geom_line(data = na_avg, aes(colour = "N. America Average"), linewidth = 1) +
  labs(title = "Progression in the share of youth not in education, employment or training in N. America",
       x = NULL, y = "NEET rate (%)", colour = NULL) +
  scale_color_manual(values = c("grey", "blue"))
print(north_america)


south_american_youth<-neetbycountry|>
  filter(Continent=='South America')
sa_avg<-south_american_youth|>
  group_by(Year)|>
  summarise(neet=mean(neet, na.rm=TRUE))

south_america<-ggplot(south_american_youth, aes(x = Year, y = neet)) +
  geom_line(aes(group = Entity, colour = "Individual Countries")) +
  geom_line(data = sa_avg, aes(colour = "South America Average"), linewidth = 1) +
  labs(title = "Progression in the share of youth not in education, employment or training in South America",
       x = NULL, y = "NEET rate (%)", colour = NULL) +
  scale_color_manual(values = c("grey", "orange"))
print(south_america)

ggplot(change, aes(x = diff_pp)) +
  geom_histogram(binwidth = 2) +
  geom_vline(xintercept = 0, colour = "red") +
  facet_wrap(~ Continent)

#NEET vs GDP per capita
gdp <- read_csv('gdp-per-capita-worldbank.csv') |>
  rename(gdp = 'GDP per capita, PPP (constant 2017 international $)')

neet_gdp <- neetbycountry |>
  inner_join(gdp |> select(Code, Year, gdp), by = c('Code', 'Year')) |>
  filter(Year >= 2017, Year <= 2019) |>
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
