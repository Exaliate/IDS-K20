#library(tidyverse)
#loading the csvs in
continents <- read.csv('continents-according-to-our-world-in-data.csv')
gdp_pc <- read.csv('gdp-per-capita-worldbank.csv')
youth_no <- read.csv('youth-not-in-education-employment-training.csv')
ldc <- read.csv('least-developed-countries.csv')

#working out how many rows of afghansitan there r
afghan <- filter(gdp_pc, Entity == 'Afghanistan')
nrow(afghan)
#not every country has every year of data avaiabale

first_yeargdp <- min(gdp_pc$Year)
last_yeargdp <- max(gdp_pc$Year)

first_year <- min(youth_no$Year)
last_year <- max(youth_no$Year)

# NEET: only 1 country in 1980, 117 rows in 2019, so use ~2010 onwards
youth_rows <- filter(youth_no, Year == 2019)

no_gdp_code <- filter(gdp_pc, Code == '')
worldcode <- filter(gdp_pc, Entity == 'World')

#making a df with jsut continet and code then doing an inner join matching the gdp codes and the continets
continents_small <- select(continents,Code, Continent)
joinedgdp <- inner_join(gdp_pc, continents_small, by = 'Code')

#renaming the variable to something better
joinedgdp <- rename(joinedgdp, gdp_pc = GDP.per.capita..PPP..constant.2017.international...)

#joining the neet table and then renaming for simplicity
joinedyouth <- inner_join(youth_no, continents_small, by ='Code')
joinedyouth <- rename(joinedyouth, neet = Share.of.youth.not.in.education..employment.or.training..total....of.youth.population. )


#grouping the countires then working out growth from the gdp per capita 
grouped_gdp <- joinedgdp |> group_by(Entity) |> arrange(Year) |> mutate(Growth = (gdp_pc - lag(gdp_pc))/lag(gdp_pc)*100) 

#grouping the countries into continets then working out the average growth for each continet for each year
continent_growth <- grouped_gdp |> group_by(Continent, Year) |> summarise(avg_growth = mean(Growth, na.rm = TRUE), count =n())
nrow(grouped_gdp)

#plotting the grpah of year and avergae growth, a line graph with diffenrt colours for each countinet 
graphgrowth <- ggplot(continent_growth, aes(x = Year, y = avg_growth, colour = Continent)) + geom_line()
graphgrowth

#We work out the avergae growth in the continets over the years
continent_geo <- continent_growth |> filter(Year >= 1991) |> group_by(Continent) |> summarise(geo_growth = ((prod(1 + avg_growth/100))^(1/n())-1)*100)

#plotting the average continet growth over time graph
graphgeogrowth <- ggplot(continent_geo, aes(x = Continent, y = geo_growth, fill = Continent)) + geom_col() + labs(x = NULL, y = 'Average Yearly Growth')
graphgeogrowth

#Using the un ldc data to state whether the coutnries in the groupedgdp table are ldc's or not
grouped_ldc <- grouped_gdp |> mutate(is_ldc = Code%in% ldc$Code)

ldc_summary <- grouped_ldc |> filter(Year >= 1991, !is.na(Growth)) |> group_by(is_ldc) |> summarise(years = n(), hits = sum(Growth >= 7), share = hits / years *100)

