library(chron)
library(gplite)
library(ggplot2)
library(ggspatial)
library(maps)
library(sf)
library(tidyverse)


filename <- 'anser_fabalis_2011-2019.csv'
dat <- read.csv(file.path('data', filename), sep = ',', header =T)
finland_map <- st_read("data/fi.json")
dat$date <- chron(as.character(dat$date), format = 'd.m.y')


hist(dat$fabalis)
hist(dat$rossicus)
hist(dat$fabalis /(dat$fabalis + dat$rossicus))

temp <- map(regions = 'Finland')

dat_sf <- st_as_sf(dat, coords = c('x','y'), crs = 4326)
dat_sf <- st_transform(dat_sf, crs = st_crs(finland_map))

dat_long <- dat_sf |>
   pivot_longer(
     cols = c(fabalis, rossicus),
     names_to = 'subspecies',
     values_to = 'count'
   ) |>
  filter(count > 0)

ggplot() +
  geom_sf(data = finland_map) +
  geom_sf(data = dat_long,
          aes(size = count, color = count),
          #aes(color = count),
          alpha = 0.5 
  ) +
  facet_wrap(~ subspecies)+
  scale_size_continuous(name = 'Observations') +
  scale_color_viridis_c(name = 'Observations') +
  coord_sf() +
  theme_minimal()



#### ONLY SPRING AND AUTUMN #####
#### This is the subset that was actually used int the dat ####
SPRING <- list(
  # note: year does not matter here
  start = chron('1.3.2000', format='d.m.y'),
  end = chron('31.5.2000', format='d.m.y')
)
AUTUMN <- list(
  # note: year does not matter here
  start = chron('1.8.2000', format='d.m.y'),
  end = chron('30.11.2000', format='d.m.y')
)

within_interval <- function(date, start=NULL, end=NULL, ignore_year=TRUE) {
  if (ignore_year) {
    year <- 2000 # just some year, does not matter which
    mdy <- chron::month.day.year(date)
    date <- chron(paste(mdy$day, mdy$month, year, sep='.'), format='d.m.y')
    mdy <- chron::month.day.year(start)
    start <- chron(paste(mdy$day, mdy$month, year, sep='.'), format='d.m.y')
    mdy <- chron::month.day.year(end)
    end <- chron(paste(mdy$day, mdy$month, year, sep='.'), format='d.m.y')
    return(date >= start & date <= end)
  } 
  return(date >= start & date <= end)
}


SEASON <- 'autumn' # 'spring' or 'autumn'


# filter only observations that fit the defined spring or autumn days
rows <- sapply(dat$date, function(date) {
  if (SEASON=='spring')
    return(within_interval(date, SPRING$start, SPRING$end))
  else if (SEASON=='autumn')
    return(within_interval(date, AUTUMN$start, AUTUMN$end))
  else
    stop('Unknown season: ', SEASON)
})

dat_autumn <- dat[rows,]
dat_autumn <- dat[order(dat$date),]
dat_autumn <- dat_autumn[rows,]


saveRDS(dat_autumn, "data/dat_autumn.rds")
saveRDS(dat_autumn_long, "data/data_autumn_long.rds")


sum(dat_autumn$fabalis >= 1000)
sum(dat_autumn$rossicus == 0)

summary(dat_autumn$fabalis)
summary(dat_autumn$rossicus)
sd(dat_autumn$rossicus)

dat_autumn_sf <- st_as_sf(dat_autumn, coords = c('x','y'), crs = 4326)
dat_autumn_sf <- st_transform(dat_autumn_sf, crs = st_crs(finland_map))


dat_autumn_long <- dat_autumn_sf |>
  pivot_longer(
    cols = c(fabalis, rossicus),
    names_to = 'subspecies',
    values_to = 'count'
  ) |>
  filter(count > 0)


hist(dat_autumn$fabalis)
hist(dat_autumn$rossicus)
hist(dat_autumn$fabalis /(dat_autumn$fabalis + dat_autumn$rossicus))

ggplot(data = dat_autumn, aes(x = fabalis / (fabalis + rossicus))) +
  geom_histogram(color = '#f48095', fill= '#f48067', bins = 10) +
  ggtitle("Distribution of the proportion of taiga bean geese") +
  xlab("Proportion of taiga geese")
## Graph description for paper
## The distribution of taiga geese are clearly not uniform. The vast majority of observations
## only recorded one subspecies of bean goose. These leads to two spikes at proportion equal to 0
## and proportion equal to 1.



ggplot() +
  geom_sf(data = finland_map) +
  geom_sf(data = dat_autumn_long,
          aes(size = count, color = count),
          #aes(color = count),
          alpha = 0.5
  ) +
  facet_wrap(~ subspecies)+
  scale_size_continuous(name = 'Observations') +
  scale_color_viridis_c(name = 'Observations') +
  coord_sf() +
  theme_minimal()

dat_autumn_long <- dat_autumn_long |>
  mutate(month = format(date, "%Y-%m"))

ggplot() +
  geom_sf(data = finland_map, fill = "gray95", color = "gray70") +
  geom_sf(data = dat_autumn_long, aes(size = count, color = count)) +
  facet_grid(subspecies ~ month) +
  coord_sf() +
  theme_minimal() +
  scale_size_continuous(name= 'Observations') +
  scale_color_viridis_c(name = 'Observations') +
  ggtitle(label = "Tundra and Taiga bean goose observations for Autumn months")
# Description to add to report
# Color and size both represent the number of each subspecies observed. There number of observed
# taiga and tundra geese both are much smaller during August and November compared to September and October.
# The largest observations for taiga geese are in north-west Finland, whereas they are in south-east Finland for tundra.






dat_autumn$prop <- dat_autumn$fabalis / (dat_autumn$fabalis + dat_autumn$rossicus)
dat_autumn <- dat_autumn|>
  mutate(month = format(date, "%Y-%m"))
dat_autumn_sf <- st_as_sf(dat_autumn, coords = c('x','y'), crs = 4326)
dat_autumn_sf <- st_transform(dat_autumn_sf, crs = st_crs(finland_map))

ggplot() +
  geom_sf(data = finland_map, fill = "gray95", color = "gray70") +
  geom_sf(data = dat_autumn_sf, aes(color = prop)) +
  facet_wrap(~month, nrow = 1) +
  coord_sf() +
  theme_minimal() +
  scale_size_continuous(name= 'Observations') +
  scale_color_viridis_c(name = 'Observations') +
  ggtitle(label = "Proportion of taiga bean goose for Autumn months")
