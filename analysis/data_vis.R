library(chron)
library(gplite)
library(ggplot2)
library(ggspatial)
library(maps)
library(sf)
library(tidyverse)

filename <- 'anser_fabalis_2011-2019.csv'
dat <- read.csv(file.path('MATH257_project2/data', filename), sep = ',', header =T)
finland_map <- st_read("MATH257_project2/data/fi.json")
dat$date <- chron(as.character(dat$date), format = 'd.m.y')


hist(dat$fabalis)
hist(dat$rossicus)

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


dat_autumn_sf <- st_as_sf(dat_autumn, coords = c('x','y'), crs = 4326)
dat_autumn_sf <- st_transform(dat_autumn_sf, crs = st_crs(finland_map))


dat_autumn_long <- dat_autumn_sf |>
  pivot_longer(
    cols = c(fabalis, rossicus),
    names_to = 'subspecies',
    values_to = 'count'
  ) |>
  filter(count > 0)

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
  theme_minimal()



####SPRING MONTHS

SEASON <- 'spring' # 'spring' or 'autumn'


# filter only observations that fit the defined spring or autumn days
rows <- sapply(dat$date, function(date) {
  if (SEASON=='spring')
    return(within_interval(date, SPRING$start, SPRING$end))
  else if (SEASON=='autumn')
    return(within_interval(date, AUTUMN$start, AUTUMN$end))
  else
    stop('Unknown season: ', SEASON)
})

dat_spring <- dat[rows,]
dat_spring <- dat[order(dat$date),]
dat_spring <- dat_spring[rows,]


dat_spring_sf <- st_as_sf(dat_spring, coords = c('x','y'), crs = 4326)
dat_spring_sf <- st_transform(dat_spring_sf, crs = st_crs(finland_map))


dat_spring_long <- dat_spring_sf |>
  pivot_longer(
    cols = c(fabalis, rossicus),
    names_to = 'subspecies',
    values_to = 'count'
  ) |>
  filter(count > 0)

ggplot() +
  geom_sf(data = finland_map) +
  geom_sf(data = dat_spring_long,
          aes(size = count, color = count),
          #aes(color = count),
          alpha = 0.5
  ) +
  facet_wrap(~ subspecies)+
  scale_size_continuous(name = 'Observations') +
  scale_color_viridis_c(name = 'Observations') +
  coord_sf() +
  theme_minimal()

dat_spring_long <- dat_spring_long |>
  mutate(month = format(date, "%Y-%m"))

ggplot() +
  geom_sf(data = finland_map, fill = "gray95", color = "gray70") +
  geom_sf(data = dat_spring_long, aes(size = count, color = count)) +
  facet_grid(subspecies ~ month) +
  coord_sf() +
  theme_minimal() +
  scale_size_continuous(name = 'Observations') +
  scale_color_viridis_c(name = 'Observations')

