library(chron)
library(gplite)
library(ggplot2)
library(ggspatial)
library(maps)
set.seed(1234)



SPRING <- list(
  start = chron('1.3.2000', format='d.m.y'),
  end = chron('31.5.2000', format='d.m.y')
)

AUTUMN <- list(
  start = chron('1.8.2000', format='d.m.y'),
  end = chron('30.11.2000', format='d.m.y')
)

within_interval <- function(date, start = NULL, end=NULL, ignore_year = TRUE) {
  if(ignore_year) {
    year <- 2000
    mdy <- chron::month.day.year(date)
    date <- chron(paste(mdy$day, mdy$month, year, sep='.'), format = 'd.m.y')
    mdy <- chron::month.day.year(start)
    start <- chron(paste(mdy$day, mdy$month, year, sep='.'), format = 'd.m.y')
    mdy <- chron::month.day.year(end)
    end <- chron(paste(mdy$day, mdy$month, year, sep='.'), format = 'd.m.y')
    return(date >= start & date <= end)
  }
  return(date >= start & date <= end)
}

SEASON <- 'autumn'
filename <- 'anser_fabalis_2011-2019.csv'

dat <- read.csv(file.path('MATH257_project2/data', filename), sep = ',', header =T)

dat$date <- chron(as.character(dat$date), format = 'd.m.y')


rows <- sapply(dat$date, function(date) {
  if (SEASON == 'spring')
    return(within_interval(date, SPRING$start, SPRING$end))
  else if (SEASON == 'autumn')
    return(within_interval(date, AUTUMN$start, AUTUMN$end))
  else
    stop('Unknonw season: ', SEASON)
  
})


dat <- dat[rows,]
dat <- dat[order(dat$date),]

n <- dat$fabalis + dat$rossicus
y <- dat$fabalis

time <- as.numeric(as.times(dat$date))
input <- as.data.frame(cbind(time, dat$x, dat$y))
colnames(input) <- c('time', 'x1', 'x2')


cf_spatial <- cf_nn(
  c('x1','x2'),
  magn = 1,
  sigma0 =1,
  sigma = 1,
  prior_sigma0 = prior_half_t(1),
  prior_sigma = prior_half_t(1)
)

cf_temp1 <- cf_periodic(
  'time',
  period = 365,
  prior_period = prior_fixed(),
  cf_base = cf_nn(
    magn = 1,
    sigma0 = 1,
    sigma = 1,
    prior_magn = prior_fixed(),
    prior_sigma0 = prior_half_t(1),
    prior_sigma = prior_half_t(1)
  )
)

cf_temp2 <- cf_sexp('time',lscale = 200, magn=1, prior_magn = prior_fixed())
cf_temporal <- cf_temp1 * cf_temp2
cfs <- cf_spatial * cf_temporal

gp <- gp_init(
  cfs,
  lik = lik_betabinom(phi = 10),
  method = method_fitc(num_inducing = 200, bin_along = 'time', bin_count = 9),
  approx = approx_laplace(tol = 1e-3)
)

fit_model <- T
if(fit_model) {
  gp <- gp_optim(gp, input, y, trials = n, tol = 1e-5, restarts = 3)
}


###########################################
###---Leave one block out validation---####
###########################################
### This just has the autumn months, which to b honest I think we can only do. 
### I don't think we necessarily need to do the spring months
### Code for leave one out validation
### Do not need to run, results are saved as loo_results.rds

dat$x_block <- cut(dat$x, breaks = 3)
dat$y_block <- cut(dat$y, breaks = 3)

dat$space_block <- interaction(
  dat$x_block,
  dat$y_block,
  drop = TRUE
)

blocks <- unique(dat$space_block)


results <- list()
for (b in blocks) {
  train <- dat$space_block != b
  test  <- dat$space_block == b
  
  
  num_inducing <- min(200, nrow(input))
  
  gp_fold <- gp_init(
    cfs,
    lik = lik_betabinom(phi = 10),
    method = method_fitc(
      num_inducing = min(100, nrow(input[train, ])),
      seed = 12345
    ),
    approx = approx_laplace(tol = 1e-3)
  )
  
  gp_fold <- gp_optim(
    gp_fold,
    input[train, ],
    y[train],
    trials = n[train],
    tol = 1e-5,
    restarts = 5
  )
  
  pred <- gp_pred(
    gp_fold,
    input[test, ],
    transform = TRUE,
    quantiles = c(0.05, 0.5, 0.95),
    trials = n[test]
  )
  
  draws <- gp_draw(
    gp_fold,
    input[test, ],
    draws = 2000,
    transform = TRUE,
    target = TRUE,
    marginal = TRUE,
    trials = n[test]
  )
  
  draws_prop <- draws / n[test]
  
  lower <- apply(draws_prop, 1, quantile, probs = 0.05)
  upper <- apply(draws_prop, 1, quantile, probs = 0.95)
  
  results[[as.character(b)]] <- data.frame(
    block = as.character(b),
    observed = y[test] / n[test],
    predicted = pred$mean,
    lower = lower,
    median = pred$quantiles[, 2],
    upper = upper,
    covered = (y[test] / n[test] >= lower) &
      (y[test] / n[test] <= upper),
    trials = n[test]
  )
}

cv <- do.call(rbind, results)

saveRDS(cv, "/Users/joseph/Documents/MATH257_project2/MATH257_project2/data/loo_results.rds")

cv <- readRDS("MATH257_project2/data/loo_results.rds")


# Graph of predicted vs observed

ggplot(cv, aes(x = observed, y = predicted)) +
  geom_point(alpha = 0.6) +
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = 2,
    color = "red"
  ) +
  coord_equal() +
  labs(
    x = "Observed held-out proportion",
    y = "Predicted held-out proportion"
  )

sqrt(mean((cv$observed - cv$predicted)^2))
mean(abs(cv$observed - cv$predicted))

mean(cv$observed >= cv$lower &
       cv$observed <= cv$upper)


cv$rmse_error <- (cv$predicted - cv$observed)^2
cv$absolute_error <- abs(cv$predicted - cv$observed)

sqrt(mean(cv$rmse_error))
mean(cv$absolute_error)

mean(cv$observed >= cv$lower &
       cv$observed <= cv$upper)

r2 <- 1 -
  sum((cv$observed - cv$predicted)^2) /
  sum((cv$observed - mean(cv$observed))^2)

r2

PICP <- mean(cv$covered)
PICP

cv$width <- cv$upper - cv$lower

summary(cv$width)
mean(cv$width)
