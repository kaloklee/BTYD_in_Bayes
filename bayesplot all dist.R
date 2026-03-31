library(dplyr)
library(ggplot2)

mus <- rnorm(10, 4, 1)
sigmas <- abs(rnorm(10, .5, .1))

x <- data.frame(
  draw = seq_along(mus),
  mu = mus,
  sigma = sigmas
)


# Find the overall x limits of the plot

length(c(
  qnorm(p = .0001, x$mu, x$sigma), 
  qnorm(p = .9999, x$mu, x$sigma)
))

x_lim <- range(c(
  qnorm(p = .0001, x$mu, x$sigma), 
  qnorm(p = .9999, x$mu, x$sigma)
))


# Draw the curves' densities at these x values
x_grid <- seq(x_lim[1], x_lim[2], length.out = 1000)


# Compute the densities on the x-grid for each curve
x <- x |> 
  group_by(draw, mu, sigma) |> 
  summarise(
    x = x_grid,
    y = dnorm(x, mu, sigma)
  ) |> 
  ungroup()

ggplot(x) +
  geom_line(
    aes(x = x, y = y, group = draw)
  )

ggplot() + xlim(c(-3,3)) + geom_function(fun=dnorm, args=list(mean=0,sd=1))
