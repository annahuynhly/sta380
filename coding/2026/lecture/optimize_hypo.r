

ll <- function(mu, x, n, sigma){
  part1 <- (2 * pi * sigma^2)^(-(n/2))
  part2 <- sum((x - mu)^2)
  part3 <- exp((-1/(2*sigma^2)) * part2)
  return(part1*part3)
}

samp <- rnorm(30, mean = 10, sd = 2.5)

optimize(ll, lower = 7, upper = 30000, maximum = TRUE,
         x = samp, n = 30, sigma = 2.5)

ll(mu = 1, x = samp, n = 30, sigma = 2.5)

samp <- rnorm(30, mean = 10, sd = 2.5)


samp <- rnorm(30, mean = 10, sd = 2.5)

# Log-likelihood version
logll <- function(mu, x, sigma) {
  n <- length(x)
  -n/2 * log(2*pi*sigma^2) - sum((x - mu)^2)/(2*sigma^2)
}

optimize(logll, lower = 7, upper = 300, maximum = TRUE,
         x = samp, sigma = 2.5)

optimize(logll, lower = 0, upper = 300, maximum = TRUE,
         x = samp, sigma = 2.5)


