
# simple Longitudinal DGP


# determine the truth ---------------------------------------------------
#
# for a large sample size (n = 1e6) calculate the EY and EY^d
# under an intervention that increases each exposure A1, A2 by 1 unit

n <- 1e6
W <- rnorm(n, sd = 10)
eL1 <- rnorm(n)
eA1 <- rnorm(n)
eL2 <- rnorm(n)
eA2 <- rnorm(n)
eY  <- rnorm(n, sd = 10)

L1 <- 0.5 * W + eL1
A1 <- 0.6 * W + 0.8 * L1 + eA1
L2 <- 0.4 * W + 0.7 * A1 + 0.6 * L1 + eL2
A2 <- 0.3 * W + 0.5 * L2 + eA2
Y  <- 1 + 0.5 * W + 0.4 * L1 + 0.3 * L2 + 1.2 * A1 + 0.8 * A2 + eY

A1d <- A1 + 1
L2d <- 0.4 * W + 0.7 * A1d + 0.6 * L1 + eL2
A2d <- (0.3 * W + 0.5 * L2d + eA2) + 1
Yd  <- 1 + 0.5 * W + 0.4 * L1 + 0.3 * L2d + 1.2 * A1d + 0.8 * A2d + eY

truth_EY <- mean(Y)
truth_EYd <- mean(Yd)
truth_diff <- mean(Yd - Y)

truth_vec <- c(EY = truth_EY, EYd = truth_EYd, diff = truth_diff)


# DGP function ------------------------------------------------------------

simple_dgp_fun <- function(n = 8000) {

  unif_noise <- function(n) {
    runif(n) * 50 - 25
  }

  laplace_noise <- function(n) {
    rexp(n, rate = 10) * ( rbinom(n = n, size = 1, prob = .5) * 2 - 1 )
  }

  poisson_noise <- function(n) {
    rpois(n, lambda = 3) - 3
  }

  W <- rnorm(n, sd = 10)
  L1 <- 0.5 * W + rnorm(n)
  A1 <- 0.6 * W + 0.8 * L1 + rnorm(n)
  L2 <- 0.4 * W + 0.7 * A1 + 0.6 * L1 + rnorm(n)
  A2 <- 0.3 * W + 0.5 * L2 + rnorm(n)

  Y <- 1 + 0.5 * W + 0.4 * L1 + 0.3 * L2 + 1.2 * A1 + 0.8 * A2 +
    rnorm(n, sd = 5)

  df <- data.frame(
    W = W,
    L1 = L1,
    A1 = A1,
    L2 = L2,
    A2 = A2,
    Y = Y
  )

  return(list(df = df, truth = truth_vec))
}

simple_dgp <- create_dgp(.dgp_fun = simple_dgp_fun,
                         .name = 'Simple DGP')
