trapz_integral <- function(f, a, b, n = 1000) {
  x <- seq(a, b, length.out = n)
  y <- f(x)
  h <- (b - a) / (n - 1)
  h * (sum(y) - (y[1] + y[n]) / 2)
}
trapz_integral
