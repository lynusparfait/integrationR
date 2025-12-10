simpson_integral <- function(f, a, b, n = 1000) {
  if (n %% 2 == 1) n <- n + 1
  h <- (b - a) / n
  x <- seq(a, b, by = h)
  y <- f(x)

  S <- y[1] + y[length(y)] +
    4 * sum(y[seq(2, length(y) - 1, by = 2)]) +
    2 * sum(y[seq(3, length(y) - 2, by = 2)])

  return(h/3 * S)
}
simpson_integral
