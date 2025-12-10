rectangle_integral <- function(f, a, b, n = 1000) {
  h <- (b - a) / n
  x <- seq(a + h/2, b - h/2, length.out = n)
  sum(f(x)) * h
}
rectangle_integral
