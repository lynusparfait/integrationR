adaptive_simpson <- function(f, a, b, tol = 1e-8, max_depth = 20) {

  simpson <- function(f, a, b) {
    c <- (a + b)/2
    (b - a) * (f(a) + 4*f(c) + f(b)) / 6
  }

  recurse <- function(f, a, b, eps, S, fa, fb, fc, depth) {
    c <- (a + b)/2
    d <- (a + c)/2
    e <- (c + b)/2
    fd <- f(d)
    fe <- f(e)
    S_left  <- (c - a) * (fa + 4*fd + fc) / 6
    S_right <- (b - c) * (fc + 4*fe + fb) / 6
    S2 <- S_left + S_right

    if (depth <= 0 || abs(S2 - S) < 15 * eps)
      return(S2 + (S2 - S)/15)

    recurse(f, a, c, eps/2, S_left, fa, fc, fd, depth-1) +
      recurse(f, c, b, eps/2, S_right, fc, fb, fe, depth-1)
  }

  fa <- f(a); fb <- f(b); c <- (a+b)/2; fc <- f(c)
  S <- simpson(f, a, b)

  recurse(f, a, b, tol, S, fa, fb, fc, max_depth)
}
adaptive_simpson
