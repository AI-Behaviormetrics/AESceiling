qwk_quadratic_fixed <- function(x, y, levels) {
  lev <- sort(unique(as.integer(levels)))
  k   <- length(lev)
  
  xf <- factor(x, levels = lev, ordered = TRUE)
  yf <- factor(y, levels = lev, ordered = TRUE)
  
  O <- table(xf, yf)
  N <- sum(O); if (N == 0) return(NA_real_)
  O <- O / N
  
  p <- rowSums(O); q <- colSums(O)
  E <- outer(p, q)
  
  idx <- seq_len(k)
  W   <- outer(idx, idx, function(i, j) ((i - j)^2) / ((k - 1)^2))
  
  1 - sum(W * O) / sum(W * E)
}

clip01 <- function(x) pmax(0, pmin(1, x))
