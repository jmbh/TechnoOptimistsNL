# jonashaslbeck@protonmail.com; Feb 2026

# ---------------------------------------
# ------ What is happening here? --------
# ---------------------------------------

# Helpers for the Techno-Optimist analysis


# ---------------------------------------
# ------ Weighted Mean ------------------
# ---------------------------------------

weighted_mean <- function(x, w = NULL, na.rm = TRUE) {
  if (is.null(w)) return(mean(x, na.rm = na.rm))
  weighted.mean(x, w, na.rm = na.rm)
}

# ---------------------------------------
# ------ Weighted Pearson ---------------
# ---------------------------------------

weighted_pearson <- function(x, y, w = NULL, na.rm = TRUE) {
  if (length(x) != length(y)) stop("x and y must have same length")
  n <- length(x)
  if (is.null(w)) w <- rep(1, n)
  if (length(w) != n) stop("w must have same length as x and y")
  
  if (na.rm) {
    ok <- complete.cases(x, y, w)
    x <- x[ok]; y <- y[ok]; w <- w[ok]
  }
  
  sw <- sum(w)
  if (!is.finite(sw) || sw <= 0) stop("sum(w) must be positive and finite")
  
  # weighted means
  mx <- sum(w * x) / sw
  my <- sum(w * y) / sw
  
  # centered
  cx <- x - mx
  cy <- y - my
  
  # weighted correlation
  num <- sum(w * cx * cy)
  den <- sqrt(sum(w * cx * cx) * sum(w * cy * cy))
  
  num / den
}
