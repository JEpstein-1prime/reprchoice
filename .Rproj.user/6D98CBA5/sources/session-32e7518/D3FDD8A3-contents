#' Entropy in Arbitrary Base
#'
#' Computes Shannon entropy using logarithm base `b`.
#'
#' @param p Numeric probability vector.
#' @param b Logarithm base. Defaults to natural base `exp(1)`.
#'
#' @return A numeric entropy value.
#' @export
entropy_b <- function(p, b = exp(1)) {
  stopifnot(is.numeric(p), all(p >= 0), sum(p) > 0, b > 0, b != 1)

  p <- p / sum(p)
  p_pos <- p[p > 0]

  -sum(p_pos * log(p_pos, base = b))
}


#' Effective Number of Cells
#'
#' Computes the effective number of occupied cells.
#'
#' @param p Numeric probability vector.
#' @param b Logarithm base. Defaults to natural base `exp(1)`.
#'
#' @return Effective cell count.
#' @export
neff <- function(p, b = exp(1)) {
  b ^ entropy_b(p, b = b)
}
