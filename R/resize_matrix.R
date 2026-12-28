#' Resize one dimension of a numeric matrix
#'
#' @param x A numeric matrix.
#' @param n Positive integer specifying the target number of rows.
#' @return A matrix with \code{n} rows and the original number of columns.
#' @noRd
#'
resize_axis <- function(x, n) {

  m <- nrow(x)

  # No resizing required
  if (m == n)
    return(x)

  # Single input row
  if (m == 1L)  return(x[rep(1L, n), , drop = FALSE])

  # Upsampling: linear interpolation
  if (n > m) {
    pos <- seq(1, m, length.out = n)
    lo <- floor(pos)
    hi <- pmin(lo + 1L, m)
    w  <- pos - lo
    return(x[lo, , drop = FALSE] * (1 - w) + x[hi, , drop = FALSE] * w)
  }

  # Downsampling: integer ratio (block averaging)
  if (m %% n == 0) {
    k <- m %/% n
    return(rowsum(x, rep(seq_len(n), each = k)) / k)
  }

  # Downsampling: non-integer ratio (area averaging)
  edges <- seq(0, m, length.out = n + 1L)
  out <- matrix(0, nrow = n, ncol = ncol(x))

  for (i in seq_len(n)) {
    left  <- edges[i]
    right <- edges[i + 1L]
    idx <- seq.int(floor(left) + 1L, ceiling(right))
    w <- pmax(0, pmin(idx, right) - pmax(idx - 1L, left))
    out[i, ] <- colSums(x[idx, , drop = FALSE] * w) / (right - left)
  }
  out
}

#' Resize a numeric matrix
#'
#' Uses area averaging for downsampling and linear interpolation for upsampling.
#'
#' @param x A numeric matrix.
#' @param size A vector of two positive integers specifying the target dimensions.
#' @return A numeric matrix with dimensions specified by \code{size}.
#' @noRd
#'
resize_matrix <- function(x, size) {

  stopifnot(
    is.matrix(x),
    is.numeric(x),
    length(size) == 2L,
    all(is.finite(size)),
    all(size > 0),
    all(size == floor(size)),
    all(dim(x) > 0)
  )

  # Resize rows and columns independently
  x <- resize_axis(x, size[1])
  x <- t(resize_axis(t(x), size[2]))

  dimnames(x) <- NULL

  x
}
