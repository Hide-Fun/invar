#' Compare row counts and numerical quantities
#'
#' Row bounds are inclusive. Summation never drops missing values.
#' Group sets must agree. Elementwise comparisons use row order without
#' recycling. For finite values the boundary is
#' \code{abs(x-y) <= atol + rtol * max(abs(x), abs(y))}.
#' @param a,b Artifact aliases.
#' @param n Exact row count, or NULL when specifying bounds.
#' @param min,max Optional lower and upper bounds.
#' @param column Numeric field in both tables.
#' @param by Fields defining groups.
#' @param atol,rtol Nonnegative finite absolute and relative tolerances.
#' @return An assertion declaration.
#' @export
expected_nrow <- function(a, n = NULL, min = NULL, max = NULL) {
  require_true(scalar_string(a))
  require_true(xor(!is.null(n), !is.null(min) || !is.null(max)))
  if (!is.null(n)) min <- max <- n
  for (bound in list(min, max)) {
    require_true(is.null(bound) ||
      (nonnegative(bound) && bound == floor(bound)))
  }
  require_true(is.null(min) || is.null(max) || min <= max)
  predicate("expected_nrow", a, min = min, max = max)
}

#' @rdname expected_nrow
#' @export
same_nrow <- function(a, b) {
  require_true(scalar_string(a) && scalar_string(b))
  predicate("same_nrow", c(a, b))
}

nonnegative <- function(x) {
  is.numeric(x) && length(x) == 1L && is.null(dim(x)) && is.finite(x) && x >= 0
}

quantity <- function(kind, a, b, column, atol, rtol, ...) {
  require_true(scalar_string(a) && scalar_string(b) && scalar_string(column))
  require_true(nonnegative(atol) && nonnegative(rtol), "Invalid tolerance.")
  predicate(kind, c(a, b), columns = column, atol = atol, rtol = rtol, ...)
}

#' @rdname expected_nrow
#' @export
same_sum <- function(a, b, column, atol = 0, rtol = 0) {
  quantity("same_sum", a, b, column, atol, rtol)
}

#' @rdname expected_nrow
#' @export
same_group_totals <- function(a, b, by, column, atol = 0, rtol = 0) {
  quantity("same_group_totals", a, b, column, atol, rtol, by = by)
}

#' @rdname expected_nrow
#' @export
equal_within <- function(a, b, column, atol = 0, rtol = 0) {
  quantity("equal_within", a, b, column, atol, rtol)
}

numeric_result <- function(kind, tables, p) {
  a <- tables[[1]]
  if (kind == "expected_nrow") {
    outside <- (!is.null(p$min) && nrow(a) < p$min) ||
      (!is.null(p$max) && nrow(a) > p$max)
    return(outcome("row_bound", as.integer(outside)))
  }
  b <- tables[[2]]
  if (kind == "same_nrow") return(outcome("row_count", abs(nrow(a) - nrow(b))))
  x <- a[[p$columns]]
  y <- b[[p$columns]]
  if (!is.numeric(x) || !is.numeric(y)) return(outcome("not_numeric", 1L))
  if (kind == "equal_within" && length(x) != length(y)) {
    return(outcome("length_mismatch", abs(length(x) - length(y))))
  }
  if (kind == "same_group_totals") {
    if (any(incomplete_keys(a[p$by])) || any(incomplete_keys(b[p$by]))) {
      return(blocked("missing_group", "complete_group_keys"))
    }
    ids <- tuple_ids(tables, p$by)
    if (is.null(ids)) return(outcome("key_type_mismatch", 1L))
    difference <- set_difference(ids[[1]], ids[[2]])
    if (difference) return(outcome("group_mismatch", difference))
    x <- vapply(split(x, ids[[1]]), sum, 0)
    y <- vapply(split(y, ids[[2]]), sum, 0)
  } else if (kind == "same_sum") {
    x <- sum(x)
    y <- sum(y)
  }
  if (any(!is.finite(x)) || any(!is.finite(y))) {
    return(blocked("nonfinite_operand", "finite_numeric_values"))
  }
  x <- as.double(x)
  y <- as.double(y)
  scale <- pmax(abs(x), abs(y))
  delta <- abs(x - y)
  limit <- p$atol + p$rtol * scale
  failed <- delta > limit
  # Avoid accepting Inf <= Inf for large opposite-signed operands.
  big <- is.infinite(delta) & is.infinite(limit)
  if (any(big)) {
    s <- scale[big]
    failed[big] <- abs(x[big] / s - y[big] / s) > p$atol / s + p$rtol
  }
  outcome("numeric_difference", sum(failed))
}
