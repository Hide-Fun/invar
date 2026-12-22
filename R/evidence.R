#' Declare a trusted custom assertion
#'
#' @param uses Unique names of all required artifacts.
#' @param check Deterministic function receiving only those named tables.
#'   Return one logical value or a list with exactly `verdict` ("holds" or
#'   "not_holds") and `violation_count` (zero or a positive integer,
#'   respectively). NA, errors and invalid returns block the check.
#'   Closures can access untracked state, so these contracts always run.
#' @return An assertion declaration.
#' @md
#' @export
assertion <- function(uses, check) {
  require_true(strings(uses) && is.function(check))
  predicate("custom", uses, check = check)
}

custom_result <- function(pred, tables) {
  tryCatch({
    value <- do.call(pred$check, tables)
    if (is.logical(value) && is.null(dim(value)) && length(value) == 1L) {
      if (is.na(value)) return(blocked("custom_na", "definitive_result"))
      return(outcome("custom_failure", as.integer(!value)))
    }
    if (is.list(value) && length(value) == 2L &&
        setequal(names(value), c("verdict", "violation_count"))) {
      n <- value$violation_count
      if (nonnegative(n) && n == floor(n) &&
          identical(value$verdict, if (n) "not_holds" else "holds")) {
        return(outcome("custom_failure", unname(n)))
      }
    }
    blocked("invalid_return", "valid_custom_result")
  }, error = function(e) blocked("custom_error", "successful_custom_check"))
}

# Retain blockers even when an independent violation wins the aggregate.
with_blockers <- function(result, children) {
  blockers <- unique(do.call(c, lapply(children, `[[`, "blocking")))
  if (length(blockers)) {
    result$blocking <- unname(blockers)
    needs <- unique(vapply(blockers, `[[`, "", "resolves_with"))
    result$resolves_with <- as.list(unname(needs))
  }
  result
}
