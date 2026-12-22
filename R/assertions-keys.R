#' Check fields, keys and retained mappings
#'
#' Keys are typed tuples. Missing components and empty character IDs
#' are invalid. Set inclusion ignores multiplicity. Mapping requires
#' unique keys on both sides and compares b against a in b's row order.
#' @param a,b Artifact aliases.
#' @param by Key fields.
#' @param columns Fields to check.
#' @return An assertion declaration for [contract()].
#' @md
#' @export
unique_key <- function(a, by) {
  require_true(scalar_string(a))
  predicate("unique_key", a, by = by)
}

#' @rdname unique_key
#' @export
no_missing <- function(a, columns) {
  require_true(scalar_string(a))
  predicate("no_missing", a, columns = columns)
}

#' @rdname unique_key
#' @export
subset_keys <- function(a, b, by) {
  require_true(scalar_string(a) && scalar_string(b))
  predicate("subset_keys", c(a, b), by = by)
}

#' @rdname unique_key
#' @export
preserve_mapping <- function(a, b, by, columns) {
  require_true(scalar_string(a) && scalar_string(b))
  predicate("preserve_mapping", c(a, b), by = by, columns = columns)
}

incomplete_keys <- function(keys) {
  Reduce(`|`, lapply(keys, function(x) is.na(x) | (is.character(x) & x == "")))
}

# Give each distinct tuple a group number by sorting integer codes for
# its individual components. No delimiter, locale or printing precision.
tuple_ids <- function(tables, by) {
  keys <- lapply(tables, function(x) x[by])
  types <- lapply(keys, function(x) vapply(x, typeof, ""))
  if (!all(vapply(types, identical, logical(1), types[[1L]]))) return(NULL)
  sizes <- vapply(keys, nrow, integer(1))
  codes <- lapply(by, function(name) {
    x <- do.call(c, unname(lapply(keys, `[[`, name)))
    match(x, unique(x))
  })
  idx <- do.call(order, c(unname(codes), list(method = "radix")))
  ids <- integer(length(idx))
  if (length(idx)) {
    changes <- Reduce(`|`, lapply(codes, function(x) diff(x[idx]) != 0L))
    ids[idx] <- cumsum(c(TRUE, changes))
  }
  ends <- cumsum(sizes)
  lapply(seq_along(sizes), function(i) ids[ends[i] - sizes[i] + seq_len(sizes[i])])
}

key_result <- function(kind, tables, p) {
  invalid <- sum(vapply(tables, function(x) sum(incomplete_keys(x[p$by])), 0))
  if (invalid) return(outcome("invalid_key", invalid))
  ids <- tuple_ids(tables, p$by)
  if (is.null(ids)) return(outcome("key_type_mismatch", 1L))
  if (kind == "subset_keys") {
    return(outcome("unknown_key", length(setdiff(ids[[1]], ids[[2]]))))
  }
  if (kind == "same_keys") {
    return(outcome("key_mismatch", set_difference(ids[[1]], ids[[2]])))
  }
  duplicates <- sum(vapply(ids, function(x) sum(duplicated(x)), 0))
  if (duplicates || kind == "unique_key") return(outcome("duplicate_key", duplicates))
  if (kind == "accounted_exclusions") {
    return(partition_result(ids, tables[[3]], p$reason))
  }
  index <- match(ids[[2]], ids[[1]])
  if (anyNA(index)) return(outcome("unknown_key", sum(is.na(index))))
  changed <- Reduce(`|`, lapply(p$columns, function(name) {
    x <- tables[[1]][[name]][index]
    y <- tables[[2]][[name]]
    if (typeof(x) != typeof(y)) return(rep(TRUE, length(y)))
    xor(is.na(x), is.na(y)) | (!is.na(x) & !is.na(y) & x != y)
  }))
  outcome("mapping_changed", sum(changed))
}

#' @rdname unique_key
#' @export
has_columns <- function(a, columns) {
  require_true(scalar_string(a))
  predicate("has_columns", a, columns = columns)
}

#' @rdname unique_key
#' @param column A single field.
#' @param type Expected CSV type as in [csv()].
#' @md
#' @export
column_type <- function(a, column, type) {
  require_true(scalar_string(a) && scalar_string(column) && scalar_string(type))
  type <- csv("table", c(field = type))$reader$columns[[1L]]
  predicate("column_type", a, columns = column, type = type)
}

#' @rdname unique_key
#' @export
same_keys <- function(a, b, by) {
  require_true(scalar_string(a) && scalar_string(b))
  predicate("same_keys", c(a, b), by = by)
}

#' @rdname unique_key
#' @param excluded Alias of the table of excluded keys.
#' @param reason Field containing a nonmissing, nonblank reason for each exclusion.
#' @export
accounted_exclusions <- function(a, b, excluded, by, reason) {
  require_true(all(vapply(list(a, b, excluded, reason), scalar_string, logical(1))))
  predicate("accounted_exclusions", c(a, b, excluded), by = by, reason = reason)
}

partition_result <- function(ids, excluded, reason) {
  if (!reason %in% names(excluded)) return(outcome("missing_column", 1L))
  x <- excluded[[reason]]
  missing <- is.na(x) | !nzchar(trimws(as.character(x)))
  if (any(missing)) return(outcome("missing_reason", sum(missing)))
  overlap <- intersect(ids[[2]], ids[[3]])
  if (length(overlap)) return(outcome("overlap", length(overlap)))
  actual <- c(ids[[2]], ids[[3]])
  outcome("partition_mismatch", set_difference(ids[[1]], actual))
}

set_difference <- function(a, b) length(setdiff(a, b)) + length(setdiff(b, a))
