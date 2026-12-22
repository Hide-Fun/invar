require_true <- function(ok, message = "Invalid declaration.") {
  if (!isTRUE(ok)) stop(message, call. = FALSE)
}

strings <- function(x, empty = FALSE) {
  is.character(x) && is.null(dim(x)) && (empty || length(x) > 0L) &&
    !anyNA(x) && all(nzchar(x)) && !anyDuplicated(x)
}

scalar_string <- function(x) strings(x) && length(x) == 1L

named_items <- function(x, empty = FALSE) {
  length(x) == 0L && empty || strings(names(x))
}

relative_path <- function(path) {
  require_true(scalar_string(path) &&
    !grepl("^(/|[A-Za-z]:)|[[:cntrl:]]", path) &&
    !grepl("\\", path, fixed = TRUE) && !startsWith(path, "~"),
  "Expected a project-relative path.")
  parts <- strsplit(path, "/", fixed = TRUE)[[1L]]
  require_true(!".." %in% parts, "Parent traversal is not allowed.")
  parts <- parts[!parts %in% c("", ".")]
  require_true(length(parts) > 0L, "Empty path.")
  paste(parts, collapse = "/")
}

root_path <- function(root) {
  require_true(scalar_string(root) && dir.exists(root), "Expected a project directory.")
  normalizePath(root, winslash = "/", mustWork = TRUE)
}

resolve_path <- function(root, path) {
  parts <- strsplit(relative_path(path), "/", fixed = TRUE)[[1L]]
  prefix <- paste0(sub("/$", "", root), "/")
  current <- root
  for (part in parts) {
    current <- file.path(current, part)
    if (file.exists(current)) {
      current <- normalizePath(current, winslash = "/", mustWork = TRUE)
      require_true(startsWith(current, prefix), "Path leaves the project.")
    } else {
      link <- Sys.readlink(current)
      require_true(is.na(link) || !nzchar(link), "Dangling symbolic link.")
    }
  }
  current
}

file_hash <- function(path) {
  if (!file_test_regular(path)) return(NA_character_)
  suppressWarnings(unname(tools::md5sum(path)))
}

file_test_regular <- function(path) {
  isTRUE(utils::file_test("-f", path))
}

#' Declare a saved CSV artifact
#'
#' Fields default to character. The reader accepts UTF-8 with a header,
#' commas, doubled double quotes, decimal points and no comment or trimming
#' rules. Missing tokens apply after unquoting, including in quoted fields.
#' @param path File relative to the explicit root.
#' @param columns Named character vector of character, integer, double,
#'   numeric (an alias for double), or logical types.
#' @param role Either "input" or "output".
#' @param na Character vector of exact missing tokens. Use character(0) for none.
#' @param producer Optional expected output script relative to the source root.
#' @return An artifact declaration.
#' @export
csv <- function(path, columns = character(), role = "input", na = "NA",
                producer = NULL) {
  require_true(is.character(columns) && is.null(dim(columns)) &&
    named_items(columns, TRUE) &&
    all(columns %in% c("character", "integer", "double", "numeric", "logical")),
  "Invalid column types or names.")
  require_true(scalar_string(role) && role %in% c("input", "output"))
  require_true(is.character(na) && is.null(dim(na)) && !anyNA(na))
  if (!is.null(producer)) {
    require_true(role == "output")
    producer <- relative_path(producer)
  }
  columns[columns == "numeric"] <- "double"
  structure(list(
    path = relative_path(path), role = role, producer = producer,
    reader = list(
      format = "csv", encoding = "UTF-8", sep = ",", quote = '"',
      header = TRUE, dec = ".", comment = "", trim = FALSE,
      columns = columns, na = sort(unique(na), method = "radix")
    )
  ), class = "invar_artifact")
}
