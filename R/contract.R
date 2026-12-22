predicate <- function(kind, uses, ..., check = NULL) {
  require_true(is.character(uses) && length(uses) > 0L &&
    !anyNA(uses) && all(nzchar(uses)))
  params <- list(...)
  for (field in intersect(names(params), c("by", "columns", "reason", "column"))) {
    require_true(strings(params[[field]]), "Invalid field names.")
  }
  structure(list(kind = kind, uses = unname(uses), params = params, check = check),
    class = "invar_predicate")
}

#' Define an independent data contract
#'
#' @param id Stable, nonempty contract identifier.
#' @param description Explanation of the expectation.
#' @param artifacts Named list of [csv()] declarations.
#' @param requires Named prerequisites. A failed or blocked prerequisite
#'   blocks all postconditions of this contract.
#' @param ensures Nonempty named list of postconditions.
#' @return A contract declaration.
#' @md
#' @export
contract <- function(id, description, artifacts, requires = list(), ensures) {
  require_true(scalar_string(id) && scalar_string(description))
  require_true(is.list(artifacts) && named_items(artifacts))
  for (a in artifacts) {
    require_true(inherits(a, "invar_artifact") && identical(a,
      csv(a$path, a$reader$columns, a$role, a$reader$na, a$producer)))
  }
  require_true(is.list(requires) && named_items(requires, TRUE) &&
    is.list(ensures) && named_items(ensures))
  checks <- c(requires, ensures)
  require_true(!anyDuplicated(names(checks)), "Duplicate assertion name.")
  for (p in checks) {
    validate_predicate(p)
    require_true(all(p$uses %in% names(artifacts)), "Unknown alias.")
  }
  structure(list(
    id = id, description = description, artifacts = artifacts,
    requires = requires, ensures = ensures
  ), class = "invar_contract")
}

ordered_specs <- function(specs) {
  if (inherits(specs, "invar_contract")) specs <- list(specs)
  require_true(is.list(specs))
  for (x in specs) {
    require_true(inherits(x, "invar_contract"))
    contract(x$id, x$description, x$artifacts, x$requires, x$ensures)
  }
  ids <- vapply(specs, `[[`, "", "id", USE.NAMES = FALSE)
  require_true(!anyDuplicated(ids), "Duplicate contract ID.")
  names(specs) <- ids
  specs[order(ids, method = "radix")]
}

#' Load trusted contract files
#'
#' Each .R file returns one contract or a list. Files execute in radix
#' order in separate environments with base R and the exported invar API.
#' Only load trusted code. Do not put analysis scripts in this directory.
#' @param path Contract directory relative to root.
#' @param root Explicit project directory.
#' @return A list of contracts ordered by ID, with source references.
#' @export
read_contracts <- function(path = "contracts", root) {
  root <- root_path(root)
  path <- relative_path(path)
  directory <- resolve_path(root, path)
  require_true(dir.exists(directory) && file.access(directory, 4L) == 0L,
    "Cannot read contract directory.")
  files <- sort(list.files(directory, pattern = "\\.[Rr]$"), method = "radix")
  api <- new.env(parent = baseenv())
  package <- environment(read_contracts)
  exports <- if (isNamespace(package)) {
    getNamespaceExports("invar")
  } else {
    package$source_exports
  }
  for (name in exports) api[[name]] <- package[[name]]
  lockEnvironment(api, bindings = TRUE)
  specs <- list()
  for (file in files) {
    source <- file.path(path, file)
    full <- resolve_path(root, source)
    before <- file_hash(full)
    require_true(!is.na(before), "Unreadable contract file.")
    env <- new.env(parent = api)
    value <- eval(parse(file = full, encoding = "UTF-8"), env)
    require_true(identical(before, file_hash(full)), "Contract changed while loading.")
    for (x in ordered_specs(value)) {
      x$source <- list(path = source, md5 = before)
      specs[[length(specs) + 1L]] <- x
    }
  }
  structure(ordered_specs(specs), directory = path)
}

# S3 declarations can be edited after construction. Re-run the same
# constructors before planning, without dispatching to arbitrary names.
validate_predicate <- function(p) {
  require_true(inherits(p, "invar_predicate") && scalar_string(p$kind))
  kinds <- list(
    unique_key = unique_key, no_missing = no_missing, has_columns = has_columns,
    column_type = column_type, subset_keys = subset_keys, same_keys = same_keys,
    preserve_mapping = preserve_mapping, accounted_exclusions = accounted_exclusions,
    expected_nrow = expected_nrow, same_nrow = same_nrow, same_sum = same_sum,
    same_group_totals = same_group_totals, equal_within = equal_within
  )
  if (p$kind == "custom") {
    expected <- assertion(p$uses, p$check)
  } else {
    constructor <- kinds[[p$kind]]
    require_true(is.function(constructor), "Unknown predicate.")
    args <- p$params
    if (p$kind %in% c("column_type", "same_sum", "same_group_totals", "equal_within")) {
      names(args)[names(args) == "columns"] <- "column"
    }
    expected <- do.call(constructor, c(as.list(p$uses), args), quote = TRUE)
  }
  require_true(identical(expected, p), "Invalid predicate parameters.")
}
