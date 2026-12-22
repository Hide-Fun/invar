schema_version <- "1.0"

versions <- function() {
  package <- environment(versions)
  version <- if (isNamespace(package)) {
    as.character(utils::packageVersion("invar"))
  } else {
    unname(package$source_version)
  }
  list(invar = version, r = as.character(getRversion()))
}

array <- function(x) as.list(unname(x))

describe_check <- function(pred, id, stage) {
  params <- pred$params
  for (key in intersect(names(params), c("by", "columns"))) {
    params[[key]] <- array(params[[key]])
  }
  list(id = id, stage = stage, kind = pred$kind, uses = array(pred$uses),
    parameters = if (length(params)) params else NULL)
}

manifest_for <- function(specs, root) {
  root <- root_path(root)
  hashes <- new.env(parent = emptyenv())
  fingerprint <- function(path) {
    full <- resolve_path(root, path)
    if (is.null(hashes[[full]])) hashes[[full]] <- file_hash(full)
    if (!is.na(hashes[[full]])) hashes[[full]] else NULL
  }
  lapply(unname(specs), function(spec) {
    artifacts <- lapply(names(spec$artifacts), function(alias) {
      a <- spec$artifacts[[alias]]
      reader <- a$reader
      reader$columns <- lapply(names(reader$columns), function(name) {
        list(name = name, type = reader$columns[[name]])
      })
      reader$na <- array(reader$na)
      list(alias = alias, path = a$path, role = a$role, producer = a$producer,
        reader = reader, md5 = fingerprint(a$path))
    })
    checks <- list()
    for (stage in c("requires", "ensures")) {
      for (id in names(spec[[stage]])) {
        checks[[length(checks) + 1L]] <- describe_check(spec[[stage]][[id]], id, stage)
      }
    }
    list(contract_id = spec$id, source = spec$source,
      artifacts = artifacts, checks = checks)
  })
}

full_scope <- function(ids, limitation = character()) {
  reason <- if (length(limitation)) "full_fallback" else "full_requested"
  list(mode = "full", selected = array(ids), skipped = list(),
    decisions = lapply(ids, function(id) list(contract_id = id, reasons = list(reason))),
    removed = list(), evidence = list(), limitations = array(limitation))
}

#' Plan evaluation of saved artifacts
#'
#' Planning reads fingerprints but executes no checks. A plan contains no
#' functions. Use [write_plan()] and [read_plan()] for JSON round trips.
#' @param specs A contract or list of contracts, usually from [read_contracts()].
#' @param root Explicit project directory.
#' @param audit,base_audit Saved head and base astr static JSON paths or lists.
#' @param diff Explicit unified diff lines for those revisions. Use character(0)
#'   only for identical analyzed sources.
#' @param previous Comparable previous full report or its JSON path.
#' @param depth Maximum traversal depth. Reaching it triggers full evaluation.
#' @return An invar plan with a content manifest and selected scope.
#' @export
plan_contracts <- function(specs, root, audit = NULL, base_audit = NULL,
                           diff = NULL, previous = NULL, depth = 20L) {
  require_true(nonnegative(depth) && depth == floor(depth))
  root <- root_path(root)
  directory <- attr(specs, "directory")
  specs <- ordered_specs(specs)
  manifest <- manifest_for(specs, root)
  scope <- select_scope(manifest, audit, base_audit, diff, previous, depth)
  plan <- list(schema_version = schema_version, evaluator = versions(),
    directory = directory, scope = scope, manifest = manifest)
  inline <- if (is.null(directory) && !has_custom(manifest)) specs else NULL
  structure(plan, class = "invar_plan", root = root, inline = inline)
}

has_custom <- function(manifest) {
  any(vapply(manifest, function(item) {
    any(vapply(item$checks, function(p) p$kind == "custom", logical(1)))
  }, logical(1)))
}

validate_plan <- function(plan, root, specs) {
  require_true(inherits(plan, "invar_plan") &&
    identical(plan$schema_version, schema_version) &&
    identical(plan$evaluator, versions()), "Incompatible plan.")
  if (!is.null(plan$directory)) {
    specs <- read_contracts(plan$directory, root)
  } else if (is.null(specs)) {
    specs <- attr(plan, "inline")
    require_true(!is.null(specs), "Supply the original inline contracts.")
  }
  specs <- ordered_specs(specs)
  scope <- plan$scope
  ids <- c(scope$selected, scope$skipped)
  require_true(scope$mode %in% c("full", "targeted") &&
    (scope$mode != "full" || !length(scope$skipped)) &&
    !anyDuplicated(ids) && setequal(unlist(ids), names(specs)) &&
    identical(json_text(manifest_for(specs, root)), json_text(plan$manifest)),
  "Stale or invalid plan. Rebuild it from current evidence.")
  specs
}

#' Save or restore a trusted plan
#'
#' JSON contains project-relative references only. Loading re-evaluates
#' trusted definitions and checks their fingerprints and all artifact hashes.
#' @param plan A plan from [plan_contracts()].
#' @param file Destination or source filename.
#' @param root Explicit project directory.
#' @param specs Original definitions for a saved inline plan.
#' @return The path invisibly when writing, or a validated plan when reading.
#' @export
write_plan <- function(plan, file) {
  require_true(inherits(plan, "invar_plan"))
  protect_output(file, protected_paths(plan, attr(plan, "root")))
  atomic_json(plan, file)
}

#' @rdname write_plan
#' @export
read_plan <- function(file, root, specs = NULL) {
  root <- root_path(root)
  require_true(file_test_regular(file))
  plan <- structure(jsonlite::read_json(file, simplifyVector = FALSE),
    class = "invar_plan", root = root)
  validated <- validate_plan(plan, root, specs)
  if (is.null(plan$directory) && !has_custom(plan$manifest)) {
    attr(plan, "inline") <- validated
  }
  plan
}
