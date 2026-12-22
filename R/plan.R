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

json_array <- function(x) as.list(unname(x))

describe_check <- function(pred, id, stage) {
  params <- pred$params
  for (key in intersect(names(params), c("by", "columns"))) {
    params[[key]] <- json_array(params[[key]])
  }
  list(id = id, stage = stage, kind = pred$kind, uses = json_array(pred$uses),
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
      reader$na <- json_array(reader$na)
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
  list(mode = "full", selected = json_array(ids), skipped = list(),
    decisions = lapply(ids, function(id) list(contract_id = id, reasons = list(reason))),
    removed = list(), evidence = list(), limitations = json_array(limitation))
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
#' @md
#' @export
plan_contracts <- function(specs, root, audit = NULL, base_audit = NULL,
                           diff = NULL, previous = NULL, depth = 20L) {
  require_true(nonnegative(depth) && depth == floor(depth))
  root <- root_path(root)
  directory <- attr(specs, "directory")
  specs <- ordered_specs(specs)
  manifest <- manifest_for(specs, root)
  evidence <- Filter(function(x) scalar_string(x) && file_test_regular(x),
    list(audit = audit, base_audit = base_audit, previous = previous))
  references <- lapply(evidence, function(path) {
    list(path = normalizePath(path, winslash = "/"), md5 = file_hash(path))
  })
  scope <- select_scope(manifest, audit, base_audit, diff, previous, depth)
  if (length(references)) {
    scope$references <- lapply(names(references), function(kind) {
      ref <- references[[kind]]
      prefix <- paste0(sub("/$", "", root), "/")
      path <- if (startsWith(ref$path, prefix)) substring(ref$path, nchar(prefix) + 1L)
      list(kind = kind, path = path, md5 = ref$md5)
    })
  }
  plan <- list(schema_version = schema_version, evaluator = versions(),
    directory = directory, scope = scope, manifest = manifest)
  inline <- if (is.null(directory) && !has_custom(manifest)) specs else NULL
  structure(plan, class = "invar_plan", root = root, inline = inline,
    references = references)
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
  for (ref in attr(plan, "references")) {
    require_true(identical(file_hash(ref$path), ref$md5), "Stale evidence. Rebuild the plan.")
  }
  if (!is.null(plan$directory)) {
    for (item in plan$manifest) {
      source <- item$source
      require_true(identical(file_hash(resolve_path(root, source$path)), source$md5),
        "Stale contract source. Rebuild the plan.")
    }
    specs <- read_contracts(plan$directory, root)
  } else if (is.null(specs)) {
    specs <- attr(plan, "inline")
    require_true(!is.null(specs), "Supply the original inline contracts.")
  }
  specs <- ordered_specs(specs)
  scope <- plan$scope
  ids <- c(scope$selected, scope$skipped)
  for (decision in scope$decisions) {
    skipped <- decision$contract_id %in% unlist(scope$skipped)
    require_true(is.list(decision$reasons) && length(decision$reasons) > 0L &&
      all(vapply(decision$reasons, scalar_string, logical(1))) &&
      identical(skipped, identical(decision$reasons, list("unchanged_outside_impact"))),
    "Inconsistent selection decision.")
  }
  require_true(is.list(scope$selected) && is.list(scope$skipped) &&
    all(vapply(ids, scalar_string, logical(1))) &&
    identical(scope$selected, json_array(sort(as.character(scope$selected), method = "radix"))) &&
    identical(scope$skipped, json_array(sort(as.character(scope$skipped), method = "radix"))) &&
    is.list(scope$decisions) &&
    identical(vapply(scope$decisions, `[[`, "", "contract_id"), names(specs)) &&
    scalar_string(scope$mode) && scope$mode %in% c("full", "targeted") &&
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
#' @md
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
  attr(plan, "references") <- list(plan = list(
    path = normalizePath(file, winslash = "/"), md5 = file_hash(file)
  ))
  for (ref in plan$scope$references) {
    require_true(scalar_string(ref$kind) && ref$kind %in% c("base_audit", "audit", "previous"))
    if (!is.null(ref$path)) {
      attr(plan, "references")[[ref$kind]] <- list(
        path = resolve_path(root, ref$path), md5 = ref$md5
      )
    }
  }
  validated <- validate_plan(plan, root, specs)
  if (is.null(plan$directory) && !has_custom(plan$manifest)) {
    attr(plan, "inline") <- validated
  }
  plan
}
