json_text <- function(x, pretty = FALSE) {
  if (inherits(x, c("invar_plan", "invar_report"))) {
    attributes(x) <- list(names = names(x))
  }
  as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null",
    na = "null", digits = 17L, pretty = pretty))
}

protected_paths <- function(plan, root) {
  paths <- unlist(lapply(plan$manifest, function(item) {
    c(item$source$path, vapply(item$artifacts, `[[`, "", "path"))
  }), use.names = FALSE)
  if (!is.null(plan$directory)) {
    dir <- resolve_path(root, plan$directory)
    paths <- c(paths, file.path(plan$directory, list.files(dir, pattern = "\\.[Rr]$")))
  }
  inputs <- vapply(unique(paths), function(path) resolve_path(root, path), "",
    USE.NAMES = FALSE)
  c(inputs, vapply(attr(plan, "references"), `[[`, "", "path"))
}

protect_output <- function(file, protected) {
  require_true(scalar_string(file) && !dir.exists(file), "Invalid output.")
  target <- file.path(root_path(dirname(file)), basename(file))
  link <- Sys.readlink(target)
  require_true(is.na(link) || !nzchar(link), "Refusing a symbolic link output.")
  if (file.exists(target)) {
    target <- normalizePath(target, winslash = "/", mustWork = TRUE)
    # Base R has no portable inode comparison. Treat indistinguishable
    # existing files conservatively, including hard links.
    info <- file.info(c(target, protected), extra_cols = FALSE)
    same <- which(info$size[-1] == info$size[1] & info$mtime[-1] == info$mtime[1] &
      info$ctime[-1] == info$ctime[1])
    if (length(same)) {
      require_true(!file_hash(target) %in% vapply(protected[same], file_hash, ""),
        "Output aliases a protected file.")
    }
  }
  require_true(!target %in% protected, "Output aliases a protected file.")
}

atomic_json <- function(x, file) {
  tmp <- tempfile(pattern = ".invar-", tmpdir = dirname(file))
  on.exit(unlink(tmp), add = TRUE)
  writeLines(enc2utf8(json_text(x, pretty = TRUE)), tmp, useBytes = TRUE)
  require_true(file.rename(tmp, file), "Cannot publish output.")
  invisible(file)
}

#' Write a report atomically
#'
#' @param report Result of [verify_contracts()].
#' @param file Output filename. Must not alias a contract or artifact.
#' @return The path invisibly.
#' @md
#' @export
write_report <- function(report, file) {
  require_true(inherits(report, "invar_report"))
  protect_output(file, attr(report, "protected"))
  atomic_json(report, file)
}

#' Evaluate a contract plan
#'
#' Recheck the manifest before evaluating. Skipped contracts receive no
#' new verdict. Only an explicit call to [write_report()] writes JSON.
#' @param plan A plan from [plan_contracts()] or [read_plan()].
#' @param specs Original inline definitions if they contain custom checks.
#' @param runtime_audit Saved astr runtime audit path or list.
#' @param workspace Explicit saved workspace containing all inspected tables.
#' @param provenance Either "off" or "required". Required provenance never
#'   substitutes files from the project for missing workspace artifacts.
#' @param workspace_from Original absolute workspace path for a moved workspace.
#' @return An invar report with coverage, content and provenance.
#' @examples
#' root <- system.file("examples", "project", package = "invar")
#' specs <- read_contracts(root = root)
#' plan <- plan_contracts(specs, root)
#' report <- verify_contracts(plan)
#' report$verdict
#' @md
#' @export
verify_contracts <- function(plan, runtime_audit = NULL, workspace = NULL,
                             provenance = "off", workspace_from = NULL,
                             specs = NULL) {
  require_true(scalar_string(provenance) && provenance %in% c("off", "required"))
  root <- root_path(attr(plan, "root"))
  specs <- validate_plan(plan, root, specs)
  protected <- protected_paths(plan, root)
  scope <- plan$scope
  manifest <- plan$manifest
  data_root <- root
  if (provenance == "required") {
    data_root <- if (scalar_string(workspace) && dir.exists(workspace)) root_path(workspace)
    if (is.null(data_root)) {
      manifest <- lapply(manifest, function(item) {
        item$artifacts <- lapply(item$artifacts, function(a) {
          a["md5"] <- list(NULL)
          a
        })
        item
      })
    } else {
      manifest <- manifest_for(specs, data_root)
      paths <- unlist(lapply(manifest, function(item) {
        vapply(item$artifacts, function(a) resolve_path(data_root, a$path), "")
      }))
      protected <- c(protected, paths)
    }
    if (scope$mode == "targeted" &&
        !identical(json_text(manifest), json_text(plan$manifest))) {
      scope <- full_scope(names(specs), "workspace_manifest_changed")
      scope$removed <- plan$scope$removed
    }
    if (scalar_string(runtime_audit) && file.exists(runtime_audit)) {
      protected <- c(protected, normalizePath(runtime_audit, winslash = "/"))
    }
  }
  ids <- unlist(scope$selected, use.names = FALSE)
  selected <- specs[ids]
  results <- if (is.null(data_root)) {
    lapply(unname(selected), function(spec) {
      inputs <- lapply(spec$artifacts, function(a) list(error = "workspace_unavailable"))
      evaluate_contract(spec, inputs)
    })
  } else {
    evaluate_specs(selected, data_root, manifest)
  }
  status <- aggregate_verdict(vapply(results, `[[`, "", "content"))
  origin <- list(mode = "off", outputs = list())
  overall <- status
  if (provenance == "required") {
    runtime <- tryCatch(runtime_evidence(runtime_audit, data_root, workspace_from),
      error = function(e) "incompatible_runtime")
    origin <- check_outputs(manifest, ids, runtime)
    results <- lapply(results, function(x) {
      relevant <- Filter(function(o) identical(o$contract_id, x$contract_id), origin$outputs)
      if (length(relevant)) {
        x$provenance <- aggregate_verdict(vapply(relevant, `[[`, "", "verdict"))
      }
      x$verdict <- aggregate_verdict(c(x$content, x$provenance))
      with_blockers(x, c(x$assertions, relevant))
    })
    overall <- aggregate_verdict(c(status, origin$verdict))
  }
  report <- list(schema_version = schema_version, evaluator = versions(),
    coverage = scope, manifest = manifest, contracts = results,
    content = status, provenance = origin, verdict = overall)
  if (!length(results)) {
    results <- list(blocked("empty_selection", "evaluate_contracts"))
  }
  report <- with_blockers(report, c(results, list(origin)))
  structure(report, class = "invar_report", protected = protected)
}

#' @export
print.invar_report <- function(x, ...) {
  cat(json_text(x, pretty = TRUE), "\n", sep = "")
  invisible(x)
}

#' @export
print.invar_plan <- function(x, ...) {
  cat(json_text(x, pretty = TRUE), "\n", sep = "")
  invisible(x)
}
