json_text <- function(x, pretty = FALSE) {
  if (inherits(x, c("invar_plan", "invar_report"))) {
    attributes(x) <- list(names = names(x))
  }
  as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null",
    na = "null", digits = NA, pretty = pretty))
}

protected_paths <- function(plan, root) {
  paths <- unlist(lapply(plan$manifest, function(item) {
    c(item$source$path, vapply(item$artifacts, `[[`, "", "path"))
  }), use.names = FALSE)
  if (!is.null(plan$directory)) {
    dir <- resolve_path(root, plan$directory)
    paths <- c(paths, file.path(plan$directory, list.files(dir, pattern = "\\.[Rr]$")))
  }
  vapply(unique(paths), function(path) resolve_path(root, path), "", USE.NAMES = FALSE)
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
#' @return An invar report with coverage, content and provenance.
#' @export
verify_contracts <- function(plan, specs = NULL) {
  root <- root_path(attr(plan, "root"))
  specs <- validate_plan(plan, root, specs)
  selected <- specs[unlist(plan$scope$selected)]
  results <- evaluate_specs(selected, root)
  status <- aggregate_verdict(vapply(results, `[[`, "", "content"))
  report <- list(schema_version = schema_version, evaluator = versions(),
    coverage = plan$scope, manifest = plan$manifest, contracts = results,
    content = status, provenance = list(mode = "off", outputs = list()),
    verdict = status)
  if (!length(results)) {
    report$blocking <- list(list(code = "empty_selection", resolves_with = "evaluate_contracts"))
    report$resolves_with <- "evaluate_contracts"
  }
  structure(report, class = "invar_report", protected = protected_paths(plan, root))
}
