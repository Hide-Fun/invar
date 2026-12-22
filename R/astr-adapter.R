saved_json <- function(x) {
  if (is.list(x)) return(x)
  require_true(scalar_string(x) && file_test_regular(x))
  jsonlite::read_json(x, simplifyVector = FALSE)
}

audit_path <- function(path, root) {
  require_true(scalar_string(path) && scalar_string(root))
  prefix <- paste0(sub("/$", "", root), "/")
  if (startsWith(path, prefix)) path <- substring(path, nchar(prefix) + 1L)
  relative_path(path)
}

static_audit <- function(x) {
  audit <- saved_json(x)
  require_true(identical(audit$schema_version, "0.5.0") &&
    identical(audit$tool$name, "astr") && identical(audit$mode, "static") &&
    identical(audit$status, "completed") && scalar_string(audit$root) &&
    identical(audit$inputs$schema_version, audit$schema_version) &&
    isTRUE(audit$inputs$key_version %in% c(1L, 2L)) &&
    scalar_string(audit$inputs$rules_hash) && scalar_string(audit$inputs$astr_version) &&
    is.list(audit$scripts) && is.list(audit$graph$files) &&
    is.list(audit$graph$accesses) && is.list(audit$io) &&
    isTRUE(audit$summary$scripts_unparsed == 0L) &&
    isTRUE(audit$summary$scripts == length(audit$scripts)) &&
    isTRUE(audit$summary$graph_files == length(audit$graph$files)) &&
    isTRUE(audit$summary$io_candidates == length(audit$io)))
  audit
}

script_hashes <- function(audit) {
  keys <- vapply(audit$scripts, `[[`, "", "path")
  hashes <- vapply(audit$scripts, `[[`, "", "md5")
  require_true(!anyDuplicated(keys) && all(grepl("^[0-9a-f]{32}$", hashes)))
  names(hashes) <- keys
  hashes
}

map_downstream <- function(version, audit) {
  files <- audit$graph$files
  keys <- vapply(files, `[[`, "", "key")
  require_true(!anyDuplicated(keys))
  evidence <- list()
  for (node in version$downstream) {
    if (node$type != "file") next
    file <- files[[match(node$key, keys)]]
    require_true(identical(file$scope, "inside_root") &&
      file$identity %in% c("existing_realpath", "prospective_path"))
    paths <- unique(c(file$match_path, unlist(file$paths)))
    require_true(scalar_string(file$match_path))
    for (path in paths) {
      evidence[[length(evidence) + 1L]] <- list(
        version = version$version, path = audit_path(path, audit$root),
        depth = node$depth, via = lapply(node$via, `[[`, "type")
      )
    }
  }
  evidence
}

impact_evidence <- function(audit, base_audit, diff, depth) {
  if (!requireNamespace("astr", quietly = TRUE)) return("astr_unavailable")
  audits <- list(base = static_audit(base_audit), head = static_audit(audit))
  for (key in c("key_version", "rules_hash", "policy_hash", "astr_version")) {
    if (!identical(audits$base$inputs[[key]], audits$head$inputs[[key]])) {
      return("incompatible_audits")
    }
  }
  for (key in c("include", "exclude", "encoding", "max_expansions")) {
    if (!identical(audits$base$configuration[[key]], audits$head$configuration[[key]])) {
      return("incompatible_audits")
    }
  }
  base <- script_hashes(audits$base)
  head <- script_hashes(audits$head)
  scripts <- union(names(base), names(head))
  changed <- scripts[is.na(base[scripts]) | is.na(head[scripts]) |
    base[scripts] != head[scripts]]
  impact <- astr::impact_audit(audits$head, diff = diff,
    base_audit = audits$base, depth = depth)
  if (length(impact$boundary)) return("unresolved_boundary")
  if (length(diff) && !length(impact$versions)) return("empty_reachability")
  evidence <- list()
  requested <- character()
  for (version in impact$versions) {
    reached <- c(version$downstream, version$upstream)
    if (!length(reached)) return("empty_reachability")
    if (any(vapply(reached, function(x) x$depth >= depth, logical(1)))) {
      return("possible_depth_cutoff")
    }
    requested <- c(requested, vapply(version$requests, `[[`, "", "file"))
    mapped <- map_downstream(version, audits[[version$version]])
    if (!length(mapped)) return("no_downstream_mapping")
    evidence <- c(evidence, mapped)
  }
  if (!all(changed %in% requested)) return("incomplete_diff")
  evidence
}

runtime_evidence <- function(input, workspace, workspace_from) {
  if (is.null(workspace)) return("workspace_unavailable")
  if (is.null(input)) return("runtime_unavailable")
  audit <- saved_json(input)
  if (!isTRUE(audit$schema_version %in% c("0.4.2", "0.5.0")) ||
      !identical(audit$mode, "runtime") || !identical(audit$tool$name, "astr")) {
    return("incompatible_runtime")
  }
  rt <- audit$runtime
  if (!identical(audit$status, "completed") ||
      !identical(audit$coverage$runtime, "completed") ||
      !isTRUE(audit$coverage$target_code_executed) ||
      !is.list(rt$issues) || length(rt$issues)) {
    return("incomplete_observation")
  }
  require_true(scalar_string(rt$source_root) && scalar_string(rt$workspace) &&
    all(vapply(rt[c("files", "versions", "operations", "runs")], is.list, logical(1))))
  recorded <- rt$workspace
  if (startsWith(recorded, "{output_dir}/")) {
    directory <- audit$meta$nondeterministic$runtime$output_directory
    require_true(scalar_string(directory))
    recorded <- paste0(directory, substring(recorded, nchar("{output_dir}") + 1L))
  }
  if (is.null(workspace_from)) {
    if (!identical(recorded, workspace)) return("workspace_mapping_required")
  } else if (!identical(workspace_from, recorded)) {
    return("workspace_mapping_mismatch")
  }
  rt
}
