runtime_block <- function(code) {
  need <- switch(code,
    workspace_unavailable = "saved_workspace",
    workspace_mapping_required = , workspace_mapping_mismatch = "explicit_workspace_mapping",
    missing_hash = "recorded_output_hash",
    missing_bytes = "observed_workspace_bytes",
    producer_unconfirmed = "expected_producer_evidence",
    "complete_unambiguous_runtime_audit"
  )
  blocked(code, need)
}

# A final state must have a single predecessor chain covering every
# recorded version of the file, independent of array or lexical ID order.
final_version <- function(versions) {
  if (!length(versions)) return(NULL)
  ids <- vapply(versions, `[[`, "", "id")
  previous <- vapply(versions, function(v) {
    require_true("previous_version_id" %in% names(v))
    if (is.null(v$previous_version_id)) "" else v$previous_version_id
  }, "")
  if (!strings(ids) || anyDuplicated(previous) || sum(previous == "") != 1L) {
    return(NULL)
  }
  final <- setdiff(ids, previous)
  if (length(final) != 1L) return(NULL)
  cursor <- final
  for (i in seq_along(ids)) {
    j <- match(cursor, ids)
    if (is.na(j)) return(NULL)
    cursor <- previous[[j]]
  }
  if (nzchar(cursor)) return(NULL)
  versions[[match(final, ids)]]
}

one_record <- function(records, id) {
  if (!scalar_string(id)) return(NULL)
  found <- Filter(function(record) identical(record$id, id), records)
  if (length(found) == 1L) found[[1L]] else NULL
}

output_evidence <- function(rt, a) {
  if (is.character(rt)) return(runtime_block(rt))
  files <- Filter(function(file) {
    identical(file$scope, "workspace") &&
      identical(audit_path(file$logical_path, rt$source_root), a$path)
  }, rt$files)
  if (length(files) != 1L) return(runtime_block("ambiguous_file"))
  file <- files[[1L]]
  if (!scalar_string(file$id) || is.null(one_record(rt$files, file$id)) ||
      !isTRUE(file$identity %in% c("existing_realpath", "prospective_path")) ||
      !identical(file$observed_path, file.path(rt$workspace, a$path))) {
    return(runtime_block("ambiguous_file"))
  }
  history <- Filter(function(v) identical(v$file_id, file$id), rt$versions)
  version <- final_version(history)
  if (is.null(version) || is.null(one_record(rt$versions, version$id))) {
    return(runtime_block("ambiguous_version"))
  }
  op <- one_record(rt$operations, version$operation_id)
  run <- one_record(rt$runs, op$run_id)
  evidence <- list(file_id = file$id, version_id = version$id,
    operation_id = op$id, run_id = run$id)
  unknown <- function(code) c(evidence, runtime_block(code))
  if (identical(version$kind, "delete")) return(unknown("deleted_output"))
  if (!is.list(version$overlapping_operation_ids) ||
      length(version$overlapping_operation_ids)) return(unknown("overlapping_writes"))
  if (!identical(version$status, "api_returned") ||
      !isTRUE(version$kind %in% c("replace", "append")) ||
      !isTRUE(version$state$exists) || !identical(version$state$type, "file") ||
      !identical(op$operation, "write") || !identical(op$status, "returned") ||
      !identical(op$effect, version$kind) || !isTRUE(op$counts_as_access) ||
      !identical(op$path$scope, "workspace") ||
      !isTRUE(op$path$identity %in% c("existing_realpath", "prospective_path")) ||
      !identical(op$path$match_path, file$observed_path) ||
      !is.null(op$path_reason) || !is.null(op$path$reason) ||
      !isTRUE(op$end_sequence >= op$start_sequence)) {
    return(unknown("write_unconfirmed"))
  }
  if (!identical(run$status, "succeeded") || !isTRUE(run$exit_status == 0L) ||
      !scalar_string(run$script) || identical(run$cleanup, "unconfirmed")) {
    return(unknown("run_unconfirmed"))
  }
  if (!is.null(a$producer) &&
      (!identical(a$producer, op$source$path) || !identical(op$source$match, "unique"))) {
    return(unknown("producer_unconfirmed"))
  }
  # An operation with no corresponding version can leave the last known
  # state stale. Sequence numbers are only comparable within one run.
  linked <- unlist(lapply(history, `[[`, "operation_id"), use.names = FALSE)
  for (other in rt$operations) {
    if (isTRUE(other$operation %in% c("copy", "move"))) {
      paths <- other$transfer_paths$to
      if (other$operation == "move") paths <- c(paths, other$transfer_paths$from)
      if (any(vapply(paths, function(p) identical(p$match_path, file$observed_path),
        logical(1)))) return(unknown("unresolved_transfer"))
    }
    if (!isTRUE(other$counts_as_access) ||
        !isTRUE(other$operation %in% c("write", "delete")) ||
        !identical(other$path$match_path, file$observed_path) ||
        identical(other$id, op$id)) next
    if (!other$id %in% linked ||
        (identical(other$run_id, op$run_id) &&
          !isTRUE(other$end_sequence < op$start_sequence))) {
      return(unknown("uncertain_later_operation"))
    }
  }
  hash <- version$output_hash
  if (!scalar_string(hash) || !grepl("^[0-9a-f]{32}$", hash)) {
    return(unknown("missing_hash"))
  }
  if (!is.null(op$output_hash) && !identical(op$output_hash, hash)) {
    return(unknown("inconsistent_hash"))
  }
  if (is.null(a$md5)) return(unknown("missing_bytes"))
  c(evidence, outcome("hash_mismatch", as.integer(!identical(hash, a$md5))))
}

check_outputs <- function(manifest, ids, runtime) {
  outputs <- list()
  for (item in manifest) {
    if (!item$contract_id %in% ids) next
    for (a in item$artifacts) {
      if (a$role != "output") next
      result <- tryCatch(output_evidence(runtime, a),
        error = function(e) runtime_block("incompatible_runtime"))
      outputs[[length(outputs) + 1L]] <- c(
        list(contract_id = item$contract_id, alias = a$alias), result)
    }
  }
  status <- aggregate_verdict(vapply(outputs, `[[`, "", "verdict"))
  result <- list(mode = "required", outputs = outputs, verdict = status)
  if (!length(outputs)) {
    return(with_blockers(result, list(blocked("no_selected_output", "designated_output"))))
  }
  with_blockers(result, outputs)
}
