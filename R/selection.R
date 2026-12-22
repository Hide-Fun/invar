by_contract <- function(items) {
  ids <- vapply(items, `[[`, "", "contract_id")
  require_true(strings(ids, empty = TRUE))
  names(items) <- ids
  items
}

comparable_baseline <- function(previous) {
  report <- saved_json(previous)
  require_true(identical(report$schema_version, schema_version) &&
    identical(report$evaluator, versions()) &&
    identical(report$coverage$mode, "full") && !length(report$coverage$skipped) &&
    length(report$manifest) > 0L)
  manifest <- by_contract(report$manifest)
  results <- by_contract(report$contracts)
  require_true(identical(names(manifest), names(results)) &&
    identical(names(manifest), unlist(report$coverage$selected, use.names = FALSE)))
  for (item in manifest) {
    require_true(length(item$artifacts) > 0L && length(item$checks) > 0L &&
      "source" %in% names(item))
    for (a in item$artifacts) {
      require_true(all(c("path", "alias", "role", "reader", "md5") %in% names(a)))
    }
    result <- results[[item$contract_id]]
    checked <- Filter(function(x) !identical(x$stage, "schema"), result$assertions)
    verdicts <- vapply(result$assertions, `[[`, "", "verdict")
    require_true(all(verdicts %in% c("holds", "not_holds", "undetermined")) &&
      identical(result$content, aggregate_verdict(verdicts)) &&
      identical(vapply(checked, `[[`, "", "id"), vapply(item$checks, `[[`, "", "id")) &&
      identical(vapply(checked, `[[`, "", "stage"), vapply(item$checks, `[[`, "", "stage")))
  }
  list(manifest = manifest, results = results)
}

artifact_index <- function(manifest) {
  ids <- paths <- character()
  for (item in manifest) {
    keys <- vapply(item$artifacts, `[[`, "", "path")
    paths <- c(paths, keys)
    ids <- c(ids, rep(item$contract_id, length(keys)))
  }
  split(ids, paths)
}

selection_reasons <- function(item, prior, result, impacted) {
  reasons <- character()
  if (is.null(prior)) {
    reasons <- "new_contract"
  } else {
    if (!identical(result$content, "holds") ||
        (!is.null(result$verdict) && result$verdict != "holds")) {
      reasons <- c(reasons, "previous_nonpass")
    }
    if (!identical(json_text(item$source), json_text(prior$source)) ||
        !identical(json_text(item$checks), json_text(prior$checks))) {
      reasons <- c(reasons, "contract_changed")
    }
    if (!identical(json_text(item$artifacts), json_text(prior$artifacts))) {
      reasons <- c(reasons, "artifact_or_reader_changed")
    }
  }
  if (any(vapply(item$artifacts, function(a) is.null(a$md5), logical(1)))) {
    reasons <- c(reasons, "missing_artifact")
  }
  if (has_custom(list(item))) reasons <- c(reasons, "custom_dependencies")
  if (item$contract_id %in% impacted) reasons <- c(reasons, "downstream")
  reasons
}

select_scope <- function(manifest, audit, base_audit, diff, previous, depth) {
  current <- by_contract(manifest)
  ids <- names(current)
  if (is.null(audit) && is.null(base_audit) && is.null(diff) && is.null(previous)) {
    return(full_scope(ids))
  }
  baseline <- tryCatch(comparable_baseline(previous), error = function(e) NULL)
  if (is.null(baseline)) return(full_scope(ids, "incompatible_baseline"))
  removed <- setdiff(names(baseline$manifest), ids)
  fallback <- function(reason) {
    scope <- full_scope(ids, reason)
    scope$removed <- json_array(removed)
    scope
  }
  if (is.null(audit) || is.null(base_audit) || is.null(diff)) {
    return(fallback("missing_impact_inputs"))
  }
  evidence <- tryCatch(
    impact_evidence(audit, base_audit, diff, depth),
    error = function(e) "incompatible_or_unmapped_audit"
  )
  if (is.character(evidence)) return(fallback(evidence))
  paths <- vapply(evidence, `[[`, "", "path")
  impacted <- unique(unlist(artifact_index(current)[paths], use.names = FALSE))
  reasons <- lapply(ids, function(id) {
    selection_reasons(current[[id]], baseline$manifest[[id]],
      baseline$results[[id]], impacted)
  })
  run <- lengths(reasons) > 0L
  decisions <- lapply(seq_along(ids), function(i) {
    why <- if (run[i]) reasons[[i]] else "unchanged_outside_impact"
    list(contract_id = ids[i], reasons = json_array(why))
  })
  list(mode = "targeted", selected = json_array(ids[run]), skipped = json_array(ids[!run]),
    decisions = decisions, removed = json_array(removed), evidence = evidence,
    limitations = list("static_candidates_only"))
}
