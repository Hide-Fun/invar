aggregate_verdict <- function(values) {
  if ("not_holds" %in% values) return("not_holds")
  if (!length(values) || "undetermined" %in% values) return("undetermined")
  "holds"
}

outcome <- function(code = "ok", count = 0L) {
  list(
    verdict = if (count) "not_holds" else "holds",
    code = if (count) code else "ok",
    violation_count = count, blocking = list()
  )
}

blocked <- function(code, need) {
  list(
    verdict = "undetermined", code = code, violation_count = NULL,
    blocking = list(list(code = code, resolves_with = need)),
    resolves_with = need
  )
}

run_predicate <- function(pred, inputs) {
  used <- inputs[pred$uses]
  errors <- unique(unlist(lapply(used, `[[`, "error")))
  if (length(errors)) {
    result <- blocked(errors[1L], "stable_readable_csv")
    result$blocking <- lapply(errors, function(code) {
      list(code = code, resolves_with = "stable_readable_csv")
    })
    return(result)
  }
  tables <- lapply(used, `[[`, "data")
  p <- pred$params
  fields <- unique(c(p$by, p$columns))
  missing <- sum(vapply(tables, function(x) length(setdiff(fields, names(x))), 0))
  if (missing) return(outcome("missing_column", missing))
  if (pred$kind == "no_missing") {
    return(outcome("missing_value", sum(is.na(tables[[1]][p$columns]))))
  }
  if (pred$kind == "has_columns") return(outcome())
  if (pred$kind == "column_type") {
    mismatch <- typeof(tables[[1]][[p$columns]]) != p$type
    return(outcome("column_type", as.integer(mismatch)))
  }
  if (pred$kind == "custom") return(custom_result(pred, tables))
  if (pred$kind %in% c("same_nrow", "expected_nrow", "same_sum",
                       "same_group_totals", "equal_within")) {
    return(numeric_result(pred$kind, tables, p))
  }
  key_result(pred$kind, tables, p)
}

evaluate_contract <- function(spec, inputs) {
  results <- list()
  for (alias in names(inputs)) {
    x <- inputs[[alias]]
    if (length(x$missing) || !is.null(x$error)) {
      status <- if (length(x$missing)) {
        outcome("missing_column", length(x$missing))
      } else {
        blocked(x$error, "stable_readable_csv")
      }
      results[[length(results) + 1L]] <- c(list(id = alias, stage = "schema"), status)
    }
  }
  ready <- !any(vapply(inputs, function(x) length(x$missing) > 0L, logical(1)))
  for (stage in c("requires", "ensures")) {
    for (id in names(spec[[stage]])) {
      pred <- spec[[stage]][[id]]
      status <- if (stage == "ensures" && !ready) {
        blocked("prerequisite_failed", "satisfied_prerequisites")
      } else {
        run_predicate(pred, inputs)
      }
      if (stage == "requires" && status$verdict != "holds") ready <- FALSE
      results[[length(results) + 1L]] <- c(list(
        id = id, stage = stage, columns = as.list(unname(pred$params$columns))
      ), status)
    }
  }
  with_blockers(list(
    contract_id = spec$id,
    content = aggregate_verdict(vapply(results, `[[`, "", "verdict")),
    assertions = results
  ), results)
}

evaluate_specs <- function(specs, root, manifest = manifest_for(specs, root)) {
  fetch <- table_cache(specs, root, by_contract(manifest))
  lapply(names(specs), function(id) evaluate_contract(specs[[id]], fetch(id)))
}
