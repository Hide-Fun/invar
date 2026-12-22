example_root <- function() system.file("examples", "project", package = "invar")

project_copy <- function() {
  parent <- tempfile()
  dir.create(parent)
  file.copy(example_root(), parent, recursive = TRUE)
  file.path(parent, "project")
}

sample_result <- function(root) {
  evaluate_specs(read_contracts(root = root), root)[[1L]]
}

codes <- function(result) vapply(result$assertions, `[[`, "", "code")
