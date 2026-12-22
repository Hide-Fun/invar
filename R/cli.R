#' Run the invar command line interface
#'
#' @param args Character vector: check ROOT optionally followed by --output FILE.
#' @return Integer exit status: 0 passed, 1 violated, 2 invalid/error,
#'   3 undetermined or empty.
#' @export
invar_cli <- function(args = commandArgs(trailingOnly = TRUE)) {
  tryCatch({
    require_true(length(args) %in% c(2L, 4L) && args[1] == "check" &&
      (length(args) == 2L || args[3] == "--output"))
    root <- args[2]
    # Keep output from trusted definitions and custom checks out of JSON.
    invisible(utils::capture.output({
      specs <- read_contracts(root = root)
      report <- verify_contracts(plan_contracts(specs, root))
    }))
    if (length(args) == 4L) {
      write_report(report, args[4])
    } else {
      cat(json_text(report), "\n", sep = "")
    }
    switch(report$verdict, holds = 0L, not_holds = 1L, undetermined = 3L)
  }, error = function(e) {
    message("invar: invalid invocation, configuration, or evaluation error.")
    2L
  })
}
