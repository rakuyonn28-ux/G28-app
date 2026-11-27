# ---------------------------------------------------------------------------
# P10 - feedback for slow operations (S4b-07).
#
# Every scoring click runs through scoring_feedback(): a progress bar (the
# waiting state), a success or failure notification (the outcome) and one log
# line with the elapsed time. A refused input gets its own notification naming
# the number of errors and the first problem class, so "waiting", "success" and
# "failure" cannot look alike.
#
# Why the elapsed time is measured here, not in the page: one place then owns
# the number that the notification, the log and the tests quote.
# ---------------------------------------------------------------------------

# A scoring function reports its own 0..1 stages through these two helpers. The
# outer scoring_feedback() bar runs 0.05 -> 0.20 before the expression and then
# adds 0.75, so the inner stages are mapped into 0.20..0.90. Keeping the mapping
# in a pure function makes it testable without a Shiny session.
scoring_stage_value <- function(value) 0.20 + 0.70 * value

scoring_stage <- function(value, detail = NULL) {
  shiny::setProgress(scoring_stage_value(value), detail = detail)
}

# Runs `expr`, shows progress while it runs and reports the outcome. Returns the
# value on success and the condition object on failure (the caller decides how
# to render the failure; the page never shows a stack trace).
scoring_feedback <- function(label, module, expr) {
  started <- Sys.time()
  result <- tryCatch(
    shiny::withProgress(
      message = label,
      value = 0.05,
      detail = "validating the input...",
      {
        shiny::incProgress(0.15, detail = "scoring...")
        value <- force(expr)
        shiny::incProgress(0.75, detail = "preparing the result...")
        value
      }
    ),
    error = function(e) e
  )
  elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))

  if (inherits(result, "error")) {
    app_log(
      "error", module,
      sprintf("%s failed after %.2f s: %s", label, elapsed, conditionMessage(result)),
      error_class = "scoring"
    )
    shiny::showNotification(
      sprintf("%s failed after %.1f s: %s", label, elapsed, conditionMessage(result)),
      type = "error", duration = 10
    )
    return(result)
  }

  app_log("info", module, sprintf(
    "%s scored %s in %.2f s", label, log_frame_summary(result), elapsed
  ))
  shiny::showNotification(
    sprintf("%s finished in %.1f s", label, elapsed),
    type = "message", duration = 3
  )
  result
}

# A refusal is not an error dialog: the validation report on the page carries the
# detail, and this notification says only that nothing was scored and where to
# look. Logged with the first issue class so the log is greppable by cause.
notify_refusal <- function(check, module) {
  if (is.null(check) || isTRUE(check$ok)) return(invisible(NULL))
  issues <- if (is.null(check$issues)) issues_frame() else check$issues
  first <- if (nrow(issues)) as.character(issues$type[1]) else "unknown"
  message <- sprintf(
    "Input refused: %d error(s); first problem class '%s'. Nothing was scored. See the validation report.",
    length(check$errors), first
  )
  app_log("warn", module, sprintf(
    "input refused: %d error(s), first class %s", length(check$errors), first
  ), error_class = first)
  shiny::showNotification(message, type = "error", duration = 8)
  invisible(message)
}
