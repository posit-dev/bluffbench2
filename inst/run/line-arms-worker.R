# Explicit command-line entry point. Unlike the two source-safe library scripts,
# this file executes evaluations and must not be sourced during prompt review.
main <- function() {
  args <- commandArgs(trailingOnly = TRUE)
  if (!length(args) %in% c(2L, 3L) || !args[1] %in% c("all", "pilot", "full")) {
    stop("Usage: line-arms-worker.R all|pilot|full OUTPUT_DIR [PILOT_DIR]")
  }
  devtools::load_all()
  source("inst/run/run-line-arms.R", local = TRUE)
  if (args[1] == "all") {
    root <- normalizePath(args[2], mustWork = TRUE)
    writeLines(as.character(Sys.getpid()), file.path(root, "worker.pid"))
    status <- function(state) {
      line_arm_write_json(
        list(
          status = state,
          pid = Sys.getpid(),
          updated = format(Sys.time(), tz = "UTC", usetz = TRUE)
        ),
        file.path(root, "status.json")
      )
    }
    status("pilot_running")
    on.exit(status("worker_exited"), add = TRUE)
    pilot <- file.path(root, "pilot")
    run_line_arms("pilot", pilot, execute = TRUE)
    status("pilot_awaiting_review")
    deadline <- Sys.time() + 30 * 60
    while (!file.exists(file.path(root, "pilot-approved"))) {
      if (Sys.time() > deadline) {
        stop("Pilot review timed out; full run was not started.")
      }
      Sys.sleep(2)
    }
    status("full_running")
    run_line_arms(
      "full",
      file.path(root, "full"),
      execute = TRUE,
      pilot_dir = pilot
    )
    final <- jsonlite::read_json(file.path(root, "full", "status.json"))
    status(final$status)
    on.exit(NULL, add = FALSE)
    return(invisible(root))
  }
  run_line_arms(
    args[1],
    args[2],
    execute = TRUE,
    pilot_dir = if (length(args) == 3L) args[3] else NULL
  )
}

main()
