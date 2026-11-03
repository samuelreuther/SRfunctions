#' Clean sandbox directory
#'
#' Removes common R/Python build artifacts from a directory and its
#' subdirectories: \code{Rplots.pdf}, \code{hs_err_pid*.log}, and
#' \code{.ipynb_checkpoints} folders. Writes a timestamp to
#' \code{<path>/Functions/.last_cleanup.rds} after a successful run
#' (not for \code{dry = TRUE}).
#'
#' On Linux the search uses \code{find}, because \code{fs::dir_ls(recurse = TRUE)}
#' segfaults on HAP (fs 2.1.0).
#'
#' @param path character: path to the sandbox root directory
#' @param dry logical: if TRUE, only list the artifacts and remove nothing
#'
#' @return invisible character vector of removed paths (found paths if dry = TRUE)
#'
#' @examples
#' \dontrun{
#' SR_clean_sandbox(path = "/home/sandbox/sandbox", dry = TRUE)
#' }
#'
#' @export
SR_clean_sandbox <- function(path = "/home/sandbox/sandbox", dry = FALSE) {
  if (!dir.exists(path)) return(invisible())
  if (.Platform$OS.type == "unix") {
    # system() läuft über sh: Muster quoten, sonst globbt sh sie im aktuellen Ordner
    cmd <- paste("find", shQuote(path), "-name", shQuote("*Rplots.pdf"), "-print",
                 "-o", "-name", shQuote("*hs_err_pid*.log"), "-print",
                 "-o", "-name", shQuote("*.ipynb_checkpoints"), "-print")
    targets <- system(cmd, intern = TRUE)
    if (!is.null(attr(targets, "status"))) stop("find failed, status ", attr(targets, "status"))
  } else {
    all_files <- fs::dir_ls(path, recurse = TRUE, all = TRUE)
    targets <- all_files[grepl("Rplots\\.pdf$|hs_err_pid.*\\.log$|\\.ipynb_checkpoints$",
                               all_files, useBytes = TRUE)]
  }
  #
  if (dry) {
    message(sprintf("Dry run: %d artifact(s), nothing removed.", length(targets)))
    return(invisible(targets))
  }
  if (length(targets) > 0) {
    unlink(targets, recursive = TRUE)
    message(sprintf("Removed %d artifact(s).", length(targets)))
  }
  saveRDS(Sys.time(), "/home/sandbox/sandbox/Functions/.last_cleanup.rds") # timestamp, hardcoded path
  invisible(targets)
}
