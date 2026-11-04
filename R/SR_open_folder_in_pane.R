#' Open folder in the IDE file pane
#'
#' Shows a folder in the Files pane of RStudio / RStudio Server or in the
#' Explorer of Positron.
#'
#' Positron cannot navigate its Explorer to a folder directly. The function
#' focuses the Explorer and opens the first file of the folder, so the
#' Explorer reveals the folder. This works only for folders inside the current
#' workspace. For empty folders or folders outside the workspace, the
#' function only focuses the Explorer.
#'
#' In JupyterLab (R kernel via IRkernel) the function shows a button. A click
#' on it moves the file browser to the folder. The folder must be inside the
#' root of the Jupyter server, and \code{jupyter} must be on the PATH. In
#' other environments only a message with the path is shown.
#'
#' @param path Path to an existing folder. Default is the working directory.
#'
#' @return None
#'
#' @examples
#' \dontrun{
#' SR_open_folder_in_pane("R")
#' }
#'
#' @export
SR_open_folder_in_pane <- function(path = getwd()) {
  if (!dir.exists(path)) {
    stop("Folder does not exist: ", path, call. = FALSE)
  }
  path <- normalizePath(path, winslash = "/")

  if ("tools:positron" %in% search()) {
    positron_env <- as.environment("tools:positron")
    positron_env$.ps.ui.executeCommand("workbench.view.explorer")

    workspace <- normalizePath(positron_env$.ps.ui.workspaceFolder(), winslash = "/")
    files <- list.files(path, full.names = TRUE)
    files <- files[!dir.exists(files)]
    if (!startsWith(tolower(path), tolower(workspace)) || length(files) == 0) {
      message("Positron: folder outside workspace or without files, only Explorer focused.")
      return(invisible(NULL))
    }
    positron_env$.ps.ui.navigateToFile(files[1])
    return(invisible(NULL))
  }

  if (isTRUE(getOption("jupyter.in_kernel")) && requireNamespace("IRdisplay", quietly = TRUE)) {
    server_list <- tryCatch(
      suppressWarnings(system2("jupyter", c("server", "list", "--json"), stdout = TRUE, stderr = FALSE)),
      error = function(e) character()
    )
    roots <- sub('.*"root_dir": *"([^"]*)".*', "\\1", grep('"root_dir"', server_list, value = TRUE))
    roots <- gsub("\\\\\\\\", "/", roots)
    rel <- SR_jupyter_rel_path(path, normalizePath(roots, winslash = "/", mustWork = FALSE))
    if (!is.na(rel)) {
      IRdisplay::display_html(SR_jupyter_button(rel))
      return(invisible(NULL))
    }
  }

  if (!rstudioapi::isAvailable()) {
    message("No RStudio, RStudio Server or Positron (e.g. Jupyter): Files pane not changed. Folder: ", path)
    return(invisible(NULL))
  }
  try(rstudioapi::executeCommand("activateFiles"), TRUE)
  Sys.sleep(0.2)
  try(rstudioapi::filesPaneNavigate(path), TRUE)
  invisible(NULL)
}

# Path relative to the Jupyter server root, NA if outside every root
SR_jupyter_rel_path <- function(path, roots) {
  roots <- sub("/+$", "", roots)
  roots <- roots[path == roots | startsWith(path, paste0(roots, "/"))]
  if (length(roots) == 0) return(NA_character_)
  root <- roots[which.max(nchar(roots))]
  sub("^/", "", substring(path, nchar(root) + 1))
}

# Button that runs JupyterLab command filebrowser:go-to-path on click
SR_jupyter_button <- function(rel) {
  html_escape <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    gsub("'", "&#39;", x, fixed = TRUE)
  }
  args <- paste0('{"path":"', gsub('(["\\\\])', "\\\\\\1", rel), '"}')
  paste0(
    "<button data-commandlinker-command='filebrowser:go-to-path' ",
    "data-commandlinker-args='", html_escape(args), "'>",
    "Show in file browser: ", html_escape(if (rel == "") "/" else rel), "</button>"
  )
}
