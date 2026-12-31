#' Launch the QSplit Shiny app
#'
#' Opens a point-and-click interface for the same workflow as [QSplit()]:
#' load a table, pick one or more columns, pick the formats, and write one
#' file per part.
#'
#' The app is optional. It needs the \pkg{shiny} package, which QSplit does
#' not install for you. Install it once with
#' `install.packages("shiny")`. The formats you choose inside the app need
#' their own packages too: qs2, arrow, openxlsx, readxl, zip.
#'
#' @param ... Further arguments passed on to [shiny::runApp()], for example
#'   `launch.browser = FALSE` or `port = 3838`.
#'
#' @return Invisibly, the value returned by [shiny::runApp()]. Called for its
#'   side effect: it starts the app.
#'
#' @examples
#' \dontrun{
#' # if (!requireNamespace("shiny", quietly = TRUE)) install.packages("shiny")
#' QSplitApp()
#' QSplitApp(launch.browser = FALSE, port = 3838)
#' }
#'
#' @export
QSplitApp <- function(...) {
  if (!requireNamespace("shiny", quietly = TRUE))
    stop("QSplitApp() needs the shiny package.\n",
         "Install it once with: install.packages(\"shiny\")",
         call. = FALSE)

  app_dir <- system.file("app", package = "QSplit")
  if (!nzchar(app_dir))
    stop("The QSplit app files were not found in the installed package.\n",
         "Try reinstalling: remotes::install_github(\"drhanytag81/QSplit\")",
         call. = FALSE)

  shiny::runApp(app_dir, ...)
}
