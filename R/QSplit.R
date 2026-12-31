#' Split a data frame by columns and save each part in multiple formats
#'
#' @param dt A data.frame or data.table.
#' @param col Character vector of column names to split by.
#' @param folder Output folder. Created if missing.
#' @param formats Any of "qs2", "parquet", "csv", "xlsx", single-letter
#'   aliases "q", "p", "c", "x", or "a" / "all" for every format.
#'   Default "qs2".
#' @return Invisibly, the names of the written parts.
#' @export
QSplit <- function(dt, col, folder = "QSplit_output", formats = "qs2") {
  .start <- proc.time()
  formats <- tolower(formats)
  if (any(formats %in% c("a", "all", "b")))
    formats <- c("qs2", "parquet", "csv", "xlsx")
  alias <- c(q = "qs2", p = "parquet", c = "csv", x = "xlsx")
  hit <- formats %in% names(alias)
  formats[hit] <- alias[formats[hit]]
  formats <- intersect(formats, c("qs2", "parquet", "csv", "xlsx"))
  if (!length(formats))
    stop("No valid format. Use qs2, parquet, csv, xlsx, or a for all.")
  main <- all.vars(substitute(dt))[1]
  dt <- data.table::as.data.table(dt)
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  parts <- split(dt, dt[, ..col], drop = TRUE)
  names(parts) <- paste0(main, "_", gsub("[^A-Za-z0-9]+", "_", names(parts)))
  for (nm in names(parts)) {
    if ("qs2" %in% formats)
      qs2::qs_save(parts[[nm]], file.path(folder, paste0(nm, ".qs2")))
    if ("parquet" %in% formats)
      arrow::write_parquet(parts[[nm]], file.path(folder, paste0(nm, ".parquet")))
    if ("csv" %in% formats)
      data.table::fwrite(parts[[nm]], file.path(folder, paste0(nm, ".csv")))
    if ("xlsx" %in% formats)
      openxlsx::write.xlsx(parts[[nm]], file.path(folder, paste0(nm, ".xlsx")))
  }
  cat(length(parts), "parts x", length(formats), "formats =",
      length(parts) * length(formats), "files in",
      round((proc.time() - .start)[["elapsed"]], 2), "seconds\n")
  invisible(names(parts))
}
