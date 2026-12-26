#' Download IRS SOI ZIP code data
#'
#' @description
#' Downloads the IRS "all AGI" ZIP code file (`{yy}zpallagi.csv`) for each
#' requested year from irs.gov and saves it as `zipcode{year}.csv.gz` in
#' `path`, the layout expected by [duckdb_load_prepare_soi()]. Years already
#' present in `path` are skipped unless `overwrite = TRUE`.
#' (https://www.irs.gov/statistics/soi-tax-stats-individual-income-tax-statistics-zip-code-data-soi)
#'
#' @param years Integer vector of tax years, e.g. `2023` or `2011:2023`.
#'   IRS files are available from 2011; NBER mirrors covered 2005-2020.
#' @param path Folder to save files in (created if needed).
#' @param overwrite Re-download years that already exist.
#'
#' @return Invisibly, the paths of files written.
#'
#' @examples
#' \dontrun{
#' download_soi(2023, "~/Documents/Data/irs_zip_soi")}
#'
#' @export
download_soi <- function(years, path = "data", overwrite = FALSE) {
  stopifnot(is.numeric(years), all(years >= 2011))
  dir.create(path, showWarnings = FALSE, recursive = TRUE)
  written <- character()
  for (year in years) {
    out <- file.path(path, sprintf("zipcode%d.csv.gz", year))
    if (file.exists(out) && !overwrite) {
      message("Skipping ", year, " (already in ", path, ")")
      next
    }
    url <- sprintf("https://www.irs.gov/pub/irs-soi/%02dzpallagi.csv", year %% 100)
    tmp <- tempfile(fileext = ".csv")
    on.exit(unlink(tmp), add = TRUE)
    message("Downloading ", year, " from ", url)
    utils::download.file(url, tmp, mode = "wb", quiet = TRUE,
                         headers = c("User-Agent" = "Mozilla/5.0"))
    data.table::fwrite(data.table::fread(tmp), out, compress = "gzip")
    written <- c(written, out)
  }
  invisible(written)
}
