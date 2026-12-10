#' Download the raw occurrence data
#'
#' Downloads a file from `url` and writes it to `path`, creating the folder
#' of `path` when it is missing. The file is written as downloaded, never
#' edited.
#'
#' @param url URL of the file to download.
#' @param path Where to write the file, relative to the project root.
#'
#' @return `path`, invisibly.
download_data <- function(url, path = "data-raw/occurrences.csv") {

  # Create the folder for the file, if it does not exist yet
  dir.create(
    dirname(path),
    recursive = TRUE,
    showWarnings = FALSE
  )

  # Download the file and save it, unchanged, at `path`
  utils::download.file(
    url,
    destfile = path,
    mode = "wb"
  )

  # Return the path, without printing it
  invisible(path)
}
