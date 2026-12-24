#' Get this week's TidyTuesday data
#'
#' TidyTuesday puts out a new dataset every Tuesday, and people post what they
#' make with it. This downloads the latest one. Needs the internet.
#'
#' @param date A date, for an earlier week. The default is the most recent Tuesday.
#' @return A named list of data frames, one per CSV file.
#' @references <https://github.com/rfordatascience/tidytuesday>
#' @export
#' @examples
#' \dontrun{
#' week <- tuesday()
#' names(week)
#' }
tuesday <- function(date = Sys.Date()) {
  date <- as.Date(date)
  date <- date - (as.POSIXlt(date)$wday - 2) %% 7
  folder <- sprintf("data/%s/%s", format(date, "%Y"), date)
  listing <- paste0("https://api.github.com/repos/rfordatascience/tidytuesday/contents/", folder)
  files <- tryCatch(suppressWarnings(jsonlite::fromJSON(listing)$name), error = function(e) {
    stop("Could not find a dataset for ", date, ". It may not be out yet, or you may be offline.", call. = FALSE)
  })
  files <- grep("\\.csv$", files, value = TRUE)
  if (!length(files)) stop("The week of ", date, " has no CSV files.", call. = FALSE)
  raw <- paste0("https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/", folder, "/", files)
  message("TidyTuesday ", date, ": ", paste(sub("\\.csv$", "", files), collapse = ", "),
          "\nAbout the data: https://github.com/rfordatascience/tidytuesday/tree/main/", folder)
  stats::setNames(lapply(raw, utils::read.csv), sub("\\.csv$", "", files))
}
