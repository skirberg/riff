#' Start a report
#'
#' Build it up with the pipe, then save it with [save_report()].
#'
#' @param title What you found, in a few words.
#' @param subtitle What the report covers.
#' @param author,date Who made it and when.
#' @param cover Numbers to draw on the cover, one bar each, with names. `NA` leaves
#'   a gap. The last bar is the bright one.
#' @param cover_note A small line under the bars that says what they show.
#' @param color `"gold"`, `"coral"`, `"mint"`, `"sky"` or `"lilac"`.
#' @param paper `"letter"` or `"a4"`.
#' @return A report.
#' @export
#' @examples
#' cars <- data.frame(model = rownames(mtcars), mpg = mtcars$mpg)
#' riff("Small cars go further", author = "A. Reader", cover = sort(mtcars$mpg)) |>
#'   chapter("The Corolla wins", "Every gallon counts.") |>
#'   exhibit(chart_bars(cars, "model", "mpg"), "The Corolla goes furthest on a gallon",
#'           unit = "Miles per gallon", source = "Motor Trend, 1974")
riff <- function(title, subtitle = NULL, author = NULL, date = format(Sys.Date(), "%B %Y"), cover = NULL,
                 cover_note = NULL, color = "gold", paper = "letter") {
  one_text(title, "title")
  use_color(color)
  if (!is.null(cover)) {
    if (!is.numeric(cover) || !any(cover > 0, na.rm = TRUE)) stop("`cover` must be numbers, with at least one above zero.", call. = FALSE)
    if (any(cover < 0, na.rm = TRUE)) stop("`cover` can't have negative numbers.", call. = FALSE)
    if (length(cover) > 60) stop("`cover` fits up to 60 bars. You gave ", length(cover), ".", call. = FALSE)
  }
  bars <- lapply(seq_along(cover), function(i) {
    list(value = if (is.na(cover[[i]])) NULL else cover[[i]], label = names(cover)[i] %||% "", number = short(cover[[i]]))
  })
  about <- list(title = title, subtitle = subtitle, author = author, date = date, cover_note = cover_note,
                paper = if (pick(paper, c("letter", "a4"), "paper") == "letter") "us-letter" else "a4")
  structure(list(about = about, color = color, cover = bars, blocks = list()), class = "riff")
}

#' Add to a report
#'
#' Text can use `**bold**` and `*italic*`. A blank line starts a new paragraph.
#'
#' @param report A report from [riff()].
#' @param title What this part found, in a sentence.
#' @param text Words.
#' @param numbers For `glance()`: a named vector. Names are the big numbers and
#'   values say what each one means.
#' @param chart Any ggplot.
#' @param unit What the chart measures, and when.
#' @param source,note Where the data came from, and anything the reader should know.
#' @param height Chart height in inches.
#' @return The report with the new part added.
#' @name parts
#' @examples
#' riff("Hello") |> glance(c("32" = "cars were tested")) |> say("It was **1974**.")
NULL

#' @rdname parts
#' @export
glance <- function(report, numbers, title = "At a glance") {
  if (is.null(names(numbers)) || any(!nzchar(names(numbers)))) stop("`numbers` needs names, like c(\"42%\" = \"of people said yes\").", call. = FALSE)
  if (length(numbers) > 6) stop("`numbers` fits up to six. Pick the ones that matter.", call. = FALSE)
  rows <- lapply(seq_along(numbers), function(i) list(number = names(numbers)[i], text = styled(numbers[[i]])))
  add(report, list(kind = "glance", title = title, rows = rows))
}

#' @rdname parts
#' @export
chapter <- function(report, title, text = NULL) {
  one_text(title, "title")
  add(report, list(kind = "chapter", title = title, text = if (!is.null(text)) paragraphs(text)))
}

#' @rdname parts
#' @export
say <- function(report, text) add(report, list(kind = "say", text = paragraphs(text)))

#' @rdname parts
#' @export
shout <- function(report, text) {
  one_text(text, "text")
  add(report, list(kind = "shout", text = text))
}

#' @rdname parts
#' @export
exhibit <- function(report, chart, title, unit = NULL, source = NULL, note = NULL, height = 3.6) {
  if (!ggplot2::is_ggplot(chart)) stop("`chart` must be a ggplot.", call. = FALSE)
  one_text(title, "title")
  # Drawn now, while the report's color is the one in use
  file <- tempfile("exhibit", fileext = ".svg")
  use_color(report$color)
  use_fonts()
  svglite::svglite(file, width = 7.1, height = height, bg = "transparent", fix_text_size = FALSE)
  tryCatch(print(chart), finally = grDevices::dev.off())
  svg <- paste(readLines(file, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  unlink(file)
  add(report, list(kind = "exhibit", title = title, unit = unit, source = source, note = note, svg = svg))
}

#' @rdname parts
#' @export
sources <- function(report, text, title = "About the data") {
  add(report, list(kind = "sources", title = title, text = paragraphs(text)))
}

#' Save a report
#'
#' @param report A report from [riff()].
#' @param file Where to save it. `.pdf` saves the whole report. `.png` saves each
#'   page as a picture to post, with the page number added to the name.
#' @return The file or files saved, invisibly.
#' @export
#' @examples
#' \dontrun{
#' riff("Hello") |> say("One page.") |> save_report("hello.pdf")
#' }
save_report <- function(report, file) {
  check_report(report)
  kind <- tolower(tools::file_ext(file))
  pick(kind, c("pdf", "png"), "file type")
  if (!dir.exists(dirname(file))) stop("There is no folder called ", dirname(file), ".", call. = FALSE)
  engine <- find_typst()

  work <- tempfile("riff")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE))
  file.copy(system.file("report.typ", package = "riff", mustWork = TRUE), work)
  file.copy(system.file("mark.svg", package = "riff", mustWork = TRUE), work)
  shown <- 0
  for (i in seq_along(report$blocks)) {
    if (report$blocks[[i]]$kind != "exhibit") next
    shown <- shown + 1
    name <- paste0("exhibit", shown, ".svg")
    writeLines(report$blocks[[i]]$svg, file.path(work, name), useBytes = TRUE)
    report$blocks[[i]]$svg <- name
    report$blocks[[i]]$count <- shown
  }
  data <- c(unclass(report)[c("about", "cover", "blocks")], list(color = as.list(palettes[[report$color]])))
  data <- rapply(data, curly, classes = "character", how = "replace")
  jsonlite::write_json(data, file.path(work, "report.json"), auto_unbox = TRUE, null = "null", digits = NA)

  out <- file.path(work, if (kind == "pdf") "out.pdf" else "page-{0p}.png")
  args <- c(engine[-1], "compile", "--ignore-system-fonts", "--font-path", shQuote(system.file("fonts", package = "riff")),
            if (kind == "png") c("--ppi", "200"), shQuote(file.path(work, "report.typ")), shQuote(out))
  said <- suppressWarnings(system2(engine[1], args, stdout = TRUE, stderr = TRUE))
  made <- list.files(work, if (kind == "pdf") "^out\\.pdf$" else "^page-.*\\.png$", full.names = TRUE)
  if (!is.null(attr(said, "status")) || !length(made)) stop("The PDF could not be made:\n", paste(said, collapse = "\n"), call. = FALSE)
  saved <- if (kind == "pdf") file else paste0(tools::file_path_sans_ext(file), sub("^page", "", basename(made)))
  if (!all(file.copy(made, saved, overwrite = TRUE))) stop("Could not write ", file, ". Is it open somewhere?", call. = FALSE)
  invisible(saved)
}

#' @export
print.riff <- function(x, ...) {
  kinds <- vapply(x$blocks, function(b) b$kind, "")
  cat("Riff report: ", x$about$title, "\n", sum(kinds == "chapter"), " chapters, ", sum(kinds == "exhibit"),
      " exhibits. Save it with save_report().\n", sep = "")
  invisible(x)
}

add <- function(report, block) {
  check_report(report)
  report$blocks[[length(report$blocks) + 1]] <- block
  report
}

check_report <- function(report) if (!inherits(report, "riff")) stop("Start with riff(\"Your title\").", call. = FALSE)

one_text <- function(x, arg) {
  if (!is.character(x) || length(x) != 1 || is.na(x) || !nzchar(x)) stop("`", arg, "` must be some text.", call. = FALSE)
}

paragraphs <- function(text) {
  parts <- trimws(unlist(strsplit(text, "\n[ \t]*\n")))
  lapply(parts[nzchar(parts)], function(p) styled(gsub("\\s+", " ", p)))
}

# "a **b**" -> pieces with their style. Everything else stays plain text, so
# characters like # and $ are safe.
styled <- function(text) {
  pieces <- regmatches(text, gregexpr("\\*\\*[^*]+\\*\\*|\\*[^*]+\\*|[^*]+|\\*", text))[[1]]
  lapply(pieces, function(p) {
    if (grepl("^\\*\\*.+\\*\\*$", p)) return(list(text = gsub("^\\*\\*|\\*\\*$", "", p), style = "bold"))
    if (grepl("^\\*[^*]+\\*$", p)) return(list(text = gsub("^\\*|\\*$", "", p), style = "italic"))
    list(text = p, style = "plain")
  })
}

# Straight quotes to typographer's quotes
curly <- function(x) {
  x <- gsub("(^|[[:space:](\\[])\"", "\\1\u201c", x)
  x <- gsub("\"", "\u201d", x)
  x <- gsub("(^|[[:space:](\\[])'", "\\1\u2018", x)
  gsub("'", "\u2019", x)
}

`%||%` <- function(a, b) if (is.null(a) || is.na(a)) b else a

# Typst makes the PDF. RStudio, Positron and Quarto all bring a copy.
find_typst <- function() {
  own <- Sys.getenv("RIFF_TYPST", Sys.which("typst"))
  if (nzchar(own)) return(unname(own))
  if (nzchar(Sys.which("quarto"))) return(c(unname(Sys.which("quarto")), "typst"))
  arch <- if (grepl("arm|aarch", R.version$arch)) "aarch64" else "x86_64"
  homes <- c("/Applications/RStudio.app/Contents/Resources/app/quarto", "/Applications/Positron.app/Contents/Resources/app/quarto",
             "/Applications/quarto", "/usr/lib/rstudio/resources/app/bin/quarto", "/usr/lib/rstudio-server/bin/quarto",
             file.path(Sys.getenv("PROGRAMFILES"), "RStudio/resources/app/bin/quarto"))
  spots <- c(file.path(homes, "bin/tools", arch, "typst"), file.path(homes, "bin/tools/typst"))
  spots <- c(spots, paste0(spots, ".exe"))
  found <- spots[file.exists(spots)]
  if (length(found)) return(found[1])
  stop("Riff needs Typst to make the PDF. Install RStudio or Quarto, or get it from https://typst.app.", call. = FALSE)
}
