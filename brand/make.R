# Draws the README pictures. Run after examples/finders-keepers.R.
library(riff)

board <- function(files, out, across, width, gap) {
  work <- tempfile("board")
  dir.create(work)
  file.copy(files, file.path(work, paste0(seq_along(files), ".png")))
  writeLines(sprintf('#set page(width: auto, height: auto, margin: %dpt, fill: rgb("#ECEAF1"))
#grid(columns: %d, gutter: %dpt, ..range(1, %d).map(i => image(str(i) + ".png", width: %dpt)))',
                     gap, across, gap, length(files) + 1, width), file.path(work, "board.typ"))
  typst <- riff:::find_typst()
  system2(typst[1], c(typst[-1], "compile", "--ppi", "72", shQuote(file.path(work, "board.typ")), shQuote(out)))
}

board(sprintf("examples/pages/finders-keepers-%d.png", c(1, 2, 3, 5, 6, 7)), "brand/pages.png", 3, 640, 36)

folder <- tempfile("covers")
dir.create(folder)
numbers <- list(gold = c(3, 5, 4, 7, 9, 8, 12), coral = c(12, 9, 10, 7, 6, 4, 5), mint = c(2, 3, 5, 8, 13, 21, 34),
                sky = c(8, 3, 9, 4, 10, 5, 11), lilac = c(1, 1, 2, 9, 3, 2, 6))
covers <- vapply(names(numbers), function(color) {
  save_report(riff(tools::toTitleCase(color), color = color, date = NULL, cover = numbers[[color]]), file.path(folder, paste0(color, ".png")))
}, "")
board(covers, "brand/colors.png", 5, 380, 24)
