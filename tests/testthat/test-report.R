shops <- data.frame(shop = c("North", "South", "East"), sold = c(100, 50, 25))
has_typst <- function() !inherits(try(find_typst(), silent = TRUE), "try-error")

test_that("text keeps its styles and odd characters", {
  expect_equal(styled("a **b** and *c*")[[2]], list(text = "b", style = "bold"))
  expect_equal(styled("a **b** and *c*")[[4]], list(text = "c", style = "italic"))
  expect_equal(styled("5 * 3 costs $4 #yes @me <tag>")[[1]]$text, "5 ")
  expect_equal(paste(vapply(styled("5 * 3 costs $4 #yes"), `[[`, "", "text"), collapse = ""), "5 * 3 costs $4 #yes")
  expect_length(paragraphs("one\n\ntwo"), 2)
})

test_that("mistakes get a plain answer", {
  expect_error(riff(""), "must be some text")
  expect_error(riff("a", color = "beige"), "must be one of")
  expect_error(riff("a", cover = c(-1, 2)), "negative")
  expect_error(riff("a", cover = 1:61), "up to 60")
  expect_error(say("not a report", "x"), "Start with riff")
  expect_error(exhibit(riff("a"), "chart", "b"), "must be a ggplot")
  expect_error(glance(riff("a"), c("no names")), "needs names")
  expect_error(save_report(riff("a"), "a.docx"), "must be one of")
  expect_error(save_report(riff("a"), "no/such/folder/a.pdf"), "no folder")
})

test_that("a report saves as a PDF and as pages, in every color", {
  skip_if_not(has_typst(), "Typst is not installed")
  folder <- tempfile("a folder with spaces"); dir.create(folder)
  for (color in names(palettes)) {
    report <- riff("Sales are #1 at $5 & <up>", "Sub_title *here*", cover = c(a = 1, b = NA, c = 3), color = color, author = "O\"Neil @home") |>
      glance(c("42%" = "of shops")) |> chapter("North [leads]", "It **won** by $50.") |>
      exhibit(chart_bars(shops, "shop", "sold"), "North sold most", unit = "Units", source = "Made up", note = "# test") |>
      shout("Go north.") |> sources("Made up.")
    file <- save_report(report, file.path(folder, paste0(color, ".pdf")))
    expect_equal(rawToChar(readBin(file, "raw", 4)), "%PDF")
  }
  expect_length(save_report(report, file.path(folder, "page.png")), 3)
  expect_true(file.exists(save_report(riff("Only a cover", paper = "a4"), file.path(folder, "cover.pdf"))))
})

test_that("quotes curl the right way", {
  expect_equal(curly("\"It's\" the '90s"), "\u201cIt\u2019s\u201d the \u201890s")
})
