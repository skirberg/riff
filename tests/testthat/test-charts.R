shops <- data.frame(shop = c("North", "South", "East"), sold = c(100, 50, 25), before = c(80, 60, 25))
years <- data.frame(year = c(2001:2003, 2006:2008), n = 1:6)
drawn <- function(chart, layer = 1) ggplot2::layer_data(chart, layer)

test_that("bars and columns start at zero and match the numbers", {
  expect_equal(sort(drawn(chart_bars(shops, "shop", "sold"))$xmax), c(25, 50, 100))
  expect_true(all(drawn(chart_bars(shops, "shop", "sold"))$xmin == 0))
  expect_equal(drawn(chart_columns(years, "year", "n"))$ymax, 1:6)
  expect_true(all(drawn(chart_columns(years, "year", "n"))$ymin == 0))
})

test_that("only the loud ones get the dark color", {
  bars <- drawn(chart_bars(shops, "shop", "sold", loud = "South"))
  expect_equal(bars$xmax[bars$fill == paint("ink")], 50)
})

test_that("lines break where a period is missing", {
  both <- rbind(transform(years, who = "a"), transform(years, who = "b", n = n + 1))
  expect_length(unique(drawn(chart_lines(both, "year", "n", "who", loud = "a"), 2)$group), 2)
})

test_that("a skipped period says so", {
  labels <- unlist(lapply(seq_along(chart_columns(years, "year", "n")$layers), function(i) drawn(chart_columns(years, "year", "n"), i)$label))
  expect_equal(sum(labels == "No data"), 1)
})

test_that("every thing gets one dot", {
  expect_equal(nrow(drawn(chart_dots(data.frame(a = c("x", "y"), n = c(835, 52)), "a", "n"))), 887)
})

test_that("the grid marks the highest in each row", {
  cells <- expand.grid(year = 1:3, who = c("a", "b"))
  cells$n <- c(1, 5, 2, 9, 3, 4)
  expect_equal(drawn(chart_grid(cells, "year", "who", "n"), 2)$x |> as.numeric() |> sort(), c(1, 2))
})

test_that("change charts draw both ends", {
  ends <- drawn(chart_change(shops, "shop", "before", "sold"))
  expect_setequal(ends$x, shops$before)
  expect_setequal(ends$xend, shops$sold)
})

test_that("charts refuse data they would draw wrong", {
  expect_error(chart_bars(rbind(shops, shops), "shop", "sold"), "more than one row")
  expect_error(chart_bars(transform(shops, sold = -sold), "shop", "sold"), "negative")
  expect_error(chart_bars(shops, "store", "sold"), "No column called")
  expect_error(chart_bars(shops, "shop", "sold", loud = "West"), "not in the chart")
  expect_error(chart_dots(shops, "shop", "sold") |> identity(), NA)
  expect_error(chart_dots(transform(shops, sold = sold + 0.5), "shop", "sold"), "whole numbers")
  expect_error(chart_dots(transform(shops, sold = sold * 100), "shop", "sold"), "5,000")
})

test_that("words are readable in every color", {
  light <- function(hex) {
    v <- grDevices::col2rgb(hex)[, 1] / 255
    sum(c(0.2126, 0.7152, 0.0722) * ifelse(v <= 0.03928, v / 12.92, ((v + 0.055) / 1.055)^2.4))
  }
  contrast <- function(a, b) (max(light(a), light(b)) + 0.05) / (min(light(a), light(b)) + 0.05)
  for (color in names(palettes)) {
    use_color(color)
    for (back in c("#FFFFFF", paint("paint"), paint("quiet"))) expect_gte(contrast(paint("ink"), back), 4.5)
    expect_gte(contrast(soft(), "#FFFFFF"), 4.5)
  }
  use_color("gold")
})
