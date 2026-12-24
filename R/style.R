# Each report wears one color. `paint` fills the cover, `ink` is for words and
# the one thing that matters, and `quiet` is for everything around it.
palettes <- list(
  gold  = c(paint = "#FFBA1F", ink = "#1D1233", quiet = "#FFDC8F"),
  coral = c(paint = "#FF7257", ink = "#2B0B14", quiet = "#FFC1B3"),
  mint  = c(paint = "#4FD6A0", ink = "#06281F", quiet = "#AEEBD1"),
  sky   = c(paint = "#79C3FF", ink = "#0A1B3D", quiet = "#C2E3FF"),
  lilac = c(paint = "#BBA4FF", ink = "#1F0F47", quiet = "#DDD2FF")
)

now <- new.env(parent = emptyenv())
now$color <- "gold"
paint <- function(role) palettes[[now$color]][[role]]
soft <- function(share = 0.62) grDevices::colorRampPalette(c("#FFFFFF", paint("ink")))(101)[round(share * 100) + 1]

#' Pick the color for charts
#'
#' [riff()] does this for you. Use it when you draw a chart on its own.
#'
#' @param color `"gold"`, `"coral"`, `"mint"`, `"sky"` or `"lilac"`.
#' @return The color name, invisibly.
#' @export
#' @examples
#' use_color("sky")
#' use_color("gold")
use_color <- function(color) {
  now$color <- pick(color, names(palettes), "color")
  invisible(color)
}

#' Make any ggplot match the report
#'
#' @param grid Which grid lines to draw: `"y"`, `"x"` or `"none"`.
#' @return A ggplot theme.
#' @export
#' @examples
#' p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point() + theme_riff()
theme_riff <- function(grid = "y") {
  use_fonts()
  line <- ggplot2::element_line(color = soft(0.14), linewidth = 0.3)
  none <- ggplot2::element_blank()
  ggplot2::theme_minimal(base_family = "Riff Sans", base_size = 9) +
    ggplot2::theme(
      text = ggplot2::element_text(color = paint("ink")),
      axis.text = ggplot2::element_text(color = soft(), size = 8),
      axis.text.x = ggplot2::element_text(margin = ggplot2::margin(t = 5)),
      axis.title = ggplot2::element_text(color = soft(), size = 8),
      panel.grid = none,
      panel.grid.major.y = if (grid == "y") line else none,
      panel.grid.major.x = if (grid == "x") line else none,
      legend.position = "top", legend.justification = "left",
      plot.title.position = "plot", plot.margin = ggplot2::margin(2, 2, 2, 0)
    )
}

use_fonts <- function() {
  have <- systemfonts::registry_fonts()$family
  file <- function(name) system.file("fonts", name, package = "riff", mustWork = TRUE)
  if (!"Riff Sans" %in% have) try(systemfonts::register_font("Riff Sans", file("RiffSans-Regular.ttf"), file("RiffSans-Bold.ttf")), silent = TRUE)
}
