label_size <- 8 / ggplot2::.pt

say_at <- function(x, y, label, bold = TRUE, color = paint("ink"), ...) {
  ggplot2::annotate("text", x = x, y = y, label = label, family = "Riff Sans", fontface = if (bold) "bold" else "plain",
                    size = label_size, color = color, ...)
}

#' Rank things
#'
#' @param data A data frame with one row per name.
#' @param name Column with what each thing is called.
#' @param value Column with its number.
#' @param loud Names to make stand out. The default is the largest.
#' @param top How many to show, largest first.
#' @param unit Text after each number, such as `"%"`.
#' @return A ggplot.
#' @export
#' @examples
#' cars <- data.frame(model = rownames(mtcars), mpg = mtcars$mpg)
#' p <- chart_bars(cars, "model", "mpg", top = 8)
chart_bars <- function(data, name, value, loud = NULL, top = 12, unit = "") {
  check_column(data, name, "name"); check_column(data, value, "value", number = TRUE)
  rows <- data.frame(name = as.character(data[[name]]), value = data[[value]])
  rows <- rows[!is.na(rows$name) & is.finite(rows$value), ]
  check_once(rows$name, name)
  if (!nrow(rows)) stop("No rows to draw.", call. = FALSE)
  if (any(rows$value < 0)) stop("Bars start at zero, and \"", value, "\" has negative numbers.", call. = FALSE)
  rows <- utils::head(rows[order(-rows$value), ], top)
  if (is.null(loud)) loud <- rows$name[1]
  check_loud(loud, rows$name)
  rows$name <- factor(rows$name, rev(rows$name))
  ggplot2::ggplot(rows, ggplot2::aes(x = .data$value, y = .data$name)) +
    ggplot2::geom_col(ggplot2::aes(fill = .data$name %in% loud), width = 0.72, show.legend = FALSE) +
    ggplot2::geom_text(ggplot2::aes(label = paste0(short(.data$value), unit)), hjust = 0, nudge_x = max(rows$value) * 0.008,
                       family = "Riff Sans", fontface = "bold", size = label_size, color = paint("ink")) +
    ggplot2::scale_fill_manual(values = c("FALSE" = paint("quiet"), "TRUE" = paint("ink"))) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(c(0, 0.08))) +
    ggplot2::labs(x = NULL, y = NULL) +
    theme_riff("none") +
    ggplot2::theme(axis.text.x = ggplot2::element_blank(),
                   axis.text.y = ggplot2::element_text(color = paint("ink"), size = 9, hjust = 0, margin = ggplot2::margin(r = 9)))
}

#' Show a number over time
#'
#' Skipped periods stay empty and are marked "No data".
#'
#' @inheritParams chart_bars
#' @param x Number or date column for time.
#' @param loud Times to make stand out. The default is the latest.
#' @param label Times to print the number above. The default is the first, the last and `loud`.
#' @return A ggplot.
#' @export
#' @examples
#' eggs <- data.frame(year = 2018:2024, price = c(1.7, 1.4, 1.5, 1.7, 2.9, 2.8, 3.2))
#' p <- chart_columns(eggs, "year", "price")
chart_columns <- function(data, x, value, loud = NULL, label = NULL) {
  check_column(data, x, "x", number = !inherits(data[[x]], "Date")); check_column(data, value, "value", number = TRUE)
  rows <- data.frame(x = data[[x]], value = data[[value]])
  rows <- rows[!is.na(rows$x) & is.finite(rows$value), ]
  check_once(rows$x, x)
  if (nrow(rows) < 2) stop("A chart over time needs at least two rows.", call. = FALSE)
  if (any(rows$value < 0)) stop("Columns start at zero, and \"", value, "\" has negative numbers.", call. = FALSE)
  rows <- rows[order(rows$x), ]
  if (is.null(loud)) loud <- utils::tail(rows$x, 1)
  check_loud(loud, rows$x)
  if (is.null(label)) label <- unique(c(rows$x[1], utils::tail(rows$x, 1), loud))
  step <- min(diff(as.numeric(rows$x)))
  told <- rows[rows$x %in% label, ]
  chart <- ggplot2::ggplot(rows, ggplot2::aes(x = .data$x, y = .data$value)) +
    ggplot2::geom_col(ggplot2::aes(fill = .data$x %in% loud), width = step * 0.78, show.legend = FALSE) +
    ggplot2::geom_text(ggplot2::aes(label = short(.data$value)), data = told, vjust = -0.6, family = "Riff Sans",
                       fontface = "bold", size = label_size, color = paint("ink")) +
    ggplot2::scale_fill_manual(values = c("FALSE" = paint("quiet"), "TRUE" = paint("ink"))) +
    ggplot2::scale_y_continuous(labels = short, expand = ggplot2::expansion(c(0, 0.09))) +
    ggplot2::labs(x = NULL, y = NULL) +
    theme_riff()
  chart <- mark_gaps(chart, rows$x, max(rows$value))
  if (is.numeric(rows$x)) {
    chart <- chart + ggplot2::scale_x_continuous(breaks = tidy_breaks(rows$x), labels = as.character, expand = ggplot2::expansion(0.01))
  }
  chart
}

#' Compare paths over time
#'
#' The groups in `loud` are labeled. The rest sit behind them.
#'
#' @inheritParams chart_columns
#' @param group Column that says which line a row belongs to.
#' @param loud One or two groups to make stand out.
#' @return A ggplot.
#' @export
#' @examples
#' p <- chart_lines(as.data.frame(Orange), "age", "circumference", "Tree", loud = c("4", "3"))
chart_lines <- function(data, x, value, group, loud) {
  check_column(data, x, "x", number = !inherits(data[[x]], "Date")); check_column(data, value, "value", number = TRUE)
  check_column(data, group, "group")
  if (length(loud) > 2) stop("Pick one or two groups for `loud`.", call. = FALSE)
  rows <- data.frame(x = data[[x]], value = data[[value]], group = as.character(data[[group]]))
  rows <- rows[!is.na(rows$x) & !is.na(rows$group) & is.finite(rows$value), ]
  check_loud(loud, rows$group)
  if (anyDuplicated(rows[c("x", "group")])) stop("Some groups have two rows for the same \"", x, "\".", call. = FALSE)
  rows <- rows[order(rows$group, rows$x), ]
  # Break each line where a period is missing, so it never draws data that isn't there
  step <- min(diff(sort(unique(as.numeric(rows$x)))))
  rows$piece <- cumsum(c(TRUE, diff(as.numeric(rows$x)) > step * 1.5 | diff(as.integer(factor(rows$group))) != 0))
  back <- rows[!rows$group %in% loud, ]
  front <- rows[rows$group %in% loud, ]
  front$group <- factor(front$group, loud)
  ends <- do.call(rbind, lapply(split(front, front$group), utils::tail, 1))
  color <- stats::setNames(c(paint("ink"), paint("paint"))[seq_along(loud)], loud)
  wide <- diff(range(as.numeric(rows$x)))
  chart <- ggplot2::ggplot(rows, ggplot2::aes(x = .data$x, y = .data$value, group = .data$piece)) +
    ggplot2::geom_line(data = back, color = soft(0.17), linewidth = 0.4) +
    ggplot2::geom_line(ggplot2::aes(color = .data$group), data = front[order(-as.integer(front$group)), ], linewidth = 1.3,
                       lineend = "round", linejoin = "round", show.legend = FALSE) +
    ggplot2::geom_point(ggplot2::aes(color = .data$group), data = ends, size = 2.4, show.legend = FALSE) +
    ggplot2::geom_text(ggplot2::aes(label = paste(.data$group, short(.data$value))), data = ends, hjust = 0, nudge_x = wide * 0.015,
                       family = "Riff Sans", fontface = "bold", size = label_size, color = paint("ink")) +
    ggplot2::scale_color_manual(values = color) +
    ggplot2::scale_y_continuous(labels = short, limits = c(min(0, rows$value), NA), expand = ggplot2::expansion(c(0, 0.05))) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(x = NULL, y = NULL) +
    theme_riff() +
    ggplot2::theme(plot.margin = ggplot2::margin(4, 14 + 5 * max(nchar(paste(ends$group, short(ends$value)))), 2, 0))
  chart <- mark_gaps(chart, sort(unique(rows$x)), max(rows$value))
  if (is.numeric(rows$x)) {
    chart <- chart + ggplot2::scale_x_continuous(breaks = tidy_breaks(rows$x), labels = as.character, expand = ggplot2::expansion(0.005))
  }
  chart
}

#' Show what moved between two points
#'
#' @inheritParams chart_bars
#' @param from,to Columns with the earlier and later numbers.
#' @param when Two labels for them, such as `c("2014", "2024")`.
#' @param loud Names to make stand out. The default is the biggest change.
#' @return A ggplot.
#' @export
#' @examples
#' stores <- data.frame(shop = c("North", "South"), before = c(20, 35), after = c(44, 31))
#' p <- chart_change(stores, "shop", "before", "after", when = c("2023", "2024"))
chart_change <- function(data, name, from, to, when = c(from, to), loud = NULL) {
  check_column(data, name, "name"); check_column(data, from, "from", number = TRUE); check_column(data, to, "to", number = TRUE)
  rows <- data.frame(name = as.character(data[[name]]), a = data[[from]], b = data[[to]])
  rows <- rows[!is.na(rows$name) & is.finite(rows$a) & is.finite(rows$b), ]
  check_once(rows$name, name)
  if (!nrow(rows)) stop("No rows to draw.", call. = FALSE)
  rows <- rows[order(rows$b - rows$a), ]
  if (is.null(loud)) loud <- rows$name[which.max(abs(rows$b - rows$a))]
  check_loud(loud, rows$name)
  rows$loud <- rows$name %in% loud
  rows$name <- factor(rows$name, rows$name)
  first <- rows[nrow(rows), ]
  pad <- max(rows$a, rows$b) * 0.018
  side <- function(up) if (up) 0 else 1
  ggplot2::ggplot(rows, ggplot2::aes(y = .data$name)) +
    ggplot2::geom_segment(ggplot2::aes(x = .data$a, xend = .data$b, yend = .data$name, color = .data$loud), linewidth = 2.6, show.legend = FALSE) +
    ggplot2::geom_point(ggplot2::aes(x = .data$a), shape = 21, fill = "white", color = paint("ink"), size = 2.3, stroke = 0.7) +
    ggplot2::geom_point(ggplot2::aes(x = .data$b), color = paint("ink"), size = 2.9) +
    ggplot2::geom_text(ggplot2::aes(x = .data$b + ifelse(.data$b >= .data$a, pad, -pad), label = short(.data$b),
                                    hjust = ifelse(.data$b >= .data$a, 0, 1)), family = "Riff Sans", fontface = "bold",
                       size = label_size, color = paint("ink")) +
    ggplot2::geom_text(ggplot2::aes(x = .data$a - ifelse(.data$b >= .data$a, pad, -pad), label = short(.data$a),
                                    hjust = ifelse(.data$b >= .data$a, 1, 0)), family = "Riff Sans", size = label_size, color = soft()) +
    say_at(first$a, nrow(rows) + 0.75, when[1], bold = FALSE, color = soft()) + say_at(first$b, nrow(rows) + 0.75, when[2]) +
    ggplot2::scale_color_manual(values = c("FALSE" = paint("quiet"), "TRUE" = paint("paint"))) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(c(0.05, 0.07))) +
    ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = c(0.5, 1.1))) +
    ggplot2::labs(x = NULL, y = NULL) +
    theme_riff("none") +
    ggplot2::theme(axis.text.x = ggplot2::element_blank(),
                   axis.text.y = ggplot2::element_text(color = paint("ink"), size = 9, hjust = 0, margin = ggplot2::margin(r = 9)))
}

#' Show every number in a grid
#'
#' @inheritParams chart_lines
#' @param name Column for the rows of the grid. They keep the order they arrive in.
#' @param loud `"highest"` or `"lowest"` in each row stands out. `"none"` turns it off.
#' @return A ggplot.
#' @export
#' @examples
#' air <- aggregate(Temp ~ Month + I(Day > 15), airquality, mean)
#' names(air) <- c("month", "half", "temp")
#' air$half <- ifelse(air$half, "Second half", "First half")
#' p <- chart_grid(air, "month", "half", "temp")
chart_grid <- function(data, x, name, value, loud = "highest") {
  pick(loud, c("highest", "lowest", "none"), "loud")
  check_column(data, x, "x"); check_column(data, name, "name"); check_column(data, value, "value", number = TRUE)
  rows <- data.frame(x = factor(data[[x]], sort(unique(data[[x]]))), name = as.character(data[[name]]), value = data[[value]])
  rows <- rows[!is.na(rows$x) & !is.na(rows$name) & is.finite(rows$value), ]
  if (anyDuplicated(rows[c("x", "name")])) stop("Some cells have more than one row.", call. = FALSE)
  rows$name <- factor(rows$name, rev(unique(rows$name)))
  best <- switch(loud, highest = max, lowest = min, none = function(v) NaN)
  rows$loud <- rows$value == stats::ave(rows$value, rows$name, FUN = best)
  rows$loud[is.na(rows$loud)] <- FALSE
  ggplot2::ggplot(rows, ggplot2::aes(.data$x, .data$name)) +
    ggplot2::geom_tile(ggplot2::aes(fill = .data$value), color = "white", linewidth = 0.9, show.legend = FALSE) +
    ggplot2::geom_tile(data = rows[rows$loud, ], fill = paint("ink"), color = "white", linewidth = 0.9) +
    ggplot2::geom_text(ggplot2::aes(label = short(.data$value)), family = "Riff Sans", fontface = "bold", size = label_size,
                       color = ifelse(rows$loud, "#FFFFFF", paint("ink"))) +
    ggplot2::scale_fill_gradientn(colors = c("#FFFFFF", paint("quiet"), paint("paint"))) +
    ggplot2::scale_x_discrete(position = "top", expand = c(0, 0)) + ggplot2::scale_y_discrete(expand = c(0, 0)) +
    ggplot2::labs(x = NULL, y = NULL) +
    theme_riff("none") +
    ggplot2::theme(axis.text.x = ggplot2::element_text(color = paint("ink")),
                   axis.text.y = ggplot2::element_text(color = paint("ink"), size = 9, hjust = 0, margin = ggplot2::margin(r = 9)))
}

#' Draw one dot for every single thing
#'
#' @inheritParams chart_bars
#' @param value Column of whole numbers. Each one becomes that many dots.
#' @return A ggplot.
#' @export
#' @examples
#' pets <- data.frame(pet = c("Dogs", "Cats"), n = c(120, 75))
#' p <- chart_dots(pets, "pet", "n")
chart_dots <- function(data, name, value, loud = NULL) {
  check_column(data, name, "name"); check_column(data, value, "value", number = TRUE)
  n <- data[[value]]; names <- as.character(data[[name]])
  check_once(names, name)
  if (anyNA(n) || any(n < 0 | n != round(n))) stop("\"", value, "\" must be whole numbers.", call. = FALSE)
  if (sum(n) > 5000) stop("That is ", short(sum(n)), " dots. chart_dots() stops at 5,000.", call. = FALSE)
  if (!sum(n)) stop("No dots to draw.", call. = FALSE)
  if (is.null(loud)) loud <- names[which.max(n)]
  check_loud(loud, names)
  across <- max(20, ceiling(sqrt(sum(n) * 2.9)))
  top <- 0; dots <- list(); marks <- list()
  for (i in which(n > 0)) {
    at <- seq_len(n[i]) - 1
    dots[[i]] <- data.frame(x = at %% across, y = top - at %/% across, loud = names[i] %in% loud)
    marks[[i]] <- data.frame(y = top, name = names[i], n = short(n[i]))
    # Leave room for the label beside a short group
    top <- top - max(ceiling(n[i] / across), across / 24) - across / 34
  }
  dots <- do.call(rbind, dots); marks <- do.call(rbind, marks)
  left <- -across * 0.36
  ggplot2::ggplot(dots, ggplot2::aes(.data$x, .data$y)) +
    ggplot2::geom_point(ggplot2::aes(color = .data$loud), size = 114 / across, show.legend = FALSE) +
    ggplot2::geom_text(ggplot2::aes(label = .data$n), data = transform(marks, x = left), hjust = 0, family = "Riff Sans",
                       fontface = "bold", size = 9.5 / ggplot2::.pt, color = paint("ink")) +
    ggplot2::geom_text(ggplot2::aes(label = .data$name), data = transform(marks, x = left * 0.74), hjust = 0, family = "Riff Sans",
                       size = 9 / ggplot2::.pt, color = paint("ink")) +
    ggplot2::scale_color_manual(values = c("FALSE" = paint("paint"), "TRUE" = paint("ink"))) +
    ggplot2::coord_equal(xlim = c(left, across - 0.5), ylim = c(min(dots$y) - 0.5, 0.5), expand = FALSE, clip = "off") +
    ggplot2::labs(x = NULL, y = NULL) +
    theme_riff("none") + ggplot2::theme(axis.text.x = ggplot2::element_blank(), axis.text.y = ggplot2::element_blank())
}

# Write "No data" where periods are missing
mark_gaps <- function(chart, x, highest) {
  gaps <- diff(as.numeric(x))
  for (i in which(gaps > min(gaps) * 1.5)) {
    chart <- chart + say_at(x[i] + gaps[i] / 2, highest * 0.03, "No data", bold = FALSE, color = soft(), vjust = 0)
  }
  chart
}

# Breaks that always include the first and last period
tidy_breaks <- function(x) {
  ends <- range(x)
  middle <- pretty(x, 6)
  middle <- middle[middle > ends[1] + diff(ends) * 0.06 & middle < ends[2] - diff(ends) * 0.06]
  c(ends[1], middle, ends[2])
}
