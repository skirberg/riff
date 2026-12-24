<picture>
  <source media="(prefers-color-scheme: dark)" srcset="brand/riff-dark.svg">
  <img src="brand/riff.svg" alt="Riff" height="72">
</picture>

**Your data, as a report people want to read.** Say what you found, add your charts, and get a designed PDF.

![Six pages from a report made with Riff](brand/pages.png)

This is a real one: [Finders keepers](examples/finders-keepers.pdf), 8 pages on who finds treasure in England, Wales and Northern Ireland. It came from [one R script](examples/finders-keepers.R).

## Make one

```r
# install.packages("pak")
pak::pak("skirberg/riff")
```

```r
library(riff)

rain <- data.frame(city = names(precip), inches = precip)
rain <- rain[rain$city %in% c("Mobile", "Miami", "Atlanta", "New York", "Seattle Tacoma", "Denver", "Phoenix"), ]

riff("Mobile is the wettest city", author = "Your name", cover = sort(precip)[1:70 %% 3 == 1]) |>
  chapter("Seattle isn't even close", "Seattle gets **38.8 inches** a year. Mobile gets **67**.") |>
  exhibit(chart_bars(rain, "city", "inches", loud = c("Mobile", "Seattle Tacoma")),
          title = "Mobile gets almost ten times as much as Phoenix",
          unit = "Average inches a year, 7 of the 70 cities in this data",
          source = "Statistical Abstract of the United States, 1975") |>
  save_report("rain.pdf")
```

You need RStudio, Positron or Quarto on your computer. They come with [Typst](https://typst.app), which makes the PDF. There's no LaTeX to install.

## What goes in a report

| | |
|---|---|
| `riff()` | The cover. Give it numbers and it draws them. |
| `glance()` | Up to six big numbers on one page |
| `chapter()` | A new part, titled with what you found |
| `say()` | Your words |
| `shout()` | One line worth remembering |
| `exhibit()` | A numbered chart, with its unit, note and source |
| `sources()` | Where the data came from, in small print |

## Charts

| | |
|---|---|
| `chart_bars()` | Who's on top |
| `chart_columns()` | What happened over time |
| `chart_lines()` | Who pulled ahead |
| `chart_change()` | What moved between two points |
| `chart_grid()` | Every number, with the best in each row marked |
| `chart_dots()` | One dot for every single thing |

Any other ggplot works too. Add `theme_riff()` so it matches.

The charts keep you honest. Bars start at zero, lines break where data is missing, and a chart stops with a plain message when it would draw something wrong.

## Colors and sizes

![The same cover in gold, coral, mint, sky and lilac](brand/colors.png)

Pick one with `color`. Paper is US Letter, or `paper = "a4"`.

To post it, save it as pictures. You get one for each page:

```r
save_report(report, "post.png")
```

## Need data?

`tuesday()` downloads this week's [TidyTuesday](https://github.com/rfordatascience/tidytuesday) dataset. There's a new one every week.

## Credits

Made by [Sami Kirberg](https://github.com/skirberg). The code is [MIT](LICENSE.md). The type is [Schibsted Grotesk](https://github.com/schibsted/schibsted-grotesk) and [Newsreader](https://github.com/productiontype/Newsreader), both under the Open Font License.
