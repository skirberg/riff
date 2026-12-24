# Riff

An R package that turns findings and charts into a designed PDF report.

- After changing code: `Rscript -e 'roxygen2::roxygenise()'`, then `R CMD INSTALL .`
- Full check: `Rscript -e 'rcmdcheck::rcmdcheck(args = "--no-manual")'`
- Pictures: `Rscript examples/finders-keepers.R` (needs the internet), then `Rscript brand/make.R`. Look at every page after a visual change.
- `R/report.R` builds the report and calls Typst. `inst/report.typ` is the page design. `R/charts.R` draws the charts.

## Rules

- One idea everywhere: bars that start at the left edge of the page. The last F in the logo is a two-bar chart.
- One thing stands out in each chart, in ink. The rest is quiet.
- Titles say what was found, and the data must back them up.
- Never draw data that isn't there. Tests hold this.
