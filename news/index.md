# Changelog

## desplot 1.12 ()

- The `num`, `col`, `text`, `out1`, `out2` and `dq` arguments of
  [`desplot()`](http://kwstat.github.io/desplot/reference/desplot.md)
  and
  [`ggdesplot()`](http://kwstat.github.io/desplot/reference/desplot.md)
  now accept expressions evaluated in the data
  (e.g. `col = as.factor(rep)`), quoted strings, and variables holding a
  column name, in addition to bare names. They also work when forwarded
  from a wrapper function with `{{ }}`. The `*.string` arguments
  continue to work as before. (Claude Opus)

- [`desplot()`](http://kwstat.github.io/desplot/reference/desplot.md)
  now converts numeric conditioning variables to factors, so strip
  labels show the values (as in
  [`ggdesplot()`](http://kwstat.github.io/desplot/reference/desplot.md))
  instead of the variable name with a lattice shingle bar;
  e.g. `desplot(dat, yield ~ col*row | year*loc)` converts `year` and
  `loc` to factors before plotting.

- Conditioning terms in the formula of
  [`desplot()`](http://kwstat.github.io/desplot/reference/desplot.md)
  and
  [`ggdesplot()`](http://kwstat.github.io/desplot/reference/desplot.md)
  may now be expressions, e.g. `yield ~ col*row | paste(year, loc)`.
  (Claude Opus)

- Fix bug with missing (x,y) cells.

## desplot 1.11 (2026-08-10)

CRAN release: 2026-08-21

- `ticks` now accepts `"all"` (a break at every integer coordinate) or a
  `list(x=, y=)` for explicit per-axis breaks, in both
  [`desplot()`](http://kwstat.github.io/desplot/reference/desplot.md)
  and
  [`ggdesplot()`](http://kwstat.github.io/desplot/reference/desplot.md).
  `TRUE`/`FALSE` behave as before. (P.Schmidt)

- New argument `panel.border` (default `TRUE`) toggles the panel border
  and axis lines, in both
  [`desplot()`](http://kwstat.github.io/desplot/reference/desplot.md)
  and
  [`ggdesplot()`](http://kwstat.github.io/desplot/reference/desplot.md).
  Set `FALSE` for a cleaner field map. (P.Schmidt)

- [`ggdesplot()`](http://kwstat.github.io/desplot/reference/desplot.md)
  now leaves cells with a missing value empty, as
  [`desplot()`](http://kwstat.github.io/desplot/reference/desplot.md)
  does. Previously they were filled with the ggplot2 default grey, which
  lies inside the range of the default red-gray-blue scale and so looked
  like a mid-range value. (P.Schmidt)

- [`ggdesplot()`](http://kwstat.github.io/desplot/reference/desplot.md)
  no longer draws a spurious `no_color` legend when `text` or `num` is
  used without `col`. (P.Schmidt)

- [`ggdesplot()`](http://kwstat.github.io/desplot/reference/desplot.md)
  now facets on every conditioning variable in a formula such as
  `yield ~ col*row | site + rep`. Previously only the first was used and
  the others were silently dropped, overplotting cells. (P.Schmidt)

- [`ggdesplot()`](http://kwstat.github.io/desplot/reference/desplot.md)
  named `col.regions` and `col.text` now fall back to positional
  matching (as the warning states) when some factor levels are unnamed,
  instead of leaving cells uncolored. (P.Schmidt)

- [`ggdesplot()`](http://kwstat.github.io/desplot/reference/desplot.md)
  now positions `num`/`text` labels correctly when the formula has no
  left-hand side (no fill variable, e.g. `~ col*row | block`).
  Previously the labels on the outer cells were clipped at the panel
  border because, without a filled tile, the half-cell extent was never
  established. (P.Schmidt)

- Switch to MIT license.

- Documentation pages now created via Github Actions.

- Fix the checking for multiple cell values when there are 2 panel
  factors.

- New support for `aspect` with
  [`ggdesplot()`](http://kwstat.github.io/desplot/reference/desplot.md).
  (P.Schmidt)

- New support for named colors (P.Schmidt).

- Deprecated syntax `desplot(formula,data)`. Use
  `desplot(data, formula)` instead.

## desplot 1.10 (2023-03-01)

CRAN release: 2023-03-09

- One-row panels no longer have whitespace. Issue
  [\#9](https://github.com/kwstat/desplot/issues/9).

- Replace `aes_string(x=x.string)` with `aes(x=.data[[x.string]])` etc.

## desplot 1.9 (2021-10-30)

CRAN release: 2021-10-29

- Tweaks to `ggdesplot` output.

- Remove LazyData from DESCRIPTION.

## desplot 1.8 (2020-10-21)

CRAN release: 2020-10-21

- Bug fix for `dq` with multiple panels.

- Use `inherits` to check class
  [\#4](https://github.com/kwstat/desplot/issues/4).

## desplot 1.7 (2020-07-20)

CRAN release: 2020-07-20

- Please use `desplot(data,formula)` instead of `desplot(formula,data)`.

## desplot 1.6 (2019-09-13)

CRAN release: 2019-09-13

- New argument `dq` for showing data quality on heatmaps.

## desplot 1.5 (2019-04-04)

CRAN release: 2019-04-03

- Beta version of
  [`ggdesplot()`](http://kwstat.github.io/desplot/reference/desplot.md)
  to create `ggplot2` graphics.

- New argument `subset` to subset data before analysis.

## desplot 1.3 (2017-10-13)

CRAN release: 2017-10-13

- Bug fix.

## desplot 1.2 (2017-07-13)

CRAN release: 2017-07-13

- Now using `testthat` and `covr` packages.

## desplot 1.1 (2016-12-18)

CRAN release: 2016-12-18

- New function argument `midpoint="median"` uses the median to determine
  the midpoint for the ribbon. Previously, the midpoint was halfway
  between the minimum and maximum data values.

## desplot 1.0 (2015-12-14)

CRAN release: 2015-12-14

- The `desplot` package has been split off from the `agridat` package.

## desplot 0.0 (2008)

- Original creation of function.
