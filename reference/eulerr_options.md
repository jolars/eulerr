# Get or set global graphical parameters for eulerr

This function provides a means to set default parameters for functions
in eulerr. Query `eulerr_options()` (without any argument) to see all
the available options and read more about the plot-related ones in
[`grid::gpar()`](https://rdrr.io/r/grid/gpar.html) and
[`graphics::par()`](https://rdrr.io/r/graphics/par.html).

## Usage

``` r
eulerr_options(...)
```

## Arguments

- ...:

  objects to update the global graphical parameters for eulerr with.

## Value

This function gets or sets updates in the global environment that are
used in
[`plot.euler()`](https://jolars.github.io/eulerr/reference/plot.euler.md).

## Details

Currently, the following items will be considered:

- pointsize:

  size in pts to be used as basis for fontsizes and some margin sizes in
  the resulting plot

- fills:

  a list of items `fill` and `alpha`

- patterns:

  a list of items `type`, `angle`, `col`, `lwd`, and `alpha`

- edges:

  a list of items `col`, `alpha`, `lex`, `lwd`, and `lty`

- labels:

  a list of items `rot`, `col`, `alpha`, `fontsize`, `cex`,
  `fontfamily`, `fontface`, `lineheight`, and `font`

- quantities:

  a list of items `type`, `template`, `format`, `total`, `rot`, `col`,
  `alpha`, `fontsize`, `cex`, `fontfamily`, `lineheight`, and `font`

- annotations:

  a list of items `rot`, `col`, `alpha`, `fontsize`, `cex`,
  `fontfamily`, `lineheight`, `font`, and `labels` (a named character
  vector keyed by subset name). Used to add a third stacked text element
  per region below the quantity.

- glyphs:

  defaults for dot and member-label glyph placement and styling,
  including `mode`, `arrangement`, `obstacle_policy`,
  `target_aspect_ratio`, `gap`, `boundary_gap`, `seed`, `radius`,
  `scale`, `min_scale`, `max_attempts`, `max_items`, and graphical
  parameters. Leave `arrangement` and `gap` unset to use the defaults
  for the selected glyph mode. For dots, `fill`, `col`, and `lwd` are
  derived from the region and its outlines when unset.

- strips:

  `col`, `alpha`, `fontsize`, `cex`, `fontfamily`, `lineheight`, and
  `font`

- legend:

  arguments to
  [`grid::legendGrob()`](https://rdrr.io/r/grid/legendGrob.html) as well
  as `col`, `alpha`, `fontsize`, `cex`, `symbol_size` (symbol size
  multiplier, independent of text size; defaults to `cex` if `NULL`),
  `fontfamily`, `lineheight`, and `font`

- main:

  arguments to
  [`grid::textGrob()`](https://rdrr.io/r/grid/grid.text.html)

- complement:

  a list of styling defaults for the container box and its complement
  label drawn when
  [`euler()`](https://jolars.github.io/eulerr/reference/euler.md) is
  called with `complement =`. Items: `fill`, `alpha`, `col`, `lty`,
  `lwd`, `lex`, `fontsize`, `cex`, `font`, `fontfamily`, `lineheight`.
  The default `lty = 2` draws the container with a dashed outline.

- padding:

  a [`grid::unit()`](https://rdrr.io/r/grid/unit.html) giving the
  padding between various elements in plots from
  [`plot.euler()`](https://jolars.github.io/eulerr/reference/plot.euler.md),
  which you can change if you, for instance, want to increase spacing
  between labels, quantities, and percentages.

- margin:

  a [`grid::unit()`](https://rdrr.io/r/grid/unit.html) giving the fixed
  margin reserved around the diagram inside the plot canvas. Increase it
  if shape outlines or exterior labels are clipped at the plot edge, or
  decrease it to give the diagram more room. A fixed (rather than
  relative) unit is recommended so that the margin keeps pace with
  stroke width and label text, which are themselves fixed sizes.

- composition:

  a list controlling how `eulergram` objects are arranged when composed
  via `|` or `/`. Contains a single `spacing` item (a
  [`grid::unit()`](https://rdrr.io/r/grid/unit.html)) that sets the gap
  between adjacent plots.

## See also

[`plot.euler()`](https://jolars.github.io/eulerr/reference/plot.euler.md),
[`grid::gpar()`](https://rdrr.io/r/grid/gpar.html),
[`graphics::par()`](https://rdrr.io/r/graphics/par.html)

## Examples

``` r
eulerr_options(edges = list(col = "blue"), fontsize = 10)
eulerr_options(n_threads = 2)
```
