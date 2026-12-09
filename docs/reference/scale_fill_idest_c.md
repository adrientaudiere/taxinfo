# IdEst continuous fill scales for ggplot2 [![lifecycle-experimental](https://img.shields.io/badge/lifecycle-experimental-orange)](https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle)

IdEst continuous fill scales for ggplot2
[![lifecycle-experimental](https://img.shields.io/badge/lifecycle-experimental-orange)](https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle)

## Usage

``` r
scale_fill_idest_c(palette_name = "all_color_idest", direction = 1, ...)
```

## Arguments

- palette_name:

  The name of the palette to use. The available palette are
  c("all_color_idest", "ligth_color_idest", "dark_color_idest",
  "Picabia", "Picasso", "Levine2", "Rattner", "Sidhu", "Hokusai2",
  "Hokusai3"). See
  [idest_pal](https://adrientaudiere.github.io/taxinfo/reference/idest_pal.md)
  for more details.

- direction:

  Direction of the palette. 1 for standard, -1 for reversed.

- ...:

  Additional arguments passed to
  [`ggplot2::scale_fill_gradientn()`](https://ggplot2.tidyverse.org/reference/scale_gradient.html).

## Value

A ggplot2 scale object.

## Author

Adrien Taudiere

## Examples

``` r
library(ggplot2)
ggplot(faithfuld, aes(waiting, eruptions, fill = density)) +
  geom_tile() +
  scale_fill_idest_c("Picasso")
#> Warning: `scale_fill_idest_c()` was deprecated in taxinfo 0.2.0.
#> ℹ Please use `ggplotpq::scale_fill_idest_c()` instead.
```
