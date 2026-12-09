# Discrete y-axis scale with species names in italic

[![lifecycle-maturing](https://img.shields.io/badge/lifecycle-maturing-blue)](https://adrientaudiere.github.io/MiscMetabar/articles/Rules.html#lifecycle)

A drop-in replacement for
[`ggplot2::scale_y_discrete()`](https://ggplot2.tidyverse.org/reference/scale_discrete.html)
that automatically renders binomial species names (labels containing a
space) in italic using plotmath expressions, while leaving single-word
labels unchanged. Works with any theme, including complete themes like
[`theme_idest()`](https://adrientaudiere.github.io/taxinfo/reference/theme_idest.md).

## Usage

``` r
scale_y_italic_species(...)
```

## Arguments

- ...:

  Arguments passed to
  [`ggplot2::scale_y_discrete()`](https://ggplot2.tidyverse.org/reference/scale_discrete.html).

## Value

A `scale_y_discrete` ggplot2 scale object.

## See also

[`scale_x_italic_species()`](https://adrientaudiere.github.io/taxinfo/reference/scale_x_italic_species.md),
[`label_italic_species()`](https://adrientaudiere.github.io/taxinfo/reference/label_italic_species.md)

## Author

Adrien Taudiere

## Examples

``` r
library(ggplot2)
df <- data.frame(
  sp = c("Russula nigricans", "Amanita", "Boletus edulis"),
  n  = c(10, 5, 8)
)
ggplot(df, aes(y = sp, x = n)) +
  geom_col() +
  theme_minimal() +
  scale_y_italic_species()
```
