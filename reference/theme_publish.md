# ggplot2 theme for scientific publications

Themes set the general aspect of the plot such as the color of the
background, grid lines, the size and color of fonts. This particular
theme is based on the classic dark-on-light ggplot2
[`theme_bw`](https://ggplot2.tidyverse.org/reference/ggtheme.html) and
has been used for scientific publications.

## Usage

``` r
theme_publish(base_size = 12, base_family = "", base_linewidth = 0.25, ...)
```

## Arguments

- base_size:

  base font size

- base_family:

  base font family

- base_linewidth:

  base line width for ticks and axes

- ...:

  further arguments to be passed to
  [`theme_bw`](https://ggplot2.tidyverse.org/reference/ggtheme.html)

## See also

`ggtheme`
[`theme_bw`](https://ggplot2.tidyverse.org/reference/ggtheme.html)

## Author

Zacharias Steinmetz

## Examples

``` r
library(ggplot2)
p <- ggplot(mtcars) + geom_point(aes(x = wt, y = mpg,
     colour = factor(gear))) + facet_wrap( ~ am)
p

p + theme_publish()

```
