# Categorize water drop penetration times

This wrapper function categorizes water drop penetration times (WDPT) in
seconds according to the scale proposed by Bisdom et al. (1993).

## Usage

``` r
bisdom(x, ...)
```

## Arguments

- x:

  a numeric vector containing WDPT measurement data \[s\].

- ...:

  arguments passed to
  [`findInterval()`](https://rdrr.io/r/base/findInterval.html).

## References

Bisdom, E., Dekker, L., & Schoute, J. (1993). Water Repellency of Sieve
Fractions from Sandy Soils and Relationships with Organic Material and
Soil Structure. *Geoderma* **56**, 105-118.
[doi:10.1016/0016-7061(93)90103-R](https://doi.org/10.1016/0016-7061%2893%2990103-R)

## See also

[`findInterval()`](https://rdrr.io/r/base/findInterval.html) for the
generic function.

## Author

Zacharias Steinmetz

## Examples

``` r
bisdom(c(2,6,20,NA,3,385))
#> [1]  1  2  2 NA  1  3
```
