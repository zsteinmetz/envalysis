# envalysis

Miscellaneous Functions for Environmental Analyses

**envalysis** is an R package containing miscellaneous functions for
data analysis in environmental chemistry and ecotoxicology. Provides,
for example,
[`calibration()`](https://zsteinmetz.de/envalysis/reference/calibration.md)
to calculate calibration curves and corresponding limits of detection
(LODs) and limits of quantification (LOQs) according to German DIN 32645
(2008).
[`texture()`](https://zsteinmetz.de/envalysis/reference/texture.md)
makes it easy to estimate soil particle size distributions from
hydrometer measurements (ASTM D422-63, 2007). Some functions of the
package require **ggplot2** or **drc**.

## Functions

The following functions are available:

### Data manipulation and analysis

- Calculating limits of detection
  [`lod()`](https://zsteinmetz.de/envalysis/reference/calibration.md)
  and limits of quantification
  [`loq()`](https://zsteinmetz.de/envalysis/reference/calibration.md) as
  part of the `'calibration'` class to produce linear calibration curves
  in accordance with German DIN 32645 (2008); see
  [vignette](https://zsteinmetz.de/envalysis/articles/calibration.html)
  for details
- Calculating concentrations from calibration curves using
  [`inv_predict()`](https://zsteinmetz.de/envalysis/reference/calibration.md)
- Finding optimum weights for weighted calibrations using
  [`weight_select()`](https://zsteinmetz.de/envalysis/reference/weight_select.md)
- Estimating matrix effects (signal suppression/enhancement) with
  [`matrix_effect()`](https://zsteinmetz.de/envalysis/reference/matrix_effect.md)
- Determining particle size distributions and soil texture classes
  (DIN/USDA) measured with a soil hydrometer in accordance with ASTM
  D422-63 (2007) using
  [`texture()`](https://zsteinmetz.de/envalysis/reference/texture.md);
  see [vignette](https://zsteinmetz.de/envalysis/articles/texture.html)
  for details
- Confidence intervals
  [`CI()`](https://zsteinmetz.de/envalysis/reference/se.md), standard
  errors [`se()`](https://zsteinmetz.de/envalysis/reference/se.md), and
  root mean square errors
  [`rmse()`](https://zsteinmetz.de/envalysis/reference/rmse.md)
- Various sorption isotherms
  [`sorption()`](https://zsteinmetz.de/envalysis/reference/sorption.md)

### Data presentation

- Categorize water drop penetration times according to Bisdom et
  al. (1993) with
  [`bisdom()`](https://zsteinmetz.de/envalysis/reference/bisdom.md)
- Report significant figures, namely round means and errors to the least
  significant digit, using
  [`signifig()`](https://zsteinmetz.de/envalysis/reference/signifig.md)
- Clean, black-and-white ggplot2 theme for scientific publications
  [`theme_publish()`](https://zsteinmetz.de/envalysis/reference/theme_publish.md);
  a preview is available
  [here](https://zsteinmetz.de/envalysis/articles/theme_publish.html)

## Installation

**envalysis** is available on CRAN and GitHub.

### Install from CRAN (stable version)

You can install the released version of **envalysis** from
[CRAN](https://cran.r-project.org/package=envalysis) with:

``` r

install.packages("envalysis")
```

### Install from GitHub (development version)

To install the development version of this package, paste the following
code into your R console (requires **devtools**):

``` r

if(!require(devtools)) install.packages("devtools")
devtools::install_github("zsteinmetz/envalysis")
```
