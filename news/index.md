# Changelog

## envalysis 0.7.1

### Bug Fixes

- Fixed revdep with ‘drc’
- Fixed outdated tests
- Updated outdated GitHub Actions

## envalysis 0.7.0

CRAN release: 2024-03-20

### New Features

- [`predict()`](https://rdrr.io/r/stats/predict.html) method for class
  ‘`calibration`’

## envalysis 0.6.0

CRAN release: 2023-09-20

### New Features

- Inverse predict concentrations from calibration curves using
  [`inv_predict()`](https://zsteinmetz.de/envalysis/reference/calibration.md)
- [`as.list()`](https://rdrr.io/r/base/list.html) method for class
  ‘`calibration`’
- pkgdown documentation

### Minor Improvements

- Code coverage
- GitHub Actions for macOS
- Don’t export `mselect()` fork anymore; use drc::`mselect()` instead

## envalysis 0.5.5

CRAN release: 2023-08-07

### Minor Improvements

- The `check_assumptions` argument in
  [`calibration()`](https://zsteinmetz.de/envalysis/reference/calibration.md)
  is now less verbose; test results may be retrieved by calling
  [`print()`](https://rdrr.io/r/base/print.html)
- Replaced `size` argument in
  ggplot2::[`element_rect()`](https://ggplot2.tidyverse.org/reference/element.html)
  and
  ggplot2::[`element_line()`](https://ggplot2.tidyverse.org/reference/element.html)
  with `linewidth`
- Update SOP for particle size estimations using
  [`texture()`](https://zsteinmetz.de/envalysis/reference/texture.md)
- Changed maintainer email address
- Corrected typos

## envalysis 0.5.4

CRAN release: 2022-10-07

### Bug Fixes

- skip tests for ggplot2 v3.4.0 due to deprecation warnings; replace
  `size` argument in
  ggplot2::[`element_rect()`](https://ggplot2.tidyverse.org/reference/element.html)
  with `linewidth` later

## envalysis 0.5.3

CRAN release: 2022-09-21

### Bug Fixes

- Fixed moved URLs

## envalysis 0.5.2

### Minor Improvements

- Update GitHub Actions
- Tidy news file

### Bug Fixes

- Fix ‘invalid nsmall argument’ error when using
  [`signifig()`](https://zsteinmetz.de/envalysis/reference/signifig.md)
  with certain value combinations

## envalysis 0.5.1

CRAN release: 2021-03-05

### New Features

- Finding optimum weights for weighted calibrations using
  [`weight_select()`](https://zsteinmetz.de/envalysis/reference/weight_select.md)
- Calculating matrix effects (signal suppression/enhancement) with
  [`matrix_effect()`](https://zsteinmetz.de/envalysis/reference/matrix_effect.md)
- [`calibration()`](https://zsteinmetz.de/envalysis/reference/calibration.md)
  now checks for model assumptions

### Minor Improvements

- Additional “blanks” parameter introduced to
  [`calibration()`](https://zsteinmetz.de/envalysis/reference/calibration.md),
  [`lod()`](https://zsteinmetz.de/envalysis/reference/calibration.md),
  and
  [`loq()`](https://zsteinmetz.de/envalysis/reference/calibration.md)
- Snapshot testing
- Improved and more consistent documentation

## envalysis 0.4.2

CRAN release: 2021-02-04

### Minor Improvements

- Move to testthat 3rd edition

### Bug Fixes

- Fix regression when using weights in
  [`calibration()`](https://zsteinmetz.de/envalysis/reference/calibration.md)

## envalysis 0.4.1

CRAN release: 2021-01-21

### New Features

- First preparations for weights support in
  [`calibration()`](https://zsteinmetz.de/envalysis/reference/calibration.md)

### Minor Improvements

- Rename master branch to main

### Bug Fixes

- Update
  [`testthat::expect_equal()`](https://testthat.r-lib.org/reference/equality-expectations.html)
  calls to keep compatibility with R 4.1.0

## envalysis 0.4.0

### Minor Improvements

- [`texture()`](https://zsteinmetz.de/envalysis/reference/texture.md)
  now takes data as formula
- tibble support for
  [`texture()`](https://zsteinmetz.de/envalysis/reference/texture.md)
- [`loq()`](https://zsteinmetz.de/envalysis/reference/calibration.md)
  iterates only until significant digits won’t change anymore

### Bug Fixes

- Force percentage bounds for
  [`texture()`](https://zsteinmetz.de/envalysis/reference/texture.md) to
  0 and 100
- Increased margins for
  [`theme_publish()`](https://zsteinmetz.de/envalysis/reference/theme_publish.md)

## envalysis 0.3.3

CRAN release: 2018-04-27

### Minor Improvements

- First CRAN release
- Better package description

## envalysis 0.3.2

### Bug Fixes

- Reimplementation of drc’s `mselect()` for
  [`texture()`](https://zsteinmetz.de/envalysis/reference/texture.md) to
  get rid of global variables

## envalysis 0.3.1

### Minor Improvements

- [`loq()`](https://zsteinmetz.de/envalysis/reference/calibration.md)
  now uses iterations instead of estimating the value from
  [`lod()`](https://zsteinmetz.de/envalysis/reference/calibration.md)

### Bug Fixes

- Better handling of unbalanced designs in
  [`calibration()`](https://zsteinmetz.de/envalysis/reference/calibration.md)

### Defunct Functions

- `make.raw()`, use [`rep()`](https://rdrr.io/r/base/rep.html) instead
  ;-)

## envalysis 0.3.0

### New Features

- Starting with testthat

### Minor Improvements

- [`signifig()`](https://zsteinmetz.de/envalysis/reference/signifig.md)
  supports ‘siunitx’ LaTeX output
- Better data handling in
  [`calibration()`](https://zsteinmetz.de/envalysis/reference/calibration.md)
- Updated man pages

### Bug Fixes

- [`theme_publish()`](https://zsteinmetz.de/envalysis/reference/theme_publish.md)
  updated to work with current ggplot2 versions
- [`signifig()`](https://zsteinmetz.de/envalysis/reference/signifig.md)
  can handle zeros better

### Defunct Functions

- `puri.test()`, use lmer on ranks (lme4) with Type II-ANOVA (car)
  instead

## envalysis 0.2.2

### Bug Fixes

- Temporary fix to make `mselect()` work
- TODO: Get rid of assignment to .GlobalEnv

## envalysis 0.2.1

### Minor Improvements

- Switch to drc package for texture curve fitting

## envalysis 0.2.0

### New Features

- `texture` class for automatic determination of particle size
  distribution using a hydrometer in accordance with ASTM
  D422-63(2007)e2

### Minor Improvements

- updated
  [`theme_publish()`](https://zsteinmetz.de/envalysis/reference/theme_publish.md)
- demo file added

## envalysis 0.1.0

### Initial Feature Set

- Confidence intervals CI()
- Root mean square errors
  [`rmse()`](https://zsteinmetz.de/envalysis/reference/rmse.md)
- Limit of detection (LOD)
  [`lod()`](https://zsteinmetz.de/envalysis/reference/calibration.md)
- Limit of quantification (LOQ)
  [`loq()`](https://zsteinmetz.de/envalysis/reference/calibration.md)
- Various sorption isotherms
  [`sorption()`](https://zsteinmetz.de/envalysis/reference/sorption.md)
- Convert frequency data back to raw data `make.raw()`
- ANOVA on ranks according to Sen and Puri (also known as
  Scheirer-Ray-Hare-Test) `puri.test()`
- Categorize water drop penetration times according to Bisdom et
  al. (1993)
  [`bisdom()`](https://zsteinmetz.de/envalysis/reference/bisdom.md)
- Report significant figures, i.e. round means and erros to the least
  significant digit, using
  [`signifig()`](https://zsteinmetz.de/envalysis/reference/signifig.md)
- Clean, black-and-white ggplot2 theme for scientific publications
  [`theme_publish()`](https://zsteinmetz.de/envalysis/reference/theme_publish.md)
