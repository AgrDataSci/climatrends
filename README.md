
# climatrends

<!-- badges: start -->
[![JOSS](https://joss.theoj.org/papers/03d54683d5c1d7759519070442ef4500/status.svg)](https://joss.theoj.org/papers/03d54683d5c1d7759519070442ef4500)
[![CRAN](https://www.r-pkg.org/badges/version/climatrends)](https://cran.r-project.org/package=climatrends)
[![CRAN checks](https://badges.cranchecks.info/worst/climatrends.svg)](https://cran.r-project.org/web/checks/check_results_climatrends.html)
[![Downloads](https://cranlogs.r-pkg.org/badges/climatrends)](https://cran.r-project.org/package=climatrends)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.3923785.svg)](https://doi.org/10.5281/zenodo.3923785)
[![R-CMD-check](https://github.com/AgrDataSci/climatrends/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/AgrDataSci/climatrends/actions/workflows/R-CMD-check.yaml)
[![ProjStatus](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![Lifecycle](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![License](https://img.shields.io/badge/license-MIT-blue.svg)](https://github.com/AgrDataSci/climatrends/blob/master/LICENSE)
<!-- badges: end -->

# *climatrends*: Climate Variability Indices for Ecological Modelling <img align="right" src="man/figures/logo.png">

## Overview

Understanding how climate variability influences ecological and agricultural systems is essential for climate adaptation, biodiversity conservation, and environmental modeling. **climatrends** provides a unified framework to compute temperature, precipitation, and crop-related climate indices. These indices serve as inputs for crop models, ecological analyses, phenology studies, and assessments of climate trends.

The methods implemented in **climatrends** have been applied in several research domains, including crop growing cycle analysis, regional climate trend detection, citizen science in agriculture, and studies comparing climate trends with farmers’ perceptions.

## Statement of need

Reproducibility (being able to repeat an analysis) and replicability (being able to repeat an experiment) are essential principles in science, yet they remain challenging in many agricultural and ecological studies. Analyses often rely on custom scripts, inconsistent definitions of climate indices, or non-standard workflows, making results difficult to reuse across locations and seasons.

**climatrends** was developed to address this gap. The package evolved from a collection of scripts used in previous studies and now provides standardized, transparent, and reproducible methods to compute well-established climate indices. The functions are designed to handle heterogeneous testing environments—a common characteristic of decentralized agricultural trials—where locations differ in climate, timing, and growing seasons. The package also supports fixed-period time-series analysis and integrates smoothly with API-based climate data sources (e.g., *nasapower*).

The temperature, precipitation, and crop-sensitive indices implemented in **climatrends** draw from validated methods in climatology and crop science. The package is listed in the [CRAN Task View for Agricultural Science](https://cran.r-project.org/view=Agriculture).


## What it does

* `temperature()` and `rainfall()` compute temperature and precipitation indices, for a whole period or in intervals.
* `GDD()` computes growing degree-days, daily, accumulated or as the number of days to reach a heat sum, and `late_frost()` finds frost events after warming.
* `crop_sensitive()` computes heat stress and crop duration indices for key crop stages, and `ETo()` the reference evapotranspiration.
* Each function works on local data (vectors, matrices, arrays) or fetches daily data from [NASA POWER](https://power.larc.nasa.gov/) for coordinates given as a `data.frame` or an `sf` object. Each site can have its own start date and length, as in decentralised on-farm trials.

## What's new in 1.3.0

Version 1.3.0 fixes the NASA POWER requests for `sf` objects and several indices. SDII, DTR and the proportions in `crop_sensitive()` change. See [NEWS](NEWS.md) before comparing with analyses run on earlier versions.

## Package website

<https://agrdatasci.github.io/climatrends/>

## Installation

The package may be installed from CRAN via

``` r
install.packages("climatrends")
```

The development version can be installed via

``` r
library("remotes")
install_github("agrdatasci/climatrends", build_vignettes = TRUE)
```

### Python

[pyclimatrends](https://github.com/AgrDataSci/pyclimatrends) ports climatrends to Python, function by function, for people and AI agents that cannot run R. It is tested against values computed with this package and is experimental. It reads daily weather from [environment-data](https://github.com/AgrDataSci/environment-data) instead of fetching NASA POWER. Changes start here, in R, and the port follows.

## Example

The default method for the function `temperature()` has as the basic input one numeric `vector` with the maximum temperature and one numeric `vector` with the minimum temperature:

```r
library("climatrends")

data("innlandet", package = "climatrends")

temperature(innlandet$tmax, innlandet$tmin)

   maxDT  minDT maxNT  minNT   DTR    SU    TR   CFD  WSDI  CSDI   T10p  T90p
   <dbl>  <dbl> <dbl>  <dbl> <dbl> <int> <int> <int> <int> <int>  <dbl> <dbl>
1: 15.13 -14.86  6.77 -19.25  6.07     0     0   115     4     5 -15.81  9.09

```

The indices can be split into intervals for time series analysis. Here we get the temperature indices with intervals of 30 days.

```r

temperature(innlandet$tmax, innlandet$tmin,
            dates = innlandet$dates, 
            timeseries = TRUE, 
            intervals = 30)

       id       date index  value
    <int>     <date> <chr>  <dbl>
1:      1 2019-01-01 maxDT  -0.15
2:      1 2019-01-01 minDT -14.86
3:      1 2019-01-01 maxNT  -3.41
4:      1 2019-01-01 minNT -18.67
5:      1 2019-01-01   DTR   4.35
---                              
68:     1 2019-05-31   CFD   3.00
69:     1 2019-05-31  WSDI   2.00
70:     1 2019-05-31  CSDI   3.00
71:     1 2019-05-31  T10p   0.20
72:     1 2019-05-31  T90p  11.14
```

## Going further

The full functionality of **climatrends** is illustrated in the package vignette. The vignette can be found on the [package website](https://agrdatasci.github.io/climatrends/) or from within `R` once the package has been installed, e.g. via

``` r
vignette("Overview", package = "climatrends")
```

## Meta

  - Package [website](https://agrdatasci.github.io/climatrends/)
  
  - Please [report any issues or bugs](https://github.com/agrdatasci/climatrends/issues).

  - License: [MIT](https://opensource.org/licenses/MIT)

  - Get citation information for *climatrends* in R by typing `citation(package = "climatrends")`.

  - You are welcome to contribute to the *climatrends* project. Please read our [contribution guidelines](CONTRIBUTING.md).

  - Please note that the *climatrends* project is released with a [Contributor Code of Conduct](CODE_OF_CONDUCT.md). By participating in the *climatrends* project you agree to abide by its terms.

    
