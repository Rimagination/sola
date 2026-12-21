<!-- README.md is generated from README.Rmd. Please edit that file -->

<p align="center">
  <img src="man/figures/sola-mark.svg" alt="sola" width="116">
</p>

<div align="center">

# sola

<!-- badges: start -->
<!-- badges: end -->

[简体中文](./README.zh-CN.md) · **English**

**Estimate daily solar radiation from sunshine duration, latitude and date in R.** `calc_Rs()` returns a numeric vector in MJ/m²/day. Use `radNC()` for a raster time series.

[First calculation](#example) · [NetCDF example](#advanced-usage) · [Function reference](man/calc_Rs.Rd)

</div>

## Installation

Install the development version from [GitHub](https://github.com/Rimagination/sola).

``` r
# install.packages("devtools")
devtools::install_github("Rimagination/sola")
```

## Example

### Basic Calculation of Solar Radiation

For a site at 35° latitude with eight hours of sunshine on 15 March 2023, the expected estimate is about 17.39 MJ/m²/day.

``` r
library(sola)

# Calculate solar radiation for March 15, 2023, at latitude 35 with 8 hours of sunshine
calc_Rs(lat = 35.0, date = as.Date("2023-03-15"), ssd = 8)
#> [1] 17.39019
```

### Vectorization calculation

Keep latitude, date and sunshine hours aligned by observation. This example pairs three sites with three dates and returns three estimates in the same order.

``` r
latitudes <- c(35, -15, 50)
dates <- as.Date(c("2023-03-15", "2024-06-21", "2023-11-01"))
sunshine_hours <- c(8, 10, 6)

calc_Rs(lat = latitudes, date = dates, ssd = sunshine_hours)
#> [1] 17.390195 18.596638  7.233635
```

### Performance Testing with Large Datasets

This synthetic workload times 10,000 inputs. The randomly generated hours can exceed local daylight, so use this only for timing. Elapsed time depends on the machine.

``` r
set.seed(123)
test_lat <- runif(10000, -90, 90)
test_date <- as.Date("2023-01-01") + sample(1:365, 10000, replace = TRUE)
test_ssd <- runif(10000, 0, 24)

system.time({
  results <- calc_Rs(lat = test_lat, date = test_date, ssd = test_ssd)
})
```

``` r
head(results)
#> [1] 37.187776 33.641994 23.242994  1.107624  0.000000  4.139500
```

## Inputs and limits

`lat` is latitude in degrees, `date` is the observation date and `ssd` is sunshine duration in hours. Check the date, units and local day length before comparing stations. The Ångström–Prescott calculation estimates radiation on a horizontal surface. Default coefficients are `A = 0.25` and `B = 0.50`. Document any local calibration alongside the estimates.

## Advanced Usage

### Calculating Solar Radiation from NetCDF Data

With `terra` installed, read the bundled NetCDF file as a `SpatRaster` and compute radiation by pixel. Compare the input and output maps. With `na_neg = FALSE`, negative sunshine durations become zero. Set it to `TRUE` to treat them as missing.

``` r
library(terra)
```

``` r
# Read the bundled sunshine-duration raster
filename <- system.file("extdata", "ssd.nc", package = "sola")
ssd <- rast(filename)
plot(ssd)
```

<img src="man/figures/README-with terra-1.png" alt="Input sunshine duration raster" width="100%" />

``` r
# With na_neg = FALSE, negative sunshine durations become zero.
result_raster <- radNC(ssd, na_neg = FALSE) 
```

``` r

# Plot the result
plot(result_raster)
```

<img src="man/figures/README-NC-1.png" alt="Solar radiation estimated from NetCDF sunshine data" width="100%" />

See the [raster function reference](man/radNC.Rd) for details. When using your own file, verify the sunshine units and time axis first.

## About the author

<p align="center">
  <a href="https://raw.githubusercontent.com/Rimagination/easygee/main/assets/readme/author-card.webp"><img src="https://raw.githubusercontent.com/Rimagination/easygee/main/assets/readme/author-card.webp" width="800" alt="Contact card for 川柏同学 with GitHub handle Rimagination and a WeChat QR code. Open the full-size image."></a>
</p>

## Star History

<p align="center">
  <a href="https://www.star-history.com/?repos=Rimagination%2Fsola&amp;type=date&amp;legend=top-left">
    <picture>
      <source media="(prefers-color-scheme: dark)" srcset="https://api.star-history.com/svg?repos=Rimagination%2Fsola&amp;type=date&amp;legend=top-left&amp;theme=dark">
      <img src="https://api.star-history.com/svg?repos=Rimagination%2Fsola&amp;type=date&amp;legend=top-left&amp;theme=light" width="720" alt="GitHub star history for Rimagination/sola">
    </picture>
  </a>
</p>

[Open the interactive Star History chart](https://www.star-history.com/?repos=Rimagination%2Fsola&type=date&legend=top-left)
