<p align="center">
  <img src="man/figures/sola-mark.svg" alt="sola" width="116">
</p>

<div align="center">

# sola

**简体中文** · [English](./README.md)

**用 R 根据日照时数、纬度和日期估算逐日太阳辐射。** `calc_Rs()` 返回数值向量，单位为 MJ/m²/日。处理栅格时间序列时可用 `radNC()`。

[单日计算](#单日计算) · [栅格示例](#处理-netcdf-栅格) · [函数说明](man/calc_Rs.Rd)

</div>

## 安装

从 [GitHub](https://github.com/Rimagination/sola) 安装开发版。

``` r
# install.packages("devtools")
devtools::install_github("Rimagination/sola")
```

## 单日计算

以北纬 35° 的站点为例，2023 年 3 月 15 日日照 8 小时，预期估算值约为 17.39 MJ/m²/日。

``` r
library(sola)

calc_Rs(lat = 35.0, date = as.Date("2023-03-15"), ssd = 8)
#> [1] 17.39019
```

## 多个站点或日期

按观测记录一一对齐纬度、日期和日照时数。下面三个站点各对应一个日期，结果按输入顺序返回三个估算值。

``` r
latitudes <- c(35, -15, 50)
dates <- as.Date(c("2023-03-15", "2024-06-21", "2023-11-01"))
sunshine_hours <- c(8, 10, 6)

calc_Rs(lat = latitudes, date = dates, ssd = sunshine_hours)
#> [1] 17.390195 18.596638  7.233635
```

### 检查一万条记录的计算时间

合成数据只用来测量运行时间，随机生成的日照时数可能超过当地昼长。不同机器上的用时会有差异。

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

## 输入与适用范围

`lat` 是纬度（度），`date` 是观测日期，`ssd` 是日照时数（小时）。比较不同地点前先检查日期、单位和当地昼长。模型采用 Ångström–Prescott 方程估算水平表面太阳辐射，默认系数为 `A = 0.25` 和 `B = 0.50`。如按本地观测重新标定，请随结果记录所用系数。

## 处理 NetCDF 栅格

安装 `terra` 后，将包内示例数据读取为 `SpatRaster`，逐像元估算辐射，再对照输入和输出两张图。`na_neg = FALSE` 会将负日照时数按零处理，设为 `TRUE` 时按缺失值处理。

``` r
library(terra)
```

``` r
# 读取示例日照栅格
filename <- system.file("extdata", "ssd.nc", package = "sola")
ssd <- rast(filename)
plot(ssd)
```

<img src="man/figures/README-with terra-1.png" alt="输入的日照时数栅格" width="100%" />

``` r
# 负日照时数按零处理。
result_raster <- radNC(ssd, na_neg = FALSE) 
```

``` r

# 绘制结果
plot(result_raster)
```

<img src="man/figures/README-NC-1.png" alt="估算的逐日太阳辐射栅格" width="100%" />

参考[栅格函数说明](man/radNC.Rd)。换用自己的文件之前，先核对日照单位和时间轴。

## 作者名片

<p align="center">
  <a href="https://raw.githubusercontent.com/Rimagination/easygee/main/assets/readme/author-card.webp"><img src="https://raw.githubusercontent.com/Rimagination/easygee/main/assets/readme/author-card.webp" width="800" alt="川柏同学的名片，含 GitHub 账号 Rimagination 和微信二维码。点击查看原图。"></a>
</p>

## Star History

<p align="center">
  <a href="https://www.star-history.com/?repos=Rimagination%2Fsola&amp;type=date&amp;legend=top-left">
    <picture>
      <source media="(prefers-color-scheme: dark)" srcset="https://api.star-history.com/svg?repos=Rimagination%2Fsola&amp;type=date&amp;legend=top-left&amp;theme=dark">
      <img src="https://api.star-history.com/svg?repos=Rimagination%2Fsola&amp;type=date&amp;legend=top-left&amp;theme=light" width="720" alt="GitHub Star 变化曲线 · Rimagination/sola">
    </picture>
  </a>
</p>

[查看交互版 Star History](https://www.star-history.com/?repos=Rimagination%2Fsola&type=date&legend=top-left)
