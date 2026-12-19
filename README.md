# GDS

My library of R functions for statistics exercises. Every command starts with `gds.`, followed by the group it belongs to.

For now there is one group, `gds.cls`, for variables measured in classes like `[10,20)`. It gives the approximate mean, variance, median, percentiles and modal class, and it can print the formula with your numbers in it. `mean()` and `distr.summary.x()` from UBStats do not work on this kind of variable.

## Install

```r
install.packages("https://github.com/NutellaPazza/GDS/archive/refs/heads/main.tar.gz",
                 repos = NULL, type = "source")
library(GDS)
```

You need the internet only for the installation. To update, run the same command again and restart R.

## Variables in classes

With a column of a data frame:

```r
gds.cls.mean(df$Income)
gds.cls.mean(Income, data = df)
```

With a table typed by hand, write the endpoints of the classes and then the counts or the proportions:

```r
gds.cls.mean(c(0, 10, 20, 50), freq = c(0.2, 0.5, 0.3))
```

Add `f = TRUE` to see the formula:

```r
gds.cls.median(c(0, 10, 20, 50), freq = c(0.2, 0.5, 0.3), f = TRUE)
#> Class: [10,20)
#> Formula:
#>   10 + (0.5 - 0.2)/(0.5/10)
#> Approximate value: the observations are assumed to be uniformly distributed
#> within each class, since the exact data are not available.
#> [1] 16
```

The printed formula is valid R code. You can paste it in the console and get the same result.

| Function | Result |
|---|---|
| `gds.cls.mean(x)` | mean, from the midpoints |
| `gds.cls.var(x)`, `gds.cls.sd(x)` | variance and standard deviation |
| `gds.cls.cv(x)` | coefficient of variation |
| `gds.cls.median(x)` | median |
| `gds.cls.percentile(x, 0.90)` | any percentile, by default the three quartiles |
| `gds.cls.iqr(x)` | interquartile range |
| `gds.cls.mode(x)` | modal class, the one with the highest density |
| `gds.cls.prop(x, below = 30)` | proportion below a value; also `above = 85`, or both |
| `gds.cls.table(x)` | counts, proportions, densities and midpoints |
| `gds.cls.summary(x)` | all the main measures together |

The help page is `?gds.cls`.

### How the values are calculated

- The exact data are unknown, so every result is an approximation. The observations are assumed to be uniformly distributed within each class.
- The variance is multiplied by n/(n-1) when the counts are known. With proportions alone it is the variance of a population, unless you add `n = 200`.
- A class without a limit, like `200+`, has no midpoint. The mean stops with an error, while the median still works if it falls in another class.
- Results can differ a little from a calculation by hand, where the densities are often rounded.
