# Benchmark plot creation time. Broken down into construct, build, render and draw times.

Benchmark plot creation time. Broken down into construct, build, render
and draw times.

## Usage

``` r
benchplot(x)
```

## Arguments

- x:

  code to create ggplot2 plot

## Examples

``` r
benchplot(ggplot(mtcars, aes(mpg, wt)) + geom_point())
#>        step user.self sys.self elapsed
#> 1 construct     0.004        0   0.004
#> 2     build     0.021        0   0.021
#> 3    render     0.042        0   0.042
#> 4      draw     0.012        0   0.012
#> 5     TOTAL     0.079        0   0.079
benchplot(ggplot(mtcars, aes(mpg, wt)) + geom_point() + facet_grid(. ~ cyl))
#>        step user.self sys.self elapsed
#> 1 construct     0.004    0.001   0.005
#> 2     build     0.022    0.000   0.021
#> 3    render     0.091    0.000   0.091
#> 4      draw     0.021    0.000   0.021
#> 5     TOTAL     0.138    0.001   0.138

# With tidy eval:
p <- expr(ggplot(mtcars, aes(mpg, wt)) + geom_point())
benchplot(!!p)

#>        step user.self sys.self elapsed
#> 1 construct     0.004        0   0.003
#> 2     build     0.021        0   0.020
#> 3    render     0.038        0   0.038
#> 4      draw     0.012        0   0.012
#> 5     TOTAL     0.075        0   0.073
```
