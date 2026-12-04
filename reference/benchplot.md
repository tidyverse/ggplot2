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
#> 1 construct     0.006        0   0.006
#> 2     build     0.029        0   0.030
#> 3    render     0.056        0   0.056
#> 4      draw     0.018        0   0.018
#> 5     TOTAL     0.109        0   0.110
benchplot(ggplot(mtcars, aes(mpg, wt)) + geom_point() + facet_grid(. ~ cyl))
#>        step user.self sys.self elapsed
#> 1 construct     0.006        0   0.007
#> 2     build     0.031        0   0.031
#> 3    render     0.133        0   0.134
#> 4      draw     0.030        0   0.029
#> 5     TOTAL     0.200        0   0.201

# With tidy eval:
p <- expr(ggplot(mtcars, aes(mpg, wt)) + geom_point())
benchplot(!!p)

#>        step user.self sys.self elapsed
#> 1 construct     0.005        0   0.006
#> 2     build     0.030        0   0.030
#> 3    render     0.056        0   0.057
#> 4      draw     0.017        0   0.017
#> 5     TOTAL     0.108        0   0.110
```
