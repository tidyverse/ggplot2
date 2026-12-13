# thanks wch for providing the test code
test_that("geom_boxplot range includes all outliers", {
  dat <- data_frame(x = 1, y = c(-(1:20)^3, (1:20)^3))
  p <- ggplot_build(ggplot(dat, aes(x, y)) + geom_boxplot())

  miny <- p@layout$panel_params[[1]]$y.range[1]
  maxy <- p@layout$panel_params[[1]]$y.range[2]

  expect_true(miny <= min(dat$y))
  expect_true(maxy >= max(dat$y))

  # Unless specifically directed not to
  p <- ggplot_build(ggplot(dat, aes(x, y)) + geom_boxplot(outliers = FALSE))

  miny <- p@layout$panel_params[[1]]$y.range[1]
  maxy <- p@layout$panel_params[[1]]$y.range[2]

  expect_lte(maxy, max(dat$y))
  expect_gte(miny, min(dat$y))
})

test_that("geom_boxplot works in both directions", {
  dat <- data_frame(x = 1, y = c(-(1:20)^3, (1:20)^3))

  p <- ggplot(dat, aes(x, y)) + geom_boxplot()
  x <- get_layer_data(p)
  expect_false(x$flipped_aes[1])

  p <- ggplot(dat, aes(y, x)) + geom_boxplot()
  y <- get_layer_data(p)
  expect_true(y$flipped_aes[1])

  x$flipped_aes <- NULL
  y$flipped_aes <- NULL
  expect_identical(x, flip_data(y, TRUE))
})

test_that("geom_boxplot for continuous x gives warning if more than one x (#992)", {
  dat <- expand.grid(x = 1:2, y = c(-(1:5)^3, (1:5)^3))

  bplot <- function(aes = NULL, extra = list()) {
    ggplot_build(ggplot(dat, aes) + geom_boxplot(aes) + extra)
  }

  expect_snapshot(p <- bplot(aes(x, y)))
  expect_snapshot(p <- bplot(aes(x, y), facet_wrap(~x)))
  expect_snapshot(p <- bplot(aes(Sys.Date() + x, y)))

  expect_silent(bplot(aes(x, group = x, y)))
  expect_silent(bplot(aes(1, y)))
  expect_silent(bplot(aes(factor(x), y)))
  expect_silent(bplot(aes(x == 1, y)))
  expect_silent(bplot(aes(as.character(x), y)))
})

test_that("can use US spelling of colour", {
  df <- data_frame(x = 1, y = c(1:5, 100))
  plot <- ggplot(df, aes(x, y)) + geom_boxplot(outlier.color = "red")

  gpar <- get_layer_grob(plot)[[1]]$children[[1]]$children[[1]]$gp
  expect_equal(gpar$col, "#FF0000FF")
})

test_that("boxes with variable widths do not overlap", {
  df <- data_frame(
    value = 1:12,
    group = rep(c("a", "b", "c"), each = 4L),
    subgroup = rep(c("A", "B"), times = 6L)
  )

  p <- ggplot(df, aes(group, value, colour = subgroup)) +
    geom_boxplot(varwidth = TRUE)
  d <- get_layer_data(p)[c("xmin", "xmax")]
  xid <- find_x_overlaps(d)

  expect_false(any(duplicated(xid)))
})

test_that("boxplots with a group size >1 error", {
  p <- ggplot(
    data_frame(x = "one value", y = 3, value = 4:6),
    aes(x, ymin = 0, lower = 1, middle = y, upper = value, ymax = 10)
  ) +
    geom_boxplot(stat = "identity")

  expect_equal(nrow(get_layer_data(p, 1)), 3)
  expect_snapshot_error(get_layer_grob(p, 1))
})

# Visual tests ------------------------------------------------------------

test_that("boxplot draws correctly", {
  expect_doppelganger(
    "outlier colours",
    ggplot(mtcars, aes(x = factor(cyl), y = drat, colour = factor(cyl))) +
      geom_boxplot(outlier.size = 5)
  )
  expect_doppelganger(
    "staples",
    ggplot(mtcars, aes(x = factor(cyl), y = drat, colour = factor(cyl))) +
      geom_boxplot(staplewidth = 0.5)
  )
  expect_doppelganger(
    "customised style",
    ggplot(mpg, aes(class, displ, colour = class)) +
      geom_boxplot(
        outlier.shape = 6,
        whisker.linetype = 2,
        median.colour = "red",
        box.colour = "black",
        staple.linewidth = 1,
        staplewidth = 0.25
      )
  )
})

test_that("quantile.type changes hinges for small samples (unweighted)", {
  df <- data_frame(x = 1, y = c(1, 2, 3, 4))

  p_default <- ggplot(df, aes(x, y)) + stat_boxplot()
  d_default <- get_layer_data(p_default)

  p_t2 <- ggplot(df, aes(x, y)) + stat_boxplot(quantile.type = 2)
  d_t2 <- get_layer_data(p_t2)

  # Lower/upper hinges should differ under different quantile definitions
  expect_false(isTRUE(all.equal(d_default$lower, d_t2$lower)))
  expect_false(isTRUE(all.equal(d_default$upper, d_t2$upper)))
})

test_that("quantile.type = 7 matches default behavior (backward compatible)", {
  set.seed(123)
  df <- data_frame(x = 1, y = rnorm(25))

  p_default <- ggplot(df, aes(x, y)) + stat_boxplot()
  d_default <- get_layer_data(p_default)

  p_t7 <- ggplot(df, aes(x, y)) + stat_boxplot(quantile.type = 7)
  d_t7 <- get_layer_data(p_t7)

  expect_equal(d_default$lower, d_t7$lower)
  expect_equal(d_default$middle, d_t7$middle)
  expect_equal(d_default$upper, d_t7$upper)
})

test_that("geom_boxplot(stat = 'identity') works without middle (#6780)", {
  # The whiskers are one segments grob, the median line is a second one
  n_segments <- function(p) {
    ls <- grid::grid.ls(get_layer_grob(p)[[1]], print = FALSE)
    sum(grepl("segments", ls$name))
  }

  df <- data_frame(x = "A", lower = 1, upper = 3, ymin = 0, ymax = 4)
  p <- ggplot(
    df,
    aes(x, lower = lower, upper = upper, ymin = ymin, ymax = ymax)
  )
  expect_no_error(ggplot_build(p + geom_boxplot(stat = "identity")))
  expect_equal(n_segments(p + geom_boxplot(stat = "identity")), 1)

  df$middle <- 2
  p <- ggplot(
    df,
    aes(x, lower = lower, upper = upper, ymin = ymin, ymax = ymax)
  )
  expect_equal(
    n_segments(p + geom_boxplot(aes(middle = middle), stat = "identity")),
    2
  )

  # Horizontal orientation
  df <- data_frame(y = "A", xlower = 1, xupper = 3, xmin = 0, xmax = 4)
  p <- ggplot(
    df,
    aes(y = y, xlower = xlower, xupper = xupper, xmin = xmin, xmax = xmax)
  )
  p <- p + geom_boxplot(stat = "identity")
  expect_true(get_layer_data(p)$flipped_aes)
  expect_equal(n_segments(p), 1)

  df$xmiddle <- 2
  p <- ggplot(
    df,
    aes(y = y, xlower = xlower, xupper = xupper, xmin = xmin, xmax = xmax)
  )
  p <- p + geom_boxplot(aes(xmiddle = xmiddle), stat = "identity")
  expect_equal(n_segments(p), 2)
})

test_that("geom_crossbar() draws only the box without y (#6780)", {
  n_segments <- function(p) {
    ls <- grid::grid.ls(get_layer_grob(p)[[1]], print = FALSE)
    sum(grepl("segments", ls$name))
  }

  df <- data_frame(x = "A", y = 2, ymin = 1, ymax = 3)
  p <- ggplot(df, aes(x, ymin = ymin, ymax = ymax))
  expect_no_error(ggplot_build(p + geom_crossbar()))
  expect_equal(n_segments(p + geom_crossbar()), 0)
  expect_equal(n_segments(p + geom_crossbar(aes(y = y))), 1)

  # Horizontal orientation
  df <- data_frame(y = "A", x = 2, xmin = 1, xmax = 3)
  p <- ggplot(df, aes(y = y, xmin = xmin, xmax = xmax))
  expect_true(get_layer_data(p + geom_crossbar())$flipped_aes)
  expect_equal(n_segments(p + geom_crossbar()), 0)
  expect_equal(n_segments(p + geom_crossbar(aes(x = x))), 1)
})
