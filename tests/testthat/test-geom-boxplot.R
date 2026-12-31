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

test_that("notches follow the transformation of the y-scale (#6974)", {
  df <- data_frame0(
    x = "A",
    ymin = 2,
    lower = 3,
    middle = 4,
    upper = 6,
    ymax = 8,
    notchlower = 3.5,
    notchupper = 4.5
  )

  box <- ggplot(
    df,
    aes(
      x,
      ymin = ymin,
      lower = lower,
      middle = middle,
      upper = upper,
      ymax = ymax,
      notchlower = notchlower,
      notchupper = notchupper
    )
  ) +
    geom_boxplot(stat = "identity", notch = TRUE)

  ld <- get_layer_data(box + scale_y_log10())
  expect_equal(ld$notchlower, log10(3.5))
  expect_equal(ld$notchupper, log10(4.5))
  # Used to throw 'Notch went outside hinges' message
  expect_silent(get_layer_grob(box + scale_y_log10()))

  ld <- get_layer_data(box + scale_y_reverse())
  expect_equal(ld$notchlower, -3.5)
  expect_equal(ld$notchupper, -4.5)

  crossbar <- ggplot(
    df,
    aes(
      x,
      middle,
      ymin = lower,
      ymax = upper,
      ynotchlower = notchlower,
      ynotchupper = notchupper,
      notchwidth = 0.5
    )
  ) +
    geom_crossbar()

  ld <- get_layer_data(crossbar + scale_y_log10())
  expect_equal(ld$ynotchlower, log10(3.5))
  expect_equal(ld$ynotchupper, log10(4.5))
})

test_that("notches follow the transformation of the x-scale when horizontal (#6974)", {
  df <- data_frame0(
    y = c(1, 2),
    min = 2,
    lower = 3,
    middle = 4,
    upper = 6,
    max = 8,
    notchlower = 3.5,
    notchupper = 4.5
  )

  box <- ggplot(
    df,
    aes(
      y = y,
      xmin = min,
      xlower = lower,
      xmiddle = middle,
      xupper = upper,
      xmax = max,
      notchlower = notchlower,
      notchupper = notchupper,
      group = y
    )
  ) +
    geom_boxplot(stat = "identity", notch = TRUE, orientation = "y")

  ld <- get_layer_data(box + scale_x_log10())
  expect_equal(ld$notchlower, log10(c(3.5, 3.5)))
  expect_equal(ld$notchupper, log10(c(4.5, 4.5)))
  expect_silent(get_layer_grob(box + scale_x_log10()))

  # The other scale has no effect on the notches
  ld <- get_layer_data(box + scale_y_log10())
  expect_equal(ld$notchlower, c(3.5, 3.5))

  crossbar <- ggplot(
    df,
    aes(
      middle,
      y,
      xmin = lower,
      xmax = upper,
      ynotchlower = notchlower,
      ynotchupper = notchupper,
      notchwidth = 0.5
    )
  ) +
    geom_crossbar(orientation = "y")

  ld <- get_layer_data(crossbar + scale_x_log10())
  expect_equal(ld$ynotchlower, log10(c(3.5, 3.5)))
  expect_equal(ld$ynotchupper, log10(c(4.5, 4.5)))

  # Notches computed by the stat are the same in both orientations
  vertical <- get_layer_data(
    ggplot(mpg, aes(drv, hwy)) + geom_boxplot(notch = TRUE) + scale_y_log10()
  )
  flipped <- get_layer_data(
    ggplot(mpg, aes(hwy, drv)) + geom_boxplot(notch = TRUE) + scale_x_log10()
  )
  expect_equal(flipped$notchlower, vertical$notchlower)
  expect_equal(flipped$notchupper, vertical$notchupper)
})

test_that("computed notches are on the same scale as other computed variables", {
  p <- ggplot(
    mpg,
    aes(
      "A",
      hwy,
      upper_label = after_stat(upper),
      notch_label = after_stat(notchupper)
    )
  ) +
    stat_boxplot() +
    scale_y_log10()

  ld <- get_layer_data(p)
  expect_equal(log10(ld$upper_label), ld$upper)
  expect_equal(log10(ld$notch_label), ld$notchupper)
})

test_that("notches do not contribute to the range of the y-scale", {
  # Small sample, so notches exceed the range of the data
  df <- data_frame0(x = "A", y = c(1, 1, 1, 9, 9))
  p <- ggplot(df, aes(x, y)) + geom_boxplot()

  expect_lt(get_layer_data(p)$notchlower, 1)
  expect_equal(get_panel_scales(p)$y$get_limits(), c(1, 9))
})
