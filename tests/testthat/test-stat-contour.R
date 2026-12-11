test_that("a warning is issued when there is more than one z per x+y", {
  tbl <- data_frame(x = c(1, 1, 2), y = c(1, 1, 2), z = 3)
  p <- ggplot(tbl, aes(x, y, z = z)) + geom_contour()
  # Ignore other warnings than the one stat_contour() issued
  suppressWarnings(
    expect_snapshot_warning(ggplot_build(p))
  )
})

test_that("contouring sparse data results in a warning", {
  tbl <- data_frame(x = c(1, 27, 32), y = c(1, 1, 30), z = c(1, 2, 3))
  p <- ggplot(tbl, aes(x, y, z = z)) + geom_contour()

  # TODO: These multiple warnings should be summarized nicely. Until this gets
  #       fixed, this test ignores all the following errors than the first one.
  suppressWarnings(
    expect_snapshot_warning(ggplot_build(p))
  )
})

test_that("contouring irregularly spaced data works", {
  tbl <- expand.grid(x = c(1, 10, 100, 1000), y = 1:3)
  tbl$z <- 1
  tbl[c(6, 7), ]$z <- 10
  p <- ggplot(tbl, aes(x, y, z = z)) + geom_contour(breaks = c(4, 8))

  # we're testing for set equality here because contour lines are not
  # guaranteed to start and end at the same point on all architectures
  d <- get_layer_data(p)
  d4 <- d[d$level == 4, ]
  expect_equal(nrow(d4), 7)
  expect_setequal(d4$x, c(4, 10, 100, 700))
  expect_setequal(d4$y, c(2, 8 / 3, 4 / 3))
  d8 <- d[d$level == 8, ]
  expect_equal(nrow(d8), 7)
  expect_setequal(d8$x, c(8, 10, 100, 300))
  expect_setequal(d8$y, c(2, 20 / 9, 16 / 9))
})

test_that("contour breaks can be set manually and by bins and binwidth and a function", {
  range <- c(0, 1)
  expect_equal(contour_breaks(range), pretty(range, 10))
  expect_identical(contour_breaks(range, breaks = 1:3), 1:3)
  expect_length(contour_breaks(range, bins = 5), 6)
  # shifting the range by 0.2 hits another execution branch in contour_breaks()
  expect_length(contour_breaks(range + 0.2, bins = 5), 6)
  expect_equal(resolution(contour_breaks(range, binwidth = 0.3)), 0.3)
  expect_equal(contour_breaks(range), contour_breaks(range, breaks = fullseq))
  expect_equal(
    contour_breaks(range),
    contour_breaks(range, breaks = ~ fullseq(.x, .y))
  )
})

test_that("geom_contour_filled() and stat_contour_filled() result in identical layer data", {
  p <- ggplot(faithfuld, aes(waiting, eruptions, z = density))
  p1 <- p + stat_contour_filled()
  p2 <- p + geom_contour_filled()
  expect_identical(get_layer_data(p1), get_layer_data(p2))
})

test_that("geom_contour() and stat_contour() result in identical layer data", {
  p <- ggplot(faithfuld, aes(waiting, eruptions, z = density))
  p1 <- p + stat_contour()
  p2 <- p + geom_contour()
  expect_identical(get_layer_data(p1), get_layer_data(p2))
})

test_that("contour pieces retain distinct integer groups when stacked", {
  grid <- expand.grid(x = 1:3, y = 1:3, series = c("a", "b"))
  grid$z <- grid$x + grid$y
  data <- rbind(
    transform(grid, panel = "all"),
    transform(grid[grid$series == "b", ], panel = "one")
  )
  p <- ggplot(data, aes(x, y, z = z, colour = series)) +
    facet_wrap(vars(panel))

  for (geom in list(geom_contour, geom_contour_filled)) {
    layer <- geom(breaks = c(2, 3.5, 4.5, 6), position = "stack")
    expect_no_warning(result <- get_layer_data(p + layer))
    expect_identical(result$group, as.integer(result$group))
    groups <- unique(result[c("group", "colour", "piece")])
    expect_gt(nrow(groups), 2)
    expect_identical(anyDuplicated(groups$group), 0L)
    expect_identical(anyDuplicated(groups[c("colour", "piece")]), 0L)
  }
})

test_that("basic stat_contour() plot builds", {
  p <- ggplot(faithfuld, aes(waiting, eruptions)) +
    geom_contour(aes(z = density, col = factor(after_stat(level))))

  # stat_contour() visual tests are unstable due to the
  # implementation in isoband
  expect_silent(ggplot_build(p))
})

test_that("basic stat_contour_filled() plot builds", {
  p <- ggplot(faithfuld, aes(waiting, eruptions)) +
    stat_contour_filled(aes(z = density))

  # stat_contour() visual tests are unstable due to the
  # implementation in isoband
  expect_silent(ggplot_build(p))
})

test_that("stat_contour() removes duplicated coordinates", {
  df <- data_frame0(
    x = c(1, 1, 2, 2, 1, 1, 2, 2),
    y = c(1, 2, 1, 2, 1, 2, 1, 2),
    z = c(1, 0, 0, 1, 1, 0, 0, 1),
    group = c(1, 1, 1, 1, 2, 2, 2, 2)
  )

  layer <- stat_contour()

  expect_silent(layer$stat$setup_data(df))
  expect_snapshot_warning(
    new <- layer$stat$setup_data(transform(df, group = 1))
  )
  expect_equal(new, df[1:4, ], ignore_attr = TRUE)
})

test_that("stat_contour() can infer rotations", {
  df <- data_frame0(
    x = c(0, 1, 2, 1),
    y = c(1, 2, 1, 0),
    z = c(1, 1, 2, 2)
  )

  ld <- layer_data(
    ggplot(df, aes(x, y, z = z)) + geom_contour(breaks = 1.5)
  )
  expect_equal(ld$x, c(1.5, 0.5))
  expect_equal(ld$y, c(1.5, 0.5))

  # Also for unordered data
  df <- df[c(1, 4, 2, 3), ]

  ld <- layer_data(
    ggplot(df, aes(x, y, z = z)) + geom_contour(breaks = 1.5)
  )

  expect_equal(ld$x, c(0.5, 1.5))
  expect_equal(ld$y, c(0.5, 1.5))
})
