test_that("dates in segment annotation work", {
  dt <- data.frame(
    month = as.POSIXct(c("2013-04-01", "2013-09-01"), tz = "UTC"),
    total = c(-10.3, 11.7)
  )

  p <- ggplot(dt, aes(month, total)) +
    geom_point() +
    annotate(
      "segment",
      x = as.POSIXct("2013-04-01"),
      xend = as.POSIXct("2013-07-01"),
      y = -10,
      yend = 10
    )

  expect_true(all(c("xend", "yend") %in% names(get_layer_data(p, 2))))
})

test_that("segment annotations transform with scales", {
  # Line should match data points
  df <- data_frame(x = c(1, 10), y = c(10, 1))
  plot <- ggplot(df, aes(x, y)) +
    geom_point() +
    annotate("segment", x = 1, y = 10, xend = 10, yend = 1, colour = "red") +
    scale_y_reverse(NULL, breaks = NULL) +
    scale_x_continuous(NULL, breaks = NULL)

  expect_doppelganger("line matches points", plot)
})

test_that("unsupported geoms signal a warning (#4719)", {
  expect_snapshot_warning(annotate("hline", yintercept = 0))
})

test_that("annotate() checks aesthetic lengths match", {
  expect_snapshot_error(annotate("point", 1:3, 1:3, fill = c('red', 'black')))
})

test_that("annotate() warns about `stat` or `position` arguments", {
  expect_snapshot_warning(
    annotate("point", 1:3, 1:3, stat = "density", position = "dodge")
  )
})

test_that("annotate() treats `group` as a per-observation aesthetic (#6862)", {
  df <- data_frame(foo = c(1, 2))
  p <- ggplot(df, aes(foo, foo)) +
    geom_point() +
    facet_wrap(~foo) +
    annotate("line", x = 1:2, y = 1:2, group = 1:2)

  expect_no_error(ld <- get_layer_data(p, 2))
  expect_equal(ld$group, rep(1:2, 2))
})

test_that("annotate() can select multiple facet panels", {
  df <- data.frame(x = 1:3, y = 1:3, panel = letters[1:3])
  p <- ggplot(df, aes(x, y)) +
    geom_point() +
    facet_wrap(vars(panel))

  for (layout in list(c(1L, 3L), c(1, 3))) {
    annotation <- annotate("point", x = 1:4, y = 5:8, layout = layout)
    ld <- get_layer_data(p + annotation, 2)
    expect_identical(as.integer(ld$PANEL), rep(c(1L, 3L), each = 4L))
    expect_equal(ld$x, rep(1:4, 2))
    expect_equal(ld$y, rep(5:8, 2))
  }
})
