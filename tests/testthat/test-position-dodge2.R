test_that("find_x_overlaps identifies overlapping groups", {
  df1 <- data_frame(
    xmin = c(1, 3, 6, 11, 13),
    xmax = c(5, 7, 9, 15, 16)
  )

  df2 <- data_frame(
    xmin = c(0.85, 0.80, 1.90, 1.90, 2.80),
    xmax = c(1.15, 1.20, 2.10, 2.05, 3.20)
  )

  expect_equal(find_x_overlaps(df1), c(1, 1, 1, 2, 2))
  expect_equal(find_x_overlaps(df2), c(1, 1, 2, 2, 3))
})

test_that("single element is rescaled based on n", {
  df <- data_frame(xmin = 1, xmax = 2)
  out <- pos_dodge2(df, n = 2)
  expect_equal(out$xmax - out$xmin, 0.5)
})

test_that("rectangles are dodged", {
  df <- data_frame(
    xmin = c(1, 3, 6, 11, 13),
    xmax = c(5, 7, 9, 15, 16),
    ymin = c(1, 1, 5, 2, 2),
    ymax = c(3, 4, 8, 6, 7),
    fill = c("a", "b", "c", "a", "b")
  )

  p <- ggplot(df, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax)) +
    geom_rect(aes(fill = fill), position = "dodge2", alpha = 0.8)

  expect_false(any(duplicated(find_x_overlaps(get_layer_data(p)))))
})

test_that("groups with multiple rows are dodged", {
  n_per_group <- function(x, g) {
    vapply(split(x, g), vec_unique_count, integer(1), USE.NAMES = FALSE)
  }

  p <- ggplot(
    data_frame(
      x = "x",
      y = 1:6,
      g = rep(LETTERS[1:3], 3:1)
    ),
    aes(x, y, colour = g)
  )

  singles <- get_layer_data(
    p + geom_point(position = position_dodge2(width = 1, group.row = "single"))
  )

  expect_equal(n_per_group(singles$x, singles$group), 3:1)

  multi <- get_layer_data(
    p + geom_point(position = position_dodge2(width = 1, group.row = "many"))
  )

  expect_all_equal(n_per_group(multi$x, multi$group), 1)

  dodge <- position_dodge2(
    width = 1,
    group.row = "many",
    reverse = TRUE,
    preserve = "single"
  )
  reversed <- get_layer_data(p + geom_point(position = dodge))
  expect_equal(as.numeric(reversed$x), rep(c(4 / 3, 1, 2 / 3), 3:1))
})

test_that("dodged violins follow reordered discrete limits", {
  df <- data_frame(x = rep(c("a", "b"), each = 3), y = c(1:3, 11:13))
  p <- ggplot(df, aes(x, y)) +
    geom_violin(position = position_dodge2(group.row = "many")) +
    scale_x_discrete(limits = c("b", "a"))

  data <- get_layer_data(p)
  expect_equal(as.numeric(data$x), ifelse(data$y < 10, 2, 1))
  expect_doppelganger("reordered violins", p)
})

test_that("cols at the same x position are dodged", {
  df <- data_frame(
    x = c("a", "a", "b"),
    n = c(1, 5, 10)
  )

  p <- ggplot(df, aes(1, n, fill = x)) +
    geom_col(position = "dodge2", alpha = 0.5)

  expect_false(any(duplicated(find_x_overlaps(get_layer_data(p)))))
})

test_that("padding argument controls space between elements", {
  df <- data_frame(value = 1:3, group = c("a", "a", "b"))

  p1 <- ggplot(df, aes(1, value, fill = group)) +
    geom_boxplot(position = position_dodge2(padding = 0))
  p2 <- ggplot(df, aes(1, value, fill = group)) +
    geom_boxplot(position = position_dodge2(padding = 0.1))

  d1 <- get_layer_data(p1)
  d2 <- get_layer_data(p2)

  gaps <- function(df) {
    gap <- vector()
    for (i in 2:nrow(df)) {
      gap[i - 1] <- df$xmin[i] - df$xmax[i - 1]
    }
    gap
  }

  expect_equal(gaps(d1), 0)
  expect_equal(gaps(d2), 0.0375)
})

test_that("boxes in facetted plots keep the correct width", {
  df <- data_frame(
    value = 1:12,
    group = rep(c("a", "b", "c"), each = 4L),
    subgroup = rep(c("A", "B"), times = 6L)
  )

  p <- ggplot(df, aes(subgroup, value)) +
    facet_wrap(~group) +
    geom_boxplot()

  d <- get_layer_data(p)

  expect_true(all(d$xmax - d$xmin == 0.75))
})

test_that("width of groups is computed per facet", {
  df <- data_frame(
    g1 = c("x", "x", "y", "y", "y"),
    g2 = c("a", "b", "a", "b", "c"),
    y = c(1, 2, 3, 4, 3)
  )

  p <- ggplot(df, aes("x", y, fill = g2)) +
    geom_col(position = position_dodge2(preserve = "single")) +
    facet_wrap(vars(g1))

  d <- get_layer_data(p)
  width <- d$xmax - d$xmin

  expect_true(all(width == (0.9 / 3) * 0.9))
})

test_that("NA values are given their own group", {
  df <- data.frame(
    xmin = c(1, 2, NA, NA),
    xmax = c(1, 2, NA, NA)
  )
  expect_equal(find_x_overlaps(df), seq_len(4))
})

test_that("groups are different when two blocks have externall touching point", {
  df1 <- data.frame(
    xmin = c(0.5, 1.5),
    xmax = c(1.5, 2.5)
  )
  expect_equal(find_x_overlaps(df1), seq_len(2))
})

test_that("overlaps are identified correctly", {
  df <- data.frame(
    xmin = c(1, 2, 3, 5),
    xmax = c(4, 3, 4, 6)
  )
  expect_equal(find_x_overlaps(df), c(1, 1, 1, 2))
})
