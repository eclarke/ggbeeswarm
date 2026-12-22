with_null_pdf <- function(code) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  force(code)
}

test_that("geom_beeswarm handles single point with priority = 'density'", {
  df <- data.frame(x = 1, y = 1)

  for (method in c("swarm", "compactswarm")) {
    for (fast in c(TRUE, FALSE)) {
      p <- ggplot2::ggplot(df, ggplot2::aes(x = x, y = y)) +
        geom_beeswarm(method = method, priority = "density", fast = fast)
      built <- with_null_pdf(ggplot2::ggplot_build(p)$data[[1]])
      expect_equal(nrow(built), 1L)
      expect_equal(built$x, 1)
      expect_equal(built$y, 1)
    }
  }
})

test_that("geom_beeswarm handles single-point groups alongside multi-point groups", {
  df <- data.frame(
    x = c("A", "B", "B", "B", "B"),
    y = c(1, 2, 2, 2, 2)
  )
  p <- ggplot2::ggplot(df, ggplot2::aes(x = x, y = y)) +
    geom_beeswarm(priority = "density")
  built <- with_null_pdf(ggplot2::ggplot_build(p)$data[[1]])
  expect_equal(as.numeric(built$x[1]), 1)
  expect_gt(length(unique(built$x[-1])), 1L)
})

test_that("geom_beeswarm handles incomplete data with non-finite values", {
  df <- data.frame(
    x = c("A", "A", "B", "B"),
    y = c(1, NaN, 2, Inf)
  )

  for (pr in c("ascending", "density")) {
    p <- ggplot2::ggplot(df, ggplot2::aes(x = x, y = y, color = x)) +
      geom_beeswarm(priority = pr, na.rm = TRUE)
    built <- with_null_pdf(ggplot2::ggplot_build(p)$data[[1]])
    expect_equal(as.numeric(built$x[c(1, 3)]), c(1, 2))
    expect_true(all(is.na(built$x[c(2, 4)])))
    expect_s3_class(with_null_pdf(ggplot2::ggplotGrob(p)), "gtable")
  }

  p_hex <- ggplot2::ggplot(df, ggplot2::aes(x = x, y = y)) +
    geom_beeswarm(method = "hex", na.rm = TRUE)
  expect_s3_class(
    with_null_pdf(suppressWarnings(ggplot2::ggplotGrob(p_hex))),
    "gtable"
  )
})

test_that("geom_quasirandom handles incomplete data with non-finite values", {
  df <- data.frame(
    x = c("A", "A", "B", "B"),
    y = c(1, NaN, 2, Inf)
  )

  p <- ggplot2::ggplot(df, ggplot2::aes(x = x, y = y, color = x)) +
    geom_quasirandom()
  expect_warning(
    built <- with_null_pdf(ggplot2::ggplot_build(p)$data[[1]]),
    "Removed 2 rows containing non-finite"
  )
  expect_equal(nrow(built), 2L)
  expect_equal(as.numeric(built$x), c(1, 2))
  expect_equal(built$y, c(1, 2))

  p_silent <- ggplot2::ggplot(df, ggplot2::aes(x = x, y = y, color = x)) +
    geom_quasirandom(na.rm = TRUE)
  expect_silent(built_silent <- with_null_pdf(ggplot2::ggplot_build(p_silent)$data[[1]]))
  expect_equal(nrow(built_silent), 2L)

  p_horiz <- ggplot2::ggplot(df, ggplot2::aes(x = y, y = x, color = x)) +
    geom_quasirandom(na.rm = TRUE)
  built_horiz <- suppressMessages(
    with_null_pdf(ggplot2::ggplot_build(p_horiz)$data[[1]])
  )
  expect_equal(nrow(built_horiz), 2L)
  expect_equal(as.numeric(built_horiz$y), c(1, 2))
})
