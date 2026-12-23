context("Check plot() scale training and ggplot2 compatibility for broken objects")

test_that("plot.broken trains y scale and renders without warnings for default trans = I", {
  model <- lm(Sepal.Length ~ ., data = iris)
  br <- broken(model, iris[1, ])
  p <- plot(br)

  expect_s3_class(p, "gg")
  expect_silent(built <- ggplot2::ggplot_build(p))

  y_range <- ggplot2::layer_scales(p)$y$range$range
  expected_vals <- c(attr(br, "baseline"), attr(br, "baseline") + br$cummulative)
  expect_false(is.null(y_range))
  expect_lte(y_range[1], min(expected_vals))
  expect_gte(y_range[2], max(expected_vals))

  rect_layer <- ggplot2::layer_data(p, 2)
  expect_equal(nrow(rect_layer), length(br$variable))
  expect_true(all(rect_layer$xmin < rect_layer$xmax))
  expect_true(all(rect_layer$ymin != rect_layer$ymax))
})

test_that("plot.broken works with explicit trans = I, top_features, min_delta, and baseline", {
  model <- lm(Sepal.Length ~ ., data = iris)
  br <- broken(model, iris[1, ])

  for (p in list(
    plot(br, trans = I),
    plot(br, top_features = 2),
    plot(br, min_delta = 0.4),
    plot(broken(model, iris[1, ], baseline = "Intercept"))
  )) {
    expect_silent(ggplot2::ggplot_build(p))
    y_range <- ggplot2::layer_scales(p)$y$range$range
    expect_false(is.null(y_range))
    expect_gt(diff(y_range), 1)
  }
})

test_that("plot.broken works for glm with default trans = I and custom trans", {
  model_glm <- glm(factor(left) ~ ., data = breakDown::HR_data, family = "binomial")
  br_glm <- broken(model_glm, breakDown::HR_data[11, -7])

  p_default <- plot(br_glm)
  expect_silent(ggplot2::ggplot_build(p_default))
  y_range_default <- ggplot2::layer_scales(p_default)$y$range$range
  expect_false(is.null(y_range_default))
  expect_gt(diff(y_range_default), 1)

  p_prob <- plot(br_glm, trans = function(x) exp(x) / (1 + exp(x)))
  expect_silent(ggplot2::ggplot_build(p_prob))
  y_range_prob <- ggplot2::layer_scales(p_prob)$y$range$range
  expect_false(is.null(y_range_prob))
  expect_gte(y_range_prob[1], 0)
  expect_lte(y_range_prob[2], 1)
})
