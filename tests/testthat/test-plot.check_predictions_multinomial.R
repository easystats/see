test_that("plot.see_performance_pp_check() uses discrete styles for multinomial models", {
  skip_if_not_installed("performance")
  set.seed(123)
  d <- iris
  d$long <- as.numeric(d$Sepal.Length > 5.8)
  model <- glm(long ~ Petal.Width, data = d, family = binomial())
  out <- performance::check_predictions(model)

  # model info as for a multinomial model, e.g. from nnet::multinom()
  minfo <- attr(out, "model_info")
  minfo$is_bernoulli <- FALSE
  minfo$is_binomial <- FALSE
  minfo$is_multinomial <- TRUE
  attr(out, "model_info") <- minfo

  p <- plot(out, type = "discrete_interval")
  geoms <- vapply(p$layers, function(l) class(l$geom)[1], character(1))
  expect_true("GeomPointrange" %in% geoms)
  expect_false("GeomLine" %in% geoms)
})
