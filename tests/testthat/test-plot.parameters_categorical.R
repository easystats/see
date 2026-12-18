test_that("categorical brms fixed effects have response facets with older parameters", {
  raw <- c("b_mu4_Intercept", "b_mu5_Intercept", "b_mu4_mu4_rate4", "b_mu5_mu4_rate4")
  cleaned <- c("(Intercept)", "(Intercept)", "mu4_rate4", "mu4_rate4")
  x <- structure(
    data.frame(
      Parameter = raw,
      Median = c(-2, -1, 0.5, 1),
      CI = 0.95,
      CI_low = c(-3, -2, 0, 0.5),
      CI_high = c(-1, 0, 1, 1.5)
    ),
    class = c("parameters_model", "see_parameters_model", "describe_posterior", "data.frame"),
    model_class = "brmsfit",
    ordinal_model = TRUE,
    effects = "fixed",
    cleaned_parameters = cleaned,
    coefficient_name = "Log-Odds"
  )

  p <- plot(x, show_intercept = TRUE)
  expect_s3_class(p$facet, "FacetWrap")
  expect_setequal(as.character(p$data$Response), c("4", "5"))
  expect_setequal(as.character(p$data$Parameter), c("(Intercept)", "mu4_rate4"))
  expect_false("Parameter_raw" %in% names(p$data))
  expect_identical(p$data$Response[match(x$Median, p$data$Coefficient)], rep(c("4", "5"), 2))

  x$Response <- rep(c("Low", "High"), 2)
  p <- plot(x, show_intercept = TRUE)
  expect_setequal(p$data$Response, c("Low", "High"))

  x$Response <- NULL
  attr(x, "ordinal_model") <- FALSE
  p <- plot(x, show_intercept = TRUE)
  expect_s3_class(p$facet, "FacetNull")
  expect_false("Response" %in% names(p$data))
})
