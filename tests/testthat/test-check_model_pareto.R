test_that("check_model() plots Pareto k for brms models that are not converted", {
  skip_if_not_installed("performance", minimum_version = "0.16.0")
  skip_if_not_installed("brms")
  skip_if_not_installed("insight")
  skip_if_not_installed("curl")
  skip_if_not_installed("httr2")
  skip_if_offline()
  m <- insight::download_model("brms_ordinal_1")
  skip_if(is.null(m))

  out <- suppressMessages(suppressWarnings(performance::check_model(m, panel = FALSE)))
  skip_if(
    is.null(out$OUTLIERS) || !identical(attr(out$OUTLIERS, "method"), "pareto"),
    "performance does not return Pareto k for this model"
  )
  p <- plot(out)
  expect_true("OUTLIERS" %in% names(p))
  expect_s3_class(p$OUTLIERS, "ggplot")
  expect_identical(
    nrow(p$OUTLIERS$data),
    nrow(attr(out$OUTLIERS, "data"))
  )
  expect_equal(
    sum(p$OUTLIERS$data$Influential == "Influential"),
    sum(attr(out$OUTLIERS, "data")$Outlier_Pareto)
  )
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_error(print(p$OUTLIERS))
})
