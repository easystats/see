skip_if_not_installed("metafor")
skip_if_not_installed("parameters")

meta_parameters <- function() {
  d <- data.frame(
    yi = c(-0.89, -1.59, -1.35, -1.44, -0.22, -0.79, -1.62, 0.01),
    vi = c(0.33, 0.19, 0.42, 0.02, 0.05, 0.01, 0.22, 0.004)
  )
  # embed the data in the call: model_parameters() cannot find a local `d`
  m <- eval(bquote(metafor::rma(yi, vi, data = .(d))))
  list(params = parameters::model_parameters(m), prediction = predict(m))
}

test_that("`show_diamond` draws the overall effect as a polygon", {
  res <- meta_parameters()
  p <- plot(res$params, show_diamond = TRUE)
  geoms <- vapply(p$layers, function(l) class(l$geom)[1], character(1))
  expect_true("GeomPolygon" %in% geoms)
  poly <- p$layers[[which(geoms == "GeomPolygon")]]$data
  overall <- res$params[res$params$Parameter == "Overall", ]
  expect_shape(poly, nrow = 4L)
  expect_equal(
    range(poly$x),
    c(overall$CI_low, overall$CI_high),
    tolerance = 1e-8
  )

  p_default <- plot(res$params)
  geoms_default <- vapply(p_default$layers, function(l) class(l$geom)[1], character(1))
  expect_false("GeomPolygon" %in% geoms_default)
})

test_that("`show_prediction_interval` draws the prediction interval", {
  res <- meta_parameters()
  params <- res$params
  params$PI_low <- NA_real_
  params$PI_high <- NA_real_
  params$PI_low[nrow(params)] <- res$prediction$pi.lb
  params$PI_high[nrow(params)] <- res$prediction$pi.ub
  p <- plot(params, show_diamond = TRUE, show_prediction_interval = TRUE)
  linetypes <- vapply(p$layers, function(l) l$aes_params$linetype %||% "", character(1))
  expect_true("dashed" %in% linetypes)
  expect_error(
    plot(res$params, show_prediction_interval = TRUE),
    "PI_low"
  )
})
