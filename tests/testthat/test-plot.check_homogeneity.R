test_that("`plot.see_check_homogeneity()` works", {
  m_lm <<- lm(len ~ supp + dose, data = ToothGrowth)
  result <- performance::check_homogeneity(m_lm)

  expect_s3_class(plot(result), "gg")
})

test_that("`plot.see_check_homogeneity()` snapshot", {
  skip_on_cran()
  skip_if_not_installed("vdiffr")

  m <- lm(len ~ supp + dose, data = ToothGrowth)
  result <- performance::check_homogeneity(m)

  # the labels are placed with a random repel step
  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "plot.check_homogeneity",
    fig = plot(result),
    variant = snapshot_variant()
  )
})
