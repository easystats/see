skip_on_cran()
skip_if_not_installed("vdiffr")
# means_by_group() computes the intervals with emmeans if it is installed
skip_if_not_installed("emmeans")

test_that("datawizard means_by_group rendered correctly", {
  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "`plot.means_by_group()` works - 1",
    fig = plot(
      datawizard::means_by_group(
        iris$Sepal.Width,
        iris$Species
      )
    ),
    variant = snapshot_variant()
  )

  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "`plot.means_by_group()` works - 2",
    fig = plot(
      datawizard::means_by_group(
        iris$Sepal.Width,
        iris$Species
      ),
      title = "group means",
      ci = FALSE,
      caption = FALSE
    ),
    variant = snapshot_variant()
  )

  set.seed(123)
  vdiffr::expect_doppelganger(
    title = "`plot.means_by_group()` works - 3",
    fig = plot(
      datawizard::means_by_group(
        iris,
        c("Sepal.Width", "Petal.Width"),
        "Species"
      )
    ),
    variant = snapshot_variant()
  )
})
