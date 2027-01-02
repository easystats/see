test_that("scatmat() returns a patchwork with n x n panels", {
  skip_if_not_installed("patchwork")
  p <- scatmat(iris, columns = 1:3)
  expect_s3_class(p, "patchwork")
  expect_length(p$patches$plots, 8L)
  p <- scatmat(iris, group = "Species")
  expect_s3_class(p, "patchwork")
  expect_length(p$patches$plots, 15L)
  expect_s3_class(scatmat(mtcars[1:3], method = "spearman"), "patchwork")
})

test_that("scatmat() shows the correlation in the upper triangle", {
  skip_if_not_installed("patchwork")
  p <- scatmat(mtcars, columns = c("mpg", "wt"))
  d <- p$patches$plots[[1]]
  upper <- p[[2]]$data
  expect_identical(upper$label, insight::format_value(cor(mtcars$mpg, mtcars$wt)))
  expect_s3_class(d, "gg")
})

test_that("scatmat() checks its arguments", {
  expect_error(scatmat(iris, columns = c("Species", "Sepal.Length")), "numeric")
  expect_error(scatmat(iris, columns = "Sepal.Length"), "at least two")
  expect_error(scatmat(iris, group = "foo"), "group")
})
