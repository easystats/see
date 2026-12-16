skip_if_not_installed("performance")
skip_if_not_installed("ggrepel")

# data of the layer with the threshold lines
threshold_bounds <- function(p) {
  is_line <- vapply(p$layers, function(l) inherits(l$geom, "GeomSegment"), logical(1))
  expect_identical(sum(is_line), 1L)
  p$layers[[which(is_line)]]$data
}

# rows outside the lower or upper bound of `method` in at least one variable
rows_outside_bounds <- function(p, method) {
  b <- threshold_bounds(p)
  b <- b[startsWith(as.character(b$Method), paste0(method, " (")), ]
  expect_gt(nrow(b), 0)
  lower <- b[b$Side == "Lower", ]
  upper <- b[b$Side == "Upper", ]
  key <- paste(p$data$Variable, p$data$Group)
  below <- p$data$Value < lower$Bound[match(key, paste(lower$Variable, lower$Group))]
  above <- p$data$Value > upper$Bound[match(key, paste(upper$Variable, upper$Group))]
  sort(unique(p$data$Row[below | above]))
}

test_that("type = 'violin' shows univariate outliers with labels", {
  d <- rbind(mtcars[1:4], 42, 55)
  d$ID <- paste0("r", seq_len(nrow(d)))
  x <- performance::check_outliers(d, method = "zscore_robust", ID = "ID")
  p <- plot(x, type = "violin")
  expect_s3_class(p, "ggplot")
  expect_identical(levels(p$data$Variable), c("mpg", "cyl", "disp", "hp"))
  # one row per variable and observation
  expect_length(p$data$Row, nrow(d) * 4L)
  out <- p$data[p$data$Outlier, ]
  expect_identical(
    sort(unique(out$Label)),
    sort(unique(unlist(lapply(attr(x, "outlier_var")$zscore_robust, `[[`, "ID"))))
  )
  expect_true(any(vapply(p$layers, function(l) inherits(l$geom, "GeomTextRepel"), logical(1))))
  expect_false(any(vapply(
    plot(x, type = "violin", show_labels = FALSE)$layers,
    function(l) inherits(l$geom, "GeomTextRepel"),
    logical(1)
  )))
})

test_that("type = 'violin' uses row numbers without ID and accepts vectors", {
  d <- rbind(mtcars[1:4], 42, 55)
  p <- plot(performance::check_outliers(d$mpg, method = "zscore"), type = "violin")
  expect_s3_class(p, "ggplot")
  expect_identical(sort(p$data$Label[p$data$Outlier]), "34")
})

test_that("type = 'violin' flags outliers of several univariate methods", {
  d <- rbind(mtcars[1:4], 42, 55)
  p <- plot(
    performance::check_outliers(d, method = c("zscore", "iqr")),
    type = "violin"
  )
  expect_true(all(c(33, 34) %in% p$data$Row[p$data$Outlier]))
})

test_that("type = 'violin' groups grouped data frames", {
  d <- rbind(mtcars[1:4], 42, 55)
  d$g <- rep_len(c("a", "b"), nrow(d))
  x <- performance::check_outliers(
    datawizard::data_group(d, "g"),
    method = "zscore"
  )
  p <- plot(x, type = "violin")
  expect_identical(levels(p$data$Group), c("a", "b"))
  expect_identical(p$labels$x, "g")
  # row 33 is in group a and row 34 in group b
  out <- p$data[p$data$Outlier, ]
  expect_identical(unique(out$Group[out$Row == 33]), factor("a", levels = c("a", "b")))
  expect_identical(unique(out$Group[out$Row == 34]), factor("b", levels = c("a", "b")))
})

test_that("type = 'violin' draws bounds that reproduce the classification", {
  d <- rbind(mtcars[1:4], 42, 55)
  methods <- c(
    zscore = "Outlier_Zscore",
    zscore_robust = "Outlier_Zscore_robust",
    iqr = "Outlier_IQR",
    ci = "Outlier_ci",
    eti = "Outlier_eti",
    hdi = "Outlier_hdi"
  )
  for (m in names(methods)) {
    # the default level of 0.999 is too large for the HDI of 34 observations
    x <- performance::check_outliers(
      d,
      method = m,
      threshold = if (m == "hdi") list(hdi = 0.95) else NULL
    )
    p <- plot(x, type = "violin")
    # two lines (lower, upper) for each variable
    expect_identical(nrow(threshold_bounds(p)), 8L, info = m)
    expect_identical(
      rows_outside_bounds(p, m),
      which(attr(x, "data")[[methods[[m]]]] == 1),
      info = m
    )
  }
})

test_that("type = 'violin' labels the threshold of each method in the legend", {
  d <- rbind(mtcars[1:4], 42, 55)
  x <- performance::check_outliers(d, method = c("zscore_robust", "iqr"))
  p <- plot(x, type = "violin")
  b <- threshold_bounds(p)
  expect_identical(levels(b$Method), c("zscore_robust (3.291)", "iqr (1.7)"))
  built <- ggplot2::ggplot_build(p)
  line_data <- built$data[[which(vapply(
    p$layers,
    function(l) inherits(l$geom, "GeomSegment"),
    logical(1)
  ))]]
  expect_length(unique(line_data$linetype), 2L)
  expect_identical(
    built$plot$scales$get_scales("linetype")$get_labels(),
    c("zscore_robust (3.291)", "iqr (1.7)")
  )
  # each method flags its own rows
  expect_identical(
    rows_outside_bounds(p, "zscore_robust"),
    which(attr(x, "data")$Outlier_Zscore_robust == 1)
  )
  expect_identical(
    rows_outside_bounds(p, "iqr"),
    which(attr(x, "data")$Outlier_IQR == 1)
  )
  # the bounds depend on the method
  expect_false(isTRUE(all.equal(
    b$Bound[b$Method == "iqr (1.7)"],
    b$Bound[b$Method == "zscore_robust (3.291)"]
  )))
})

test_that("type = 'violin' uses custom thresholds in the bounds", {
  d <- rbind(mtcars[1:4], 42, 55)
  x <- performance::check_outliers(
    d,
    method = c("zscore", "iqr"),
    threshold = list(zscore = 2, iqr = 1)
  )
  p <- plot(x, type = "violin")
  expect_identical(levels(threshold_bounds(p)$Method), c("zscore (2)", "iqr (1)"))
  expect_identical(
    rows_outside_bounds(p, "zscore"),
    which(attr(x, "data")$Outlier_Zscore == 1)
  )
  expect_identical(
    rows_outside_bounds(p, "iqr"),
    which(attr(x, "data")$Outlier_IQR == 1)
  )
})

test_that("type = 'violin' draws bounds of each group for grouped data", {
  d <- rbind(mtcars[1:4], 42, 55)
  d$g <- rep_len(c("a", "b"), nrow(d))
  x <- performance::check_outliers(
    datawizard::data_group(d, "g"),
    method = c("zscore", "iqr")
  )
  p <- plot(x, type = "violin")
  b <- threshold_bounds(p)
  # 2 methods, 4 variables, 2 groups and 2 sides
  expect_length(b$Bound, 32L)
  # the bounds differ between groups
  zs <- b[b$Method == "zscore (3.291)" & b$Variable == "mpg" & b$Side == "Upper", ]
  expect_identical(as.character(zs$Group), c("a", "b"))
  expect_false(isTRUE(all.equal(zs$Bound[1], zs$Bound[2])))
  # the rows outside the bounds of a group are the rows that check_outliers()
  # flags when it is run on the data of this group
  columns <- c(zscore = "Outlier_Zscore", iqr = "Outlier_IQR")
  for (m_name in names(columns)) {
    m <- columns[[m_name]]
    expected <- unlist(lapply(c("a", "b"), function(g) {
      rows <- which(d$g == g)
      y <- performance::check_outliers(d[rows, 1:4], method = m_name)
      rows[attr(y, "data")[[m]] == 1]
    }))
    expect_identical(rows_outside_bounds(p, m_name), sort(expected), info = m_name)
  }
})

test_that("type = 'violin' errors for multivariate methods", {
  expect_error(
    plot(
      performance::check_outliers(mtcars[1:4], method = "mahalanobis"),
      type = "violin"
    ),
    regex = "univariate"
  )
})
