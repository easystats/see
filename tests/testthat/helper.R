# commonly utilized models
if (
  suppressPackageStartupMessages(require(
    "rstanarm",
    warn.conflicts = FALSE,
    character.only = TRUE
  ))
) {
  m_rstan <<- suppressWarnings(
    rstanarm::stan_glm(
      Sepal.Length ~ Petal.Width * Species,
      data = datasets::iris,
      refresh = 0
    )
  )
}

# model shared by many tests, fitted anew in each call so that tests stay
# independent of each other
lm_mtcars <- function() {
  stats::lm(mpg ~ wt + cyl + gear + disp, data = datasets::mtcars)
}

# iris in long format: one row per species and measured variable
iris_long <- data.frame(
  Species = rep(datasets::iris$Species, times = 4),
  variable = rep(names(datasets::iris)[1:4], each = nrow(datasets::iris)),
  values = unlist(datasets::iris[1:4], use.names = FALSE)
)

# three groups with 20 values each, on an axis with a resolution of 10; call
# `set.seed()` before to get the same values
data_spaced_x <- function() {
  data.frame(x = rep(c(10, 20, 30), each = 20), y = stats::rnorm(60))
}

# three beams between the levels "a", "b", and "c"
data_beams <- function() {
  data.frame(
    x = factor(c("a", "a", "b"), levels = c("a", "b", "c")),
    y = c(1, 1, 2),
    xend = factor(c("b", "c", "c"), levels = c("a", "b", "c")),
    ymin = c(0, 4, 1),
    ymax = c(3, 2, 5)
  )
}

# binomial counts out of 20 trials, with a logit-linear effect of x; call
# `set.seed()` before to get the same values
data_binomial_counts <- function(n = 600, size = 20) {
  x <- stats::runif(n, -3, 3)
  d <- data.frame(
    x = x,
    y = stats::rbinom(n, size, stats::plogis(-0.5 + 1.2 * x))
  )
  d$f <- size - d$y
  d
}

# mtcars with `cyl` as a factor (`cyl = TRUE`, or labels for its levels) and
# `am` as a factor with the levels "auto" and "manual"
mtcars_factors <- function(cyl = FALSE, am = FALSE) {
  d <- datasets::mtcars
  if (!isFALSE(cyl)) {
    d$cyl <- if (isTRUE(cyl)) factor(d$cyl) else factor(d$cyl, labels = cyl)
  }
  if (am) {
    d$am <- factor(d$am, labels = c("auto", "manual"))
  }
  d
}

lm_mpg_am <- function() {
  stats::lm(mpg ~ factor(am), data = datasets::mtcars)
}

lm_mpg_am_vs <- function() {
  stats::lm(mpg ~ factor(am) * factor(vs), data = datasets::mtcars)
}

lm_iris_width <- function() {
  stats::lm(Sepal.Width ~ Species, data = datasets::iris)
}

# the four models of the Bayes factor tests: the null model and three models
# of `qsec`
lm_qsec <- function() {
  list(
    null = stats::lm(qsec ~ 1, data = datasets::mtcars),
    drat = stats::lm(qsec ~ drat, data = datasets::mtcars),
    wt = stats::lm(qsec ~ wt, data = datasets::mtcars),
    both = stats::lm(qsec ~ drat + wt, data = datasets::mtcars)
  )
}

lm_qol <- function() {
  data(qol_cancer, package = "parameters", envir = environment())
  stats::lm(QoL ~ time + age + education, data = qol_cancer)
}

glmm_salamanders <- function() {
  data(Salamanders, package = "glmmTMB", envir = environment())
  glmmTMB::glmmTMB(
    count ~ mined + cover + (1 | site),
    zi = ~mined,
    family = poisson,
    data = Salamanders
  )
}

# Variant for plot snapshots that differ between operating systems. Linux
# snapshots live in `_snaps/linux/`, all others in `_snaps/windows`. Calling one
# `expect_doppelganger()` per plot with this variant keeps the snapshot names
# the same on every OS, so a local test run does not delete the snapshots of
# the other OS.
snapshot_variant <- function() {
  switch(Sys.info()[["sysname"]], Linux = "linux", Windows = "windows", "mac")
}
