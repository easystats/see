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

# Variant for plot snapshots that differ between operating systems. Linux
# snapshots live in `_snaps/linux/`, all others in `_snaps/windows`. Calling one
# `expect_doppelganger()` per plot with this variant keeps the snapshot names
# the same on every OS, so a local test run does not delete the snapshots of
# the other OS.
snapshot_variant <- function() {
  switch(Sys.info()[["sysname"]], Linux = "linux", Windows = "windows", "mac")
}
