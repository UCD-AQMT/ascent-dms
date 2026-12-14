# calc_dlogDp() ------------------------------------------------------------

test_that("calc_dlogDp returns same length as midpoints", {
  expect_length(calc_dlogDp(c(10, 100, 1000)), 3)
  expect_length(calc_dlogDp(10^seq(1, 3, by = 0.5)), 5)
})

test_that("calc_dlogDp returns all positive values", {
  result <- calc_dlogDp(c(10, 100, 1000))
  expect_gt(min(result), 0)
})

test_that("calc_dlogDp returns uniform widths for evenly log-spaced midpoints (1-decade)", {
  # 3 bins at 10, 100, 1000 nm -> each bin spans exactly 1 log10 decade
  result <- calc_dlogDp(c(10, 100, 1000))
  expect_equal(result, c(1, 1, 1))
})

test_that("calc_dlogDp returns uniform widths for evenly log-spaced midpoints (half-decade)", {
  result <- calc_dlogDp(10^seq(1, 3, by = 0.5))
  expect_equal(result, rep(0.5, 5))
})

test_that("calc_dlogDp bin widths sum to the full log10 range plus one bin width", {
  mids <- c(10, 100, 1000)
  result <- calc_dlogDp(mids)
  # Edges extend half a bin beyond the first and last midpoint on each side,
  # so the total span = log10(last/first) + avg_diff
  avg_diff <- mean(diff(log10(mids)))
  expected_total <- log10(1000 / 10) + avg_diff
  expect_equal(sum(result), expected_total)
})


# calc_W() -----------------------------------------------------------------

test_that("calc_W returns a vector of length nrow(dWdlogDp)", {
  dWdlogDp <- matrix(1, nrow = 3, ncol = 4)
  dlogDp   <- rep(1, 4)
  expect_length(calc_W(dWdlogDp, dlogDp), 3)
})

test_that("calc_W integrates uniform distribution over unit bins", {
  # Each bin width = 1; uniform concentration = 1 -> total = n_bins
  dWdlogDp <- matrix(1, nrow = 1, ncol = 3)
  dlogDp   <- c(1, 1, 1)
  expect_equal(calc_W(dWdlogDp, dlogDp), 3)
})

test_that("calc_W weights by bin width correctly", {
  # Concentration = 1 everywhere; bins of widths 0.5, 1.0, 0.5 -> total = 2
  dWdlogDp <- matrix(1, nrow = 1, ncol = 3)
  dlogDp   <- c(0.5, 1.0, 0.5)
  expect_equal(calc_W(dWdlogDp, dlogDp), 2)
})

test_that("calc_W handles multiple rows independently", {
  dWdlogDp <- matrix(c(1, 2, 1,
                        4, 0, 4), nrow = 2, byrow = TRUE)
  dlogDp <- c(1, 1, 1)
  expect_equal(calc_W(dWdlogDp, dlogDp), c(4, 8))
})

test_that("calc_W with impulse distribution returns concentration times bin width", {
  # All concentration in the middle bin (width 1.0)
  dWdlogDp <- matrix(c(0, 100, 0), nrow = 1)
  dlogDp   <- c(0.5, 1.0, 0.5)
  expect_equal(calc_W(dWdlogDp, dlogDp), 100)
})

test_that("calc_W returns zero for all-zero concentration", {
  dWdlogDp <- matrix(0, nrow = 2, ncol = 5)
  dlogDp   <- rep(0.5, 5)
  expect_equal(calc_W(dWdlogDp, dlogDp), c(0, 0))
})

test_that("calc_W applies bin widths per column for multiple rows with non-uniform widths", {
  # Widths must be applied across columns (one per size bin), not recycled
  # down the column-major storage of the matrix.
  dWdlogDp <- matrix(c(0, 1, 0,
                       0, 1, 0), nrow = 2, byrow = TRUE)
  dlogDp <- c(1, 2, 3)
  expect_equal(calc_W(dWdlogDp, dlogDp), c(2, 2))

  dWdlogDp <- matrix(c(1, 0, 0,
                       0, 0, 1), nrow = 2, byrow = TRUE)
  expect_equal(calc_W(dWdlogDp, dlogDp), c(1, 3))
})


# calc_dVdlogDp() ----------------------------------------------------------

test_that("calc_dVdlogDp returns a matrix with the same dimensions as the input", {
  dN <- matrix(1, nrow = 3, ncol = 4)
  res <- calc_dVdlogDp(dN, c(10, 20, 50, 100))
  expect_equal(dim(res), c(3, 4))
})

test_that("calc_dVdlogDp converts each bin to the volume of a sphere (um3)", {
  mids <- c(100, 1000)  # nm
  dN <- matrix(1, nrow = 1, ncol = 2)
  res <- calc_dVdlogDp(dN, mids)
  # (pi/6) * d^3 with d in um: 0.1 um and 1 um
  expect_equal(as.vector(res), c(pi / 6 * 0.1^3, pi / 6 * 1^3))
})

test_that("calc_dVdlogDp scales linearly with number concentration and keeps rows separate", {
  mids <- c(100, 1000)
  dN <- matrix(c(1, 1,
                 2, 0), nrow = 2, byrow = TRUE)
  res <- calc_dVdlogDp(dN, mids)
  expect_equal(res[2, 1], 2 * res[1, 1])
  expect_equal(res[2, 2], 0)
})


# calc_dMdlogDp() ----------------------------------------------------------

test_that("calc_dMdlogDp returns a matrix with the same dimensions as the input", {
  dN <- matrix(1, nrow = 3, ncol = 4)
  expect_equal(dim(calc_dMdlogDp(dN, c(10, 20, 50, 100))), c(3, 4))
})

test_that("calc_dMdlogDp computes sphere mass from density (default 1.4 g/cm3)", {
  mids <- c(100, 200)
  dN <- matrix(1, nrow = 1, ncol = 2)
  res <- calc_dMdlogDp(dN, mids)
  expect_equal(as.vector(res), 1.4 / 1e9 * pi / 6 * mids^3)
})

test_that("calc_dMdlogDp scales linearly with density", {
  mids <- c(100, 200)
  dN <- matrix(c(1, 2), nrow = 1)
  expect_equal(calc_dMdlogDp(dN, mids, density = 2.8),
               2 * calc_dMdlogDp(dN, mids, density = 1.4))
})

test_that("calc_dMdlogDp and calc_dVdlogDp are consistent (mass = volume * density)", {
  mids <- c(50, 150, 400)
  dN <- matrix(c(10, 20, 5,
                 1, 2, 3), nrow = 2, byrow = TRUE)
  dens <- 1.4
  # dV in um3/cm3 -> mass in ug/m3 requires density (g/cm3) * 1 (um3/cm3 * g/cm3 = ug/m3)
  expect_equal(calc_dMdlogDp(dN, mids, dens), calc_dVdlogDp(dN, mids) * dens)
})
