sample_file <- function(name) system.file("extdata", name, package = "tostada")
filou <- function() read_filou(sample_file("filou_rotating.frq"))

test_that("l_sep does not depend on the order of the modes", {
  m <- filou()
  set.seed(1)
  shuffled <- m[sample(nrow(m)), ]
  for (L in 0:2) expect_equal(l_sep(shuffled, L = L), l_sep(m, L = L))
  expect_equal(l_sep(shuffled), mean(sapply(0:3, function(x) l_sep(m, L = x))))
  expect_equal(l_sep(m, L = 0, n_inf = 2, n_sup = 12), 85.22915, tolerance = 1e-6)
})

test_that("a missing mode does not produce a double spacing", {
  m <- data.frame(n = 1:8, l = 0, sig = 50 * (1:8))
  expect_equal(l_sep(m[-4, ], L = 0, vector = TRUE), rep(50, 5))
})

test_that("l_sep gives the same criterion with and without the column m", {
  m <- filou()
  m0 <- m[m$m == 0, ]
  expect_equal(l_sep(m0[names(m0) != "m"]), l_sep(m))
})

test_that("l_sep complains about a degree that is not in the model", {
  expect_error(l_sep(filou(), L = 7), "l = 7")
})

test_that("s_sep pairs modes by n and uses m = 0", {
  m <- filou()
  nu <- function(n, l) m$sig[m$n == n & m$l == l & m$m == 0]
  s <- s_sep(m, 0)
  expect_equal(s[1:5], sapply(1:5, function(n) nu(n, 0) - nu(n - 1, 2)))
  # without the first l = 2 mode, the other pairs must not shift
  cut <- m[!(m$l == 2 & m$n == 0), ]
  expect_equal(s_sep(cut, 0), s[-1])
  expect_error(s_sep(m[m$l < 2, ], 0), "l = 2")
})

test_that("the ranges are returned visibly", {
  m <- filou()
  expect_equal(n_range(m), c(1, 27))
  expect_equal(nl_range(m), c(0, 3, 1, 27))
  expect_true(withVisible(n_range(m))$visible)
  gap <- data.frame(l = 0, n = c(1, 2, 5, 6, 7))
  expect_equal(n_maxmin(gap), 1)
  expect_equal(n_maxmin(gap, mono = TRUE), 5)
})
