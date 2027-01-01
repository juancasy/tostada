comb <- function(from, to, step, per, at) {
  sig <- seq(from, to, by = step)
  phase <- (sig - at + per / 2) %% per - per / 2
  data.frame(sig = sig, amp = as.numeric(abs(phase) < step / 2))
}

test_that("echelled folds the frequencies without other packages", {
  e <- echelled(data.frame(sig = c(10, 20.5, 31), amp = 3:1), 10)
  expect_equal(e$ech, c(0, 0.5, 1))
  expect_equal(echelled(data.frame(sig = 12), 10)$amp, 1)
  expect_error(echelled(data.frame(x = 1), 10), "sig")
  expect_error(echelled(data.frame(sig = 1), 0), "positive")
})

test_that("the collapsed diagram keeps the peak wherever the spectrum starts", {
  for (from in c(0, 200, 213.5)) {
    s <- comb(from, 1500, 0.5, 85, 30)
    e <- echelled(s, 85, collapse = TRUE)
    expect_equal(nrow(e), 170)
    expect_equal(e$ech[e$samp > 0], 30)
    expect_equal(sum(e$samp), sum(s$amp))
  }
})

test_that("the peak does not spread if per is not a multiple of the step", {
  s <- comb(0, 1000, 0.1, 20.05, 5)
  e <- echelled(s, 20.05, collapse = TRUE)
  expect_true(all(abs(e$ech[e$samp > 0] - 5) < 0.2))
  expect_equal(sum(e$samp), sum(s$amp))
})

test_that("lists of frequencies can be collapsed with a number of bins", {
  d <- data.frame(sig = c(100, 151, 199, 250), amp = c(1, 2, 3, 4))
  expect_error(echelled(d, 50, collapse = TRUE), "nbins")
  e <- echelled(d, 50, collapse = TRUE, nbins = 5)
  # 199 %% 50 = 49 is next to 0
  expect_equal(e$samp, c(10, 0, 0, 0, 0))
  expect_equal(echelled(d, 50, TRUE, "sa", nbins = 1)$samp, sum(d$sig * d$amp))
  expect_equal(echelled(d, 50, TRUE, "sa2", nbins = 1)$samp, sum((d$sig * d$amp)^2))
  expect_equal(max(echelled(d, 50, TRUE, norm = TRUE, nbins = 5)$samp), 1)
})
