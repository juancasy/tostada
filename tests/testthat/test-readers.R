sample_file <- function(name) system.file("extdata", name, package = "tostada")
text_file <- function(...) {
  f <- tempfile()
  writeLines(c(...), f)
  f
}

test_that("read_filou reads the header by name in every version", {
  a <- read_filou(sample_file("filou_rotating.frq"))
  expect_equal(nrow(a), 452)
  expect_equal(attr(a, "mass"), 1.52554724)
  expect_equal(attr(a, "nshell"), 3039)
  expect_equal(attr(a, "ncoup"), 75)

  # this file has no rotation block
  expect_no_warning(b <- read_filou(sample_file("filou_v326.frq")))
  expect_equal(b$sig[1], 155.826217)
  expect_equal(range(b$n[b$l == 0]), c(1, sum(b$l == 0)))
  expect_equal(attr(b, "gmr3"), 7.53982e-08)
  expect_equal(attr(b, "numin"), 134.1641)
  expect_equal(attr(b, "vais"), 654.6359)
  expect_null(attr(b, "nurots"))
})

test_that("the output of every reader can be used with l_sep", {
  for (f in list(read_gyre(sample_file("gyre_sun.txt")),
                 read_losc(sample_file("losc_sun.txt")))) {
    expect_gt(l_sep(f, L = 0), 130)
    expect_lt(l_sep(f, L = 0), 145)
  }
  expect_gt(l_sep(read_adipls(sample_file("adipls.fobs")), L = 0), 0)
})

test_that("read_graco finds the data and the header", {
  modes <- c("0 1 12.68 163.97 0.0705 0.0325 1 0", "0 2 21.19 211.96 0.0546 0.0251 2 0")
  names <- "L Mode Omega2 muHz Period Q NP NG"
  for (top in c("Model =m240.osc", "Model = m240.osc")) {
    f <- text_file(top, " ", "Mass =2.4", "log Teff =3.99", "log g =4.11", " ", names, modes)
    g <- read_graco(f, header = TRUE)
    expect_equal(g$sig, c(163.97, 211.96))
    expect_equal(attributes(g)[c("model", "mass", "logteff", "logg")],
                 list(model = "m240.osc", mass = 2.4, logteff = 3.99, logg = 4.11))
  }
  expect_equal(nrow(read_graco(text_file(names, modes))), 2)
  expect_equal(nrow(read_graco(text_file(modes))), 2)
})

test_that("read_sigspec has a default type and does not lose the first line", {
  rows <- c("2.5 30.1 0.11 1.2 0.5 0.4 30.1", "4.7 20.0 0.09 0.3 0.4 0.3 50.1")
  expect_equal(read_sigspec(text_file(rows))$f, c(2.5, 4.7))
  expect_equal(read_sigspec(text_file("freq sig amp ph rms pps csig", rows))$f, c(2.5, 4.7))
  tracks <- text_file("2.5 0.11 1.2", "2.5 0.12 1.1")
  expect_named(read_sigspec(tracks, "mstracks"), c("f", "amp", "phase"))
  expect_equal(nrow(read_sigspec(tracks, "mstrack")), 2)
  expect_error(read_sigspec(tracks, "other"))
})

test_that("the CoRoT table keeps dates, numbers and header", {
  fits <- list(col = list(c("2007-02-03", "2007-02-04"), c(1.5, 2.5)),
               colNames = c("DATE", "WHITEFLUX"),
               header = c("CORONTID=                  123", "COMMENT = text",
                          "HISTORY something", "NOTE    = 'a=b'", "END"))
  d <- tostada:::corot_table(fits)
  expect_equal(d$WHITEFLUX, c(1.5, 2.5))
  expect_equal(d$DATE[2], "2007-02-04")
  expect_equal(as.numeric(attr(d, "CORONTID")), 123)
  expect_equal(trimws(attr(d, "NOTE")), "'a=b'")
})

test_that("metalz inverts itself and rejects impossible values", {
  a <- metalz(0.1)
  expect_equal(sum(a[1:3]), 1)
  expect_equal(metalz(a[3], z = TRUE), a, tolerance = 1e-6)
  expect_error(metalz(-1, z = TRUE), ">0")
  expect_error(metalz(0.5, z = TRUE), "hydrogen")
})
