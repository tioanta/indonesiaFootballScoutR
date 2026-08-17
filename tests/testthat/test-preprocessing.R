test_that("parse_rupiah handles Mlyr, Jt and Rb suffixes", {
  expect_equal(parse_rupiah("Rp4,35Mlyr."), 4.35e9)
  expect_equal(parse_rupiah("Rp434,54Jt."), 434.54e6)
  expect_equal(parse_rupiah("Rp500Rb."), 500e3)
})

test_that("parse_rupiah returns NA for missing values", {
  expect_true(is.na(parse_rupiah("-")))
  expect_true(is.na(parse_rupiah("")))
  expect_true(is.na(parse_rupiah(NA)))
})

test_that("parse_rupiah is vectorised", {
  expect_equal(
    parse_rupiah(c("Rp4,35Mlyr.", "Rp434,54Jt.", "-")),
    c(4.35e9, 434.54e6, NA)
  )
})

test_that("parse_age extracts age from date strings", {
  expect_equal(parse_age("14 Mar 1994 (31)"), 31)
  expect_equal(parse_age("24 Mei 2006 (19)"), 19)
})

test_that("parse_age handles bare numbers and missing values", {
  expect_equal(parse_age("21"), 21)
  expect_true(is.na(parse_age("-")))
  expect_true(is.na(parse_age("Mar 1994")))
})

test_that("clean_player_db parses real Transfermarkt-style data", {
  df <- data.frame(
    name = c("Teja", "Fitrah", ""),
    age = c("14 Mar 1994 (31)", "24 Mei 2006 (19)", "1 Jan 2000 (25)"),
    market_value_est = c("Rp4,35Mlyr.", "Rp434,54Jt.", "-"),
    stringsAsFactors = FALSE
  )

  out <- clean_player_db(df)

  # Empty-name row dropped.
  expect_equal(nrow(out), 2)
  expect_equal(out$age, c(31, 19))
  expect_equal(out$market_value_est, c(4.35e9, 434.54e6))
})

test_that("clean_player_db errors on missing columns", {
  expect_error(
    clean_player_db(data.frame(name = "A")),
    "missing required column"
  )
  expect_error(clean_player_db("not a df"), "must be a data frame")
})
