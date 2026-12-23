# Regression tests for C-PASS window assignment and cycle-day coding
# (inst/shiny/cpass_helpers.R, issue #5).

cpass_helpers_path <- testthat::test_path("..", "..", "inst", "shiny", "cpass_helpers.R")
if (!file.exists(cpass_helpers_path)) {
  cpass_helpers_path <- system.file("shiny", "cpass_helpers.R", package = "menstrualcycleR")
}
cpass_env <- new.env(parent = globalenv())
source(cpass_helpers_path, local = cpass_env)

add_cpass_count <- cpass_env$add_cpass_count
cycleCount <- cpass_env$cycleCount

test_that("add_cpass_count does not duplicate rows when two onsets are 14 days apart", {
  df <- data.frame(
    id = 1,
    date = as.Date("2024-01-01") + 0:29,
    menses = as.integer((0:29) %in% c(4, 18))
  )

  out <- add_cpass_count(df)
  out$day <- cycleCount(out$menses, out$date)

  expect_equal(nrow(out), nrow(df))
  expect_equal(anyDuplicated(out[, c("id", "date")]), 0L)

  # Every assigned cycle row has a valid C-PASS day (no dead boundary width)
  assigned <- !is.na(out$cpass_count)
  expect_true(all(!is.na(out$day[assigned])))
  expect_true(all(out$day[assigned] %in% c(-7:-1, 1:10)))
  expect_true(all(is.na(out$day[!assigned])))

  # Exact tie at midpoint 2024-01-12 (+7 from Jan 5, -7 from Jan 19) resolves
  # deterministically to cycle 1 day 8, leaving cycle 2 with -6..-1 and 1..10.
  expect_equal(out$cpass_count[out$date == as.Date("2024-01-12")], 1)
  expect_equal(out$day[out$date == as.Date("2024-01-12")], 8)
  expect_equal(out$cpass_count[out$date == as.Date("2024-01-13")], 2)
  expect_equal(out$day[out$date == as.Date("2024-01-13")], -6)
})

test_that("16-day cycles preserve one row per (id, date) and consistent pre/post day coding", {
  df <- data.frame(
    id = 1,
    date = as.Date("2024-01-01") + 0:63,
    menses = as.integer((0:63) %in% c(0, 16, 32, 48))
  )

  out <- add_cpass_count(df)
  out$day <- cycleCount(out$menses, out$date)

  expect_equal(nrow(out), nrow(df))
  expect_equal(anyDuplicated(out[, c("id", "date")]), 0L)

  # Previously duplicated/dropped boundary dates around Jan 9-11
  expect_equal(out$cpass_count[out$date == as.Date("2024-01-09")], 1)
  expect_equal(out$day[out$date == as.Date("2024-01-09")], 9)
  expect_equal(out$cpass_count[out$date == as.Date("2024-01-10")], 2)
  expect_equal(out$day[out$date == as.Date("2024-01-10")], -7)
  expect_equal(out$cpass_count[out$date == as.Date("2024-01-11")], 2)
  expect_equal(out$day[out$date == as.Date("2024-01-11")], -6)

  # Cycle 2 retains both premenstrual (-7..-1) and postmenstrual (4..9) days
  c2_days <- out$day[!is.na(out$cpass_count) & out$cpass_count == 2]
  expect_true(all((-7:-1) %in% c2_days))
  expect_true(all((4:9) %in% c2_days))

  # Cycle assignment and day coding agree with exact calendar offset to onset
  onsets <- df$date[df$menses == 1]
  for (idx in which(!is.na(out$cpass_count))) {
    cyc <- out$cpass_count[idx]
    diff_days <- as.numeric(out$date[idx] - onsets[cyc])
    expected_day <- if (diff_days >= 0) diff_days + 1 else diff_days
    expect_equal(out$day[idx], expected_day)
  }
})

test_that("18-day inter-onset interval has no boundary collision or dead day -8", {
  df <- data.frame(
    id = 1,
    date = as.Date("2024-01-01") + 0:34,
    menses = as.integer((0:34) %in% c(0, 18))
  )

  out <- add_cpass_count(df)
  out$day <- cycleCount(out$menses, out$date)

  expect_equal(nrow(out), nrow(df))
  expect_equal(out$cpass_count[out$date == as.Date("2024-01-10")], 1)
  expect_equal(out$day[out$date == as.Date("2024-01-10")], 10)
  expect_true(is.na(out$cpass_count[out$date == as.Date("2024-01-11")]))
  expect_true(is.na(out$day[out$date == as.Date("2024-01-11")]))
  expect_equal(out$cpass_count[out$date == as.Date("2024-01-12")], 2)
  expect_equal(out$day[out$date == as.Date("2024-01-12")], -7)
})

test_that("cycleCount is independent of row multiplicity and missing calendar days", {
  base <- data.frame(
    date = as.Date("2024-01-01") + 0:29,
    menses = as.integer((0:29) %in% c(9, 25))
  )
  expected <- cycleCount(base$menses, base$date)

  # Duplicate rows (including an onset row) and drop non-onset days
  dup_rows <- base[c(1:10, 10, 10, 12:30), ]
  expect_equal(
    cycleCount(dup_rows$menses, dup_rows$date),
    expected[c(1:10, 10, 10, 12:30)]
  )

  # No onsets returns all NA
  expect_equal(
    cycleCount(rep(0L, nrow(base)), base$date),
    rep(NA_real_, nrow(base))
  )
})

test_that("multi-participant and zero-onset datasets stay isolated and valid", {
  df <- rbind(
    data.frame(id = "short", date = as.Date("2024-01-01") + 0:39,
               menses = as.integer((0:39) %in% c(4, 19))),
    data.frame(id = "normal", date = as.Date("2024-01-01") + 0:39,
               menses = as.integer((0:39) %in% c(1, 29))),
    data.frame(id = "none", date = as.Date("2024-01-01") + 0:19,
               menses = 0L)
  )

  out <- add_cpass_count(df)
  out <- dplyr::group_by(out, id)
  out <- dplyr::mutate(out, day = cycleCount(menses, date))
  out <- dplyr::ungroup(out)

  expect_equal(nrow(out), nrow(df))
  expect_equal(anyDuplicated(out[, c("id", "date")]), 0L)
  expect_true(all(is.na(out$cpass_count[out$id == "none"])))
  expect_true(all(is.na(out$day[out$id == "none"])))

  # Normal 28-day cycle participant retains full -7..-1 and 1..10 on cycle 2
  norm_c2 <- out$day[out$id == "normal" & !is.na(out$cpass_count) & out$cpass_count == 2]
  expect_equal(sort(norm_c2), c(-7:-1, 1:10))
})

test_that("POSIXct dates with NULL tzone convert cleanly without error", {
  dates_posix <- as.POSIXct(paste(as.Date("2024-01-01") + 0:24, "09:00:00"), tz = "")
  attr(dates_posix, "tzone") <- NULL
  expect_null(attr(dates_posix, "tzone"))

  df <- data.frame(
    id = 1,
    date = dates_posix,
    menses = as.integer((0:24) %in% c(4, 18))
  )

  out <- add_cpass_count(df)
  out$day <- cycleCount(out$menses, out$date)

  expect_equal(nrow(out), nrow(df))
  expect_equal(out$cpass_count[13], 2)
  expect_equal(out$day[13], -6)

  mixed <- c(
    as.POSIXct("2024-01-05 09:00:00", tz = "UTC"),
    as.POSIXct("2024-01-19 09:00:00", tz = "America/Chicago")
  )
  expect_no_error(res_mixed <- cycleCount(c(1L, 1L), mixed))
  expect_equal(res_mixed, c(1, 1))
})
