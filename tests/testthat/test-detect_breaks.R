for (bm in c("breakpoints", "cpt.reg", "robust_fastcpd")) {
  test_that(paste0("detect_breaks finds an injected level shift (", bm, ")"), {
    d <- make_monthly_ts(shift_at = 40)
    res <- detect_breaks(
      data = d,
      formula = NET_MASS ~ 1,
      break_method = bm,
      date_col = "DATE_START"
    )

    expect_type(res, "list")
    expect_named(res, c("break_entry", "segments"))
    expect_s3_class(res$break_entry, "data.table")
    expect_named(res$break_entry, c("type", "ind", "time"))
    expect_true(all(res$break_entry$type == "SB"))
    expect_s3_class(res$break_entry$time, "Date")
    expect_equal(res$break_entry$time, d$DATE_START[res$break_entry$ind])
    expect_true(any(abs(res$break_entry$ind - 39) <= 2))

    expect_s3_class(res$segments, "data.table")
    expect_equal(nrow(res$segments), nrow(d))
    expect_s3_class(res$segments$segments, "factor")
    expect_equal(nlevels(res$segments$segments), nrow(res$break_entry) + 1)
  })

  test_that(
    paste0("detect_breaks returns NULL when there is no break (", bm, ")"),
    {
      set.seed(42)
      d <- data.table::data.table(
        DATE_START = seq(as.Date("2018-01-01"), by = "month", length.out = 60),
        NET_MASS = 100 + stats::rnorm(60)
      )
      expect_null(detect_breaks(
        data = d,
        formula = NET_MASS ~ 1,
        break_method = bm,
        date_col = "DATE_START"
      ))
    }
  )

  test_that(
    paste0("detect_breaks errors on missing response column (", bm, ")"),
    {
      d <- make_monthly_ts()
      expect_error(detect_breaks(
        data = d,
        formula = missing_col ~ 1,
        break_method = bm,
        date_col = "DATE_START"
      ))
    }
  )
}

# Intercept handling ---------------------------------------------------------

for (bm in c("breakpoints", "cpt.reg", "robust_fastcpd")) {
  test_that(
    paste0("detect_breaks returns NULL for a model with no terms (", bm, ")"),
    {
      d <- make_monthly_ts(shift_at = 40)
      expect_no_error(
        res <- detect_breaks(
          data = d,
          formula = NET_MASS ~ -1,
          break_method = bm,
          date_col = "DATE_START"
        )
      )
      expect_null(res)
    }
  )
}

test_that("detect_breaks cpt.reg handles the intercept without warnings", {
  d <- add_date_features(
    make_monthly_ts(shift_at = 40),
    "DATE_START",
    freq = "month"
  )
  expect_no_warning(
    res <- detect_breaks(
      data = d,
      formula = NET_MASS ~ linear_trend + annual_sin + annual_cos,
      break_method = "cpt.reg",
      date_col = "DATE_START"
    )
  )
  expect_true(any(abs(res$break_entry$ind - 39) <= 2))
})

test_that("detect_breaks cpt.reg fits regressors with an intercept removed", {
  d <- add_date_features(
    make_monthly_ts(shift_at = 40),
    "DATE_START",
    freq = "month"
  )
  expect_no_warning(
    detect_breaks(
      data = d,
      formula = NET_MASS ~ linear_trend - 1,
      break_method = "cpt.reg",
      date_col = "DATE_START"
    )
  )
})

# Robust method --------------------------------------------------------------

test_that("robust_fastcpd finds a break and ignores outliers", {
  d <- add_date_features(
    make_monthly_ts(spike_at = c(10, 30, 31, 55), shift_at = 40),
    "DATE_START",
    freq = "month"
  )
  # One extreme value, far larger than the shift
  d[20, NET_MASS := NET_MASS + 1e5]

  expect_no_warning(
    res <- detect_breaks(
      data = d,
      formula = NET_MASS ~ linear_trend + annual_sin + annual_cos,
      break_method = "robust_fastcpd"
    )
  )
  expect_equal(nrow(res$break_entry), 1)
  expect_lte(abs(res$break_entry$ind - 39), 1)
})

test_that("robust_fastcpd does not report a run of outliers as a segment", {
  set.seed(1)
  d <- data.table::data.table(
    DATE_START = seq(as.Date("2015-01-01"), by = "month", length.out = 100),
    NET_MASS = 100 + stats::rnorm(100)
  )
  d[50:56, NET_MASS := NET_MASS + 30]

  expect_null(detect_breaks(d, NET_MASS ~ 1, "robust_fastcpd"))

  # The run is a segment in its own right if minseglen allows it
  res <- detect_breaks(
    d,
    NET_MASS ~ 1,
    "robust_fastcpd",
    break_params = list(minseglen = 5)
  )
  expect_equal(res$break_entry$ind, c(49, 56))
})

test_that("robust_fastcpd uses beta from break_params", {
  d <- make_monthly_ts(shift_at = 40)
  expect_null(detect_breaks(
    d,
    NET_MASS ~ 1,
    "robust_fastcpd",
    break_params = list(beta = 1e6)
  ))
  expect_error(
    detect_breaks(
      d,
      NET_MASS ~ 1,
      "robust_fastcpd",
      break_params = list(beta = "MBIC")
    ),
    "must be a number"
  )
})

test_that("robust_fastcpd handles constant, noise-free and short series", {
  d <- make_monthly_ts()
  d[, NET_MASS := 5]
  expect_null(detect_breaks(d, NET_MASS ~ 1, "robust_fastcpd"))

  d[40:72, NET_MASS := 8]
  res <- detect_breaks(d, NET_MASS ~ 1, "robust_fastcpd")
  expect_equal(res$break_entry$ind, 39)

  expect_null(detect_breaks(
    make_monthly_ts(n = 15),
    NET_MASS ~ 1,
    "robust_fastcpd"
  ))
})

test_that("robust_fastcpd rejects missing values", {
  d <- make_monthly_ts()
  d[5, NET_MASS := NA]
  expect_error(detect_breaks(d, NET_MASS ~ 1, "robust_fastcpd"), "missing")
})

test_that("detect_breaks rejects an unknown break_method", {
  expect_error(
    detect_breaks(make_monthly_ts(), NET_MASS ~ 1, "unknown"),
    "robust_fastcpd"
  )
})

test_that("the C++ and R versions of the Tukey cost agree", {
  skip_if_not(.has_compiled_code(), "compiled code not available")
  set.seed(1)
  n <- 400
  d <- data.table::data.table(
    DATE_START = as.Date("2022-01-01") + seq_len(n) - 1,
    NET_MASS = 100 + stats::rnorm(n, sd = 3)
  )
  # Outliers from moderate to extreme
  out <- sample(n, 20)
  d[out, NET_MASS := NET_MASS + 10^seq(1, 6, length.out = 20)]
  d <- add_date_features(d, "DATE_START", freq = "day")

  formulas <- list(
    NET_MASS ~ 1,
    NET_MASS ~ linear_trend + annual_sin + annual_cos,
    # Short segments without a holiday are rank deficient
    NET_MASS ~ linear_trend + day_of_week + is_holiday
  )

  for (f in formulas) {
    m <- cbind(d$NET_MASS, stats::model.matrix(f, data = d))
    # Not much smaller than the noise: the iterations then amplify rounding
    # error, and the result is not reproducible to many digits in R either
    for (sigma in c(3, 50)) {
      for (k in 1:40) {
        from <- sample(n - ncol(m), 1)
        to <- from + sample(ncol(m):(n - from), 1)
        x <- m[from:to, , drop = FALSE]
        expect_equal(
          .tukey_cost_cpp(x, sigma),
          .tukey_cost(x[, -1, drop = FALSE], x[, 1], sigma),
          tolerance = 1e-6
        )
      }
    }
  }
})

test_that("robust_fastcpd gives the same breaks with either cost engine", {
  skip_if_not(.has_compiled_code(), "compiled code not available")
  d <- add_date_features(
    make_monthly_ts(spike_at = c(10, 30, 55), shift_at = 40),
    "DATE_START",
    freq = "month"
  )
  detect <- function(formula, ...) {
    detect_breaks(
      d,
      formula,
      "robust_fastcpd",
      break_params = list(...)
    )
  }

  for (f in list(
    NET_MASS ~ 1,
    NET_MASS ~ annual_sin + annual_cos,
    NET_MASS ~ linear_trend + annual_sin + annual_cos
  )) {
    res <- detect(f)
    expect_false(is.null(res))
    expect_equal(res, detect(f, cost_engine = "cpp"))
    expect_equal(res, detect(f, cost_engine = "R"))
  }

  expect_error(detect(NET_MASS ~ 1, cost_engine = "C"), "cost_engine")
})

test_that("robust_fastcpd uses the R engine without compiled code", {
  d <- make_monthly_ts(shift_at = 40)
  expected <- detect_breaks(
    d,
    NET_MASS ~ 1,
    "robust_fastcpd",
    break_params = list(cost_engine = "R")
  )

  testthat::local_mocked_bindings(
    .has_compiled_code = function() FALSE,
    .tukey_cost_cpp = function(...) stop("should not be called"),
    .package = "bulktrends"
  )
  expect_equal(detect_breaks(d, NET_MASS ~ 1, "robust_fastcpd"), expected)
  expect_error(
    detect_breaks(
      d,
      NET_MASS ~ 1,
      "robust_fastcpd",
      break_params = list(cost_engine = "cpp")
    ),
    "without compiled code"
  )
})
