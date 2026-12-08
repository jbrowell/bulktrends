#' Detect structural breaks in a time series
#'
#' Identifies structural breaks in the regression relationship given by
#' `formula`, using the Bai-Perron method, changepoint regression (PELT or
#' AMOC), or changepoint regression with a cost that is robust to outliers.
#'
#' @param data A data frame or `data.table` containing the response, the
#'   regressors used in `formula`, and the date column.
#' @param formula A formula specifying the regression model whose
#'   coefficients may change at a break, e.g. `NET_MASS ~ 1` for changes in
#'   mean, or `NET_MASS ~ linear_trend` for changes in level and trend.
#' @param break_method Name of the break detection method: `"breakpoints"`,
#'   `"cpt.reg"` or `"robust_fastcpd"`. Required.
#' @param break_params A named list of additional arguments passed to the
#'   selected break detection function. For `"cpt.reg"`, this can include
#'   `method` (`"PELT"` or `"AMOC"`) and `minseglen`. For `"robust_fastcpd"`,
#'   this can include `minseglen`, `beta`, the penalty for each break (a
#'   number), and `cost_engine`, the implementation of the cost function:
#'   `"cpp"` or `"R"`, which gives the same result but is much slower. The
#'   default is `"cpp"`, or `"R"` if the package was installed without compiled
#'   code. Default `list()`.
#' @param date_col Name of the column containing timestamps. Default
#'   `"DATE_START"`.
#'
#' @return `NULL` if no breaks are detected; otherwise a list with elements:
#'
#' * `break_entry`: a `data.table` with one row per break and columns `type`
#'   (always `"SB"`), `ind` and `time`. Following the convention of
#'   [strucchangeRcpp::breakpoints()] and [changepoint::cpt.reg()], `ind` and
#'   `time` give the last observation of the segment before the break.
#' * `segments`: a `data.table` with a single factor column, `segments`,
#'   giving the segment of each observation. The levels are `"segment1"`,
#'   `"segment2"`, ... for `"breakpoints"` and `"1"`, `"2"`, ... for the
#'   other methods.
#'
#' @details
#' A formula with no terms at all (e.g. `y ~ -1`) has no coefficients that
#' could change, so `NULL` is returned.
#'
#' Method `"breakpoints"` uses [strucchangeRcpp::breakpoints()] with
#' `breaks = "BIC"` and `het.err = FALSE`.
#'
#' Method `"cpt.reg"` uses [changepoint::cpt.reg()], with PELT by default.
#' It always fits a mean term: constant and collinear regressors are removed
#' and a single intercept is included, even if `formula` excludes one. The
#' default `minseglen` is `max(12, 3 * k)`, where `k` is the number of
#' regressors other than the intercept. A break at the last observation is
#' ignored.
#'
#' Method `"robust_fastcpd"` uses [fastcpd::fastcpd()] with Tukey's biweight
#' (bisquare) cost in place of least squares. The contribution of each
#' observation to the cost is bounded, so isolated outliers are not mistaken
#' for breaks and the series does not need to be adjusted for outliers first.
#' Residuals are scaled by a single robust estimate of the noise level, taken
#' from local fits in short blocks. The default `beta` is
#' `(p + 2) * log(n) / 2`, where `p` is the number of regressors including
#' any intercept and `n` is the length of the series. The default `minseglen`
#' is the same as for `"cpt.reg"`; it is applied after the search, by removing
#' the breaks that contribute least until every segment is long enough. The
#' data must not contain missing values. The cost is evaluated for up to
#' `n^2 / 2` segments, so this method is slower than `"cpt.reg"`, especially for
#' long series, such as several years of daily data.
#'
#' @export
detect_breaks <- function(
  data,
  formula,
  break_method,
  break_params = list(),
  date_col = "DATE_START"
) {
  # A formula with no regressors and no intercept (e.g. `y ~ -1`) has no
  # parameters that could change, so there is nothing to detect
  if (ncol(stats::model.matrix(formula, data = data)) == 0) {
    return(NULL)
  }

  if (break_method == "breakpoints") {
    bp <- do.call(
      strucchangeRcpp::breakpoints,
      c(
        list(
          formula = formula,
          data = data,
          breaks = "BIC",
          het.err = FALSE
        ),
        break_params
      )
    )

    breaks <- bp$breakpoints

    if (length(breaks) > 0 && !all(is.na(breaks))) {
      time <- data[[date_col]][breaks]

      output <- data.table::data.table(
        type = "SB",
        ind = breaks,
        time = time
      )

      segments <- data.table::data.table(
        segments = strucchangeRcpp::breakfactor(bp)
      )

      segments[, segments := as.factor(segments)]

      return(list(
        break_entry = output,
        segments = segments
      ))
    } else {
      return(NULL)
    }
  } else if (break_method == "cpt.reg") {
    .detect_breaks_cpt_reg(
      data = data,
      formula = formula,
      date_col = date_col,
      break_params = break_params
    )
  } else if (break_method == "robust_fastcpd") {
    .detect_breaks_robust_fastcpd(
      data = data,
      formula = formula,
      date_col = date_col,
      break_params = break_params
    )
  } else {
    stop(
      "break_method not recognised. Must be one of ",
      "\"breakpoints\", \"cpt.reg\" or \"robust_fastcpd\"."
    )
  }
}


.detect_breaks_cpt_reg <- function(
  data,
  formula,
  date_col = "DATE_START",
  break_params = list()
) {
  # Prepare data
  data <- data.table::as.data.table(data)

  response <- data[[all.vars(formula)[1]]]
  xreg <- model.matrix(formula, data = data)

  # Precaution: remove the response column if present
  if (all.vars(formula)[1] %in% colnames(xreg)) {
    xreg <- xreg[, colnames(xreg) != all.vars(formula)[1], drop = FALSE]
  }

  # cpt.reg() always fits a mean term and expects it as the first regressor
  # (it only checks the column after the response). Remove any constant
  # columns, resolve collinearity via QR decomposition, then put a single
  # intercept column first. This also supports intercept-only models.
  xreg <- .drop_collinear_cols(.drop_constant_cols(xreg))
  n_regressors <- ncol(xreg)
  xreg <- cbind(`(Intercept)` = 1, xreg)

  cpt_data <- as.matrix(cbind(response, xreg))

  # Default minimum segment length (based on non-intercept regressors)
  min_segment <- max(12, n_regressors * 3)

  # Allow the user to override minseglen
  if (is.null(break_params$minseglen)) {
    break_params$minseglen <- min_segment
  }

  # Default algorithm
  if (is.null(break_params$method)) {
    break_params$method <- "PELT"
  }

  # Detect structural breaks
  bp <- do.call(
    changepoint::cpt.reg,
    c(
      list(data = cpt_data),
      break_params
    )
  )

  # Extract breakpoints
  breaks <- changepoint::cpts(bp)

  # Exclude the final observation
  breaks <- breaks[breaks < nrow(data)]

  .format_breaks(breaks, data[[date_col]])
}

# Build the return value of detect_breaks() from break positions (the last
# observation of each segment before a break)
.format_breaks <- function(breaks, dates) {
  if (length(breaks) == 0 || all(is.na(breaks))) {
    return(NULL)
  }

  list(
    break_entry = data.table::data.table(
      type = "SB",
      ind = breaks,
      time = dates[breaks]
    ),
    segments = data.table::data.table(
      segments = as.factor(findInterval(seq_along(dates) - 1L, breaks) + 1L)
    )
  )
}


.detect_breaks_robust_fastcpd <- function(
  data,
  formula,
  date_col = "DATE_START",
  break_params = list()
) {
  data <- data.table::as.data.table(data)

  response <- as.numeric(data[[all.vars(formula)[1]]])
  xreg <- stats::model.matrix(formula, data = data)

  if (anyNA(response) || nrow(xreg) != length(response)) {
    stop("\"robust_fastcpd\" does not support missing values.")
  }

  n_regressors <- ncol(.drop_collinear_cols(.drop_constant_cols(xreg)))
  xreg <- .drop_collinear_cols(xreg)
  n <- nrow(xreg)
  p <- ncol(xreg)

  minseglen <- break_params$minseglen
  if (is.null(minseglen)) {
    minseglen <- max(12, n_regressors * 3)
  }
  break_params$minseglen <- NULL

  cost_engine <- break_params$cost_engine
  if (is.null(cost_engine)) {
    cost_engine <- if (.has_compiled_code()) "cpp" else "R"
  }
  if (!cost_engine %in% c("cpp", "R")) {
    stop("`break_params$cost_engine` must be \"cpp\" or \"R\".")
  }
  if (cost_engine == "cpp" && !.has_compiled_code()) {
    stop(
      "`cost_engine = \"cpp\"` is not available, because bulktrends was ",
      "installed without compiled code."
    )
  }
  break_params$cost_engine <- NULL

  # Too short for two segments, or nothing varies
  if (n < 2 * minseglen || stats::sd(response) == 0) {
    return(NULL)
  }

  sigma <- .local_noise_scale(xreg, response)

  # fastcpd() passes a matrix with the response in the first column
  segment_cost <- function(data) {
    if (nrow(data) < ncol(data)) {
      return(0)
    }
    if (cost_engine == "cpp") {
      .tukey_cost_cpp(data, sigma)
    } else {
      .tukey_cost(data[, -1, drop = FALSE], data[, 1], sigma)
    }
  }

  cpt_data <- cbind(response, xreg)
  colnames(cpt_data) <- c("y", paste0("x", seq_len(p)))

  # `trim = 0` because minseglen is enforced below
  cpt_params <- utils::modifyList(
    list(
      formula = y ~ . - 1,
      data = as.data.frame(cpt_data),
      cost = segment_cost,
      beta = (p + 2) * log(n) / 2,
      cost_adjustment = "BIC",
      trim = 0,
      cp_only = TRUE,
      r.progress = FALSE
    ),
    break_params
  )

  if (!is.numeric(cpt_params$beta)) {
    stop("`break_params$beta` must be a number for \"robust_fastcpd\".")
  }

  bp <- do.call(fastcpd::fastcpd, cpt_params)

  breaks <- sort(unique(as.integer(bp@cp_set)))
  breaks <- breaks[breaks > 0 & breaks < n]

  breaks <- .prune_breaks(
    breaks,
    n = n,
    cost = function(from, to) segment_cost(cpt_data[from:to, , drop = FALSE]),
    beta = cpt_params$beta,
    minseglen = minseglen
  )

  .format_breaks(breaks, data[[date_col]])
}

# Enforce a minimum segment length by backward elimination. fastcpd() has no
# such constraint, so a run of outliers can be returned as a short segment.
# Breaks next to a short segment are removed first, least useful first; any
# break that then no longer reduces the cost by `beta` is removed too.
.prune_breaks <- function(breaks, n, cost, beta, minseglen) {
  while (length(breaks) > 0) {
    bounds <- c(0L, breaks, n)
    short <- diff(bounds) < minseglen

    # Increase in cost from removing each break
    increase <- vapply(
      seq_along(breaks),
      function(k) {
        from <- bounds[k] + 1L
        to <- bounds[k + 2L]
        cost(from, to) - cost(from, breaks[k]) - cost(breaks[k] + 1L, to)
      },
      numeric(1)
    )

    removable <- if (any(short)) {
      utils::head(short, -1) | utils::tail(short, -1)
    } else {
      increase < beta
    }

    if (!any(removable)) {
      break
    }

    increase[!removable] <- Inf
    breaks <- breaks[-which.min(increase)]
  }

  breaks
}

# Robust estimate of the noise standard deviation that is not inflated by
# breaks: the MAD of residuals from separate robust fits in short blocks, so
# that a break only affects the block that contains it
.local_noise_scale <- function(x, y) {
  n <- nrow(x)
  block_length <- max(12, 4 * ncol(x), min(50, n %/% 6))
  n_blocks <- max(1, n %/% block_length)
  blocks <- split(seq_len(n), ceiling(seq_len(n) * n_blocks / n))

  resid <- lapply(blocks, function(i) {
    fit <- .fit_tukey(x[i, , drop = FALSE], y[i])
    # Allow for the parameters fitted in each block
    fit$residuals * sqrt(length(i) / max(1, length(i) - fit$rank))
  })

  # The MAD is zero if most observations are fitted exactly
  max(
    stats::mad(unlist(resid), center = 0),
    1e-6 * stats::sd(y)
  )
}

# Minimised Tukey biweight cost. Equal to half the sum of squared scaled
# residuals when these are small, and at most tuning^2 / 6 per observation.
# src/tukey_cost.cpp has a faster version of this and of .fit_tukey(): keep
# them in step.
.tukey_cost <- function(x, y, sigma, tuning = 4.685) {
  u <- .fit_tukey(x, y, sigma, tuning)$residuals / (sigma * tuning)
  tuning^2 / 6 * sum(1 - pmax(1 - u^2, 0)^3)
}

# Regression with Tukey's biweight by iteratively reweighted least squares.
# Huber weights are used first: that problem is convex, and without it one
# very large outlier can give every observation zero biweight at the start.
# If `sigma` is NULL, the scale is re-estimated by the MAD at each iteration.
.fit_tukey <- function(
  x,
  y,
  sigma = NULL,
  tuning = 4.685,
  maxit = 30,
  tol = 1e-3
) {
  # .lm.fit() is much faster than lm.wfit(), and this is called many times
  wls <- function(w) {
    fit <- stats::.lm.fit(x * sqrt(w), y * sqrt(w))
    keep <- seq_len(fit$rank)
    coefs <- numeric(ncol(x))
    coefs[fit$pivot[keep]] <- fit$coefficients[keep]
    list(residuals = y - drop(x %*% coefs), rank = fit$rank)
  }

  fit <- wls(rep(1, length(y)))

  for (stage in c("huber", "tukey")) {
    for (i in seq_len(maxit)) {
      scale <- if (is.null(sigma)) stats::mad(fit$residuals, 0) else sigma
      if (scale <= 0) {
        return(fit)
      }

      u <- abs(fit$residuals) / scale
      w <- if (stage == "huber") {
        1.345 / pmax(u, 1.345)
      } else {
        pmax(1 - (u / tuning)^2, 0)^2
      }

      # Too few observations left to determine the coefficients
      if (sum(w > 0) < fit$rank) {
        return(fit)
      }

      previous <- fit$residuals
      fit <- wls(w)

      if (max(abs(fit$residuals - previous)) < tol * scale) {
        break
      }
    }
  }

  fit
}
