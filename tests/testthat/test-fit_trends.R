test_that("dynamic fitting aligns coordinates and restores observation order", {
  set.seed(42)
  time <- setNames(seq(0, 1, length.out = 60), paste0("o", 1:60))
  x <- rbind(
    a = sin(time * 5) + rnorm(60, sd = .1),
    b = rnorm(60),
    flat = 2,
    zero = 0
  )
  for (method in c("gam", "pretsa")) {
    reference <- suppressWarnings(fit_trends(
      x,
      time,
      method = method,
      verbose = FALSE
    ))
    shuffled <- sample(60)
    other <- suppressWarnings(fit_trends(
      x[, shuffled],
      time,
      method = method,
      verbose = FALSE
    ))
    expect_equal(other$statistics, reference$statistics, tolerance = 1e-10)
    expect_equal(other$fitted, reference$fitted[, shuffled], tolerance = 1e-10)
    expect_equal(other$time, time[shuffled])
  }
  out <- fit_trends(x, time, method = "pretsa", knot = "auto")
  expect_equal(unname(out$fitted["flat", ]), rep(2, 60))
  expect_equal(out$statistics["flat", "peaktime"], median(time))
  expect_identical(out$statistics["zero", "pvalue"], 1)
  expect_equal(out$statistics$padjust, p.adjust(out$statistics$pvalue, "fdr"))
  expect_null(
    fit_trends(x, time, method = "pretsa", return_fitted = FALSE)$fitted
  )
  expect_error(fit_trends(x, time[-1]), "length")
  expect_error(fit_trends(x, rep(0, 60), method = "pretsa"))
})

test_that("GAM retains failed feature slots and aligns exposure", {
  time <- setNames(seq(0, 1, length.out = 40), paste0("o", 1:40))
  x <- rbind(good = sin(time * 3), partial = cos(time * 3), bad = NA_real_)
  x["partial", c(3, 9)] <- NA_real_
  expect_warning(
    a <- fit_trends(x, time, method = "gam", verbose = FALSE),
    "Failed fits retained as NA"
  )
  expect_true(all(is.na(a$fitted["bad", ])))
  expect_true(is.na(a$statistics["bad", "pvalue"]))
  expect_true(all(is.finite(a$fitted["partial", ])))
  expect_equal(rownames(a$statistics), rownames(x))
  set.seed(1)
  x <- matrix(rpois(80, 5), 2, dimnames = list(c("a", "b"), names(time)))
  exposure <- setNames(seq_len(40) + 10, names(time))
  a <- fit_trends(
    x,
    time,
    family = "poisson",
    exposure = exposure,
    use_exposure = TRUE,
    verbose = FALSE
  )
  b <- fit_trends(
    x,
    time,
    family = "poisson",
    exposure = rev(exposure),
    use_exposure = TRUE,
    verbose = FALSE
  )
  expect_equal(a, b)
  parallel <- fit_trends(
    x,
    time,
    family = "poisson",
    exposure = exposure,
    use_exposure = TRUE,
    cores = 2,
    verbose = FALSE
  )
  expect_equal(parallel, a, tolerance = 1e-10)
})

test_that("fixed spline statistics agree with the explicit regression", {
  set.seed(19)
  time <- seq(0, 1, length.out = 70)
  x <- rbind(a = sin(6 * time) + rnorm(70, sd = .2), b = rnorm(70))
  B <- cbind(1, splines::bs(time, df = 3, intercept = FALSE))
  fitted <- x %*% B %*% chol2inv(chol(crossprod(B))) %*% t(B)
  sse <- rowSums((x - fitted)^2)
  sst <- rowSums(sweep(x, 1, rowMeans(x), "-")^2)
  p <- pf(((sst - sse) / 3) / (sse / (70 - 4)), 3, 70 - 4, lower.tail = FALSE)
  out <- fit_trends(x, time, method = "pretsa")
  expect_equal(unname(out$fitted), unname(fitted), tolerance = 1e-12)
  expect_equal(out$statistics$pvalue, unname(p), tolerance = 1e-12)
})

test_that("PreTSA retains nonconstant zero-sum trends", {
  time <- 1:20
  values <- seq(-19, 19, 2) + rep(c(1, -1), 10)
  x <- rbind(centered = values, shifted = values + 7, zero = 0, constant = 3)
  out <- fit_trends(x, time, method = "pretsa", verbose = FALSE)
  B <- cbind(1, splines::bs(time, df = 3, intercept = FALSE))
  reference <- stats::lm.fit(B, values)
  sse <- sum(reference$residuals^2)
  sst <- sum((values - mean(values))^2)
  expected <- stats::pf(
    ((sst - sse) / 3) / (sse / 16),
    3,
    16,
    lower.tail = FALSE
  )

  expect_lt(out$statistics["centered", "pvalue"], 1e-6)
  expect_equal(
    log(out$statistics["centered", "pvalue"]),
    log(expected),
    tolerance = 1e-10
  )
  expect_equal(
    log(out$statistics["centered", "pvalue"]),
    log(out$statistics["shifted", "pvalue"]),
    tolerance = 1e-10
  )
  expect_equal(out$statistics[c("zero", "constant"), "pvalue"], c(1, 1))
})

test_that("curve quantiles preserve ties and missing-value behavior", {
  set.seed(29)
  for (n in c(1, 2, 3, 99, 100, 101, 1000)) {
    time <- seq_len(n)
    values <- matrix(sample(c(0, 0, 1, 2, 3, NA), 6 * n, replace = TRUE), 6)
    fitted <- matrix(rnorm(6 * n), 6)
    fitted[1, ] <- 1
    fitted[2, ] <- NA_real_
    if (n > 2) {
      fitted[3, 1] <- NA_real_
    }
    for (inclusive in c(TRUE, FALSE)) {
      out <- summarize_curves(fitted, values, time, inclusive)
      peak <- apply(fitted, 1, function(v) {
        q <- quantile(v, .99, na.rm = TRUE)
        median(time[if (inclusive) v >= q else v > q])
      })
      valley <- apply(fitted, 1, function(v) {
        q <- quantile(v, .01, na.rm = TRUE)
        median(time[if (inclusive) v <= q else v < q])
      })
      expect_equal(out$peak, peak)
      expect_equal(out$valley, valley)
    }
  }
  for (value in c(NA_real_, NaN, Inf, -Inf)) {
    expect_error(
      fit_trends(matrix(value, 2, 20), 1:20, method = "pretsa"),
      "finite"
    )
  }
  expect_error(
    fit_trends(
      matrix(1:40, 2, 20),
      1:20,
      method = "pretsa",
      max_dense_bytes = 1
    ),
    "max_dense_bytes"
  )
})

test_that("shared Gaussian prediction preserves the reference offset across blocks", {
  set.seed(74)
  time <- sort(runif(1003))
  time[2] <- time[1]
  x <- rbind(
    flat = rep(2, length(time)),
    noisy = sin(5 * time) + rnorm(length(time), sd = 0.15),
    descending = -3 * time + cos(7 * time),
    partial = sin(time)
  )
  x["partial", 4] <- NA_real_
  perm <- sample(seq_along(time))
  x <- x[, perm, drop = FALSE]
  time <- time[perm]
  for (reference in c(0.13, 841.5)) {
    batch <- suppressWarnings(fit_trends(
      x,
      time,
      reference_exposure = reference,
      verbose = FALSE
    ))
    for (feature in rownames(x)) {
      one <- suppressWarnings(fit_trends(
        x[feature, , drop = FALSE],
        time,
        reference_exposure = reference,
        verbose = FALSE
      ))
      cols <- setdiff(names(one$statistics), "padjust")
      expect_identical(batch$statistics[feature, cols], one$statistics[, cols])
      for (key in c("fitted", "lower", "upper")) {
        expect_identical(batch[[key]][feature, , drop = FALSE], one[[key]])
      }
    }
    expect_identical(batch$time, stats::setNames(time, colnames(batch$fitted)))
  }
})

test_that("negative binomial trends share designs but fit dispersion per feature", {
  set.seed(974)
  time <- sort(runif(1001))
  time[17] <- time[16]
  exposure <- 0.17 + 4 * runif(length(time))
  x <- rbind(
    varying_low = stats::rnbinom(
      length(time),
      mu = exp(time) * exposure,
      size = 0.6
    ),
    varying_high = stats::rnbinom(
      length(time),
      mu = exp(time) * exposure,
      size = 23
    ),
    reference_low = stats::rnbinom(
      length(time),
      mu = exp(time) * 5,
      size = 0.37
    ),
    reference_high = stats::rnbinom(
      length(time),
      mu = exp(time) * 10,
      size = 42
    ),
    partial = stats::rnbinom(length(time), mu = exp(time) * exposure, size = 2)
  )
  x["partial", 31] <- NA_real_
  use <- c(TRUE, TRUE, FALSE, FALSE, TRUE)
  perm <- sample(seq_along(time))
  x <- x[, perm, drop = FALSE]
  time <- time[perm]
  exposure <- exposure[perm]
  ke <- .Random.seed
  batch <- fit_trends(
    x,
    time,
    family = "nb",
    exposure = exposure,
    use_exposure = use,
    reference_exposure = 0.37,
    verbose = FALSE
  )
  expect_identical(.Random.seed, ke)
  for (i in seq_len(nrow(x))) {
    one <- fit_trends(
      x[i, , drop = FALSE],
      time,
      family = "nb",
      exposure = exposure,
      use_exposure = use[i],
      reference_exposure = 0.37,
      verbose = FALSE
    )
    cols <- setdiff(names(one$statistics), "padjust")
    expect_identical(batch$statistics[i, cols], one$statistics[, cols])
    for (key in c("fitted", "lower", "upper")) {
      expect_identical(batch[[key]][i, , drop = FALSE], one[[key]])
    }
  }
})
