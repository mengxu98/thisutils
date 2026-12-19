#' @title Value selection operator
#'
#' @description
#' This operator returns the left side if it's not `NULL`,
#' otherwise it returns the right side.
#'
#' @md
#' @param a The left side value to check.
#' @param b The right side value to use if `a` is `NULL`.
#'
#' @return `a` if it is not `NULL`, otherwise `b`.
#'
#' @export
#'
#' @examples
#' NULL %ss% 10
#' 5 %ss% 10
`%ss%` <- function(a, b) {
  if (is.null(a)) {
    b
  } else {
    a
  }
}

#' @title Empty-value selection operator
#'
#' @description
#' Return the left side unless it is `NULL` or has length zero, otherwise
#' return the right side. Use `%ss%` when only `NULL` should fall through;
#' that matches the rlang `%||%` operator without masking it.
#'
#' @md
#' @param a The left side value to check.
#' @param b The right side value to use if `a` is `NULL` or length zero.
#'
#' @return `a` if it is not `NULL` and has length greater than zero,
#' otherwise `b`.
#'
#' @name grapes-or-or-or-grapes
#'
#' @export
#'
#' @examples
#' NULL %|||% 10
#' character(0) %|||% "fallback"
#' 5 %|||% 10
`%|||%` <- function(a, b) {
  if (is.null(a) || !length(a)) {
    b
  } else {
    a
  }
}

#' @title Get a function from a namespace
#'
#' @md
#' @param pkg The name of the package.
#' @param fun The name of the function.
#'
#' @return Function object, or `NULL` if not found in the namespace.
#'
#' @export
#'
#' @examples
#' fn <- get_namespace_fun("base", "mean")
#' fn(1:5)
get_namespace_fun <- function(pkg, fun) {
  ns <- getNamespace(pkg)
  if (exists(fun, envir = ns, inherits = FALSE)) {
    get(fun, envir = ns, inherits = FALSE)
  } else {
    log_message(
      "Function {.val {fun}} not found in {.pkg {pkg}} namespace",
      message_type = "warning"
    )
    return(NULL)
  }
}

#' @title Invoke a function with a list of arguments
#'
#' @md
#' @param .fn A function, or function name as a string.
#' @param .args A list or pairlist of argument values, or NULL.
#' @param ... Additional parameters to other functions.
#' @param .env Evaluation environment for calls without arguments, or the parent
#' of the temporary argument environment for calls with arguments. Captured
#' expressions and caller-frame side effects use that temporary environment.
#'
#' @return The result of evaluating `.fn` with `.args` and `...`.
#'
#' @details Unnamed arguments after `.args` are forwarded to `.fn`. Pass `.env` by name.
#' @export
#'
#' @examples
#' f <- function(x, y) {
#'   x + y
#' }
#' invoke_fun(f, list(x = 1, y = 2))
#' invoke_fun("f", list(x = 1, y = 2))
#' invoke_fun("f", x = 1, y = 2)
invoke_fun <- function(
  .fn,
  .args = list(),
  ...,
  .env = rlang::caller_env()
) {
  if (!is.null(.args) && !is.list(.args)) {
    log_message("{.arg .args} must be a list or NULL", message_type = "error")
  }
  if (
    !is.function(.fn) &&
      !(rlang::is_scalar_character(.fn) && !is.na(.fn) && nzchar(.fn))
  ) {
    log_message(
      "{.arg .fn} must be a function or a non-empty function name",
      message_type = "error"
    )
  }
  args <- c(.args, list(...))
  if (!length(args)) {
    call <- rlang::call2(.fn)
    return(rlang::eval_bare(call, .env))
  }
  buried_nms <- as.character(seq_len(length(args) + is.character(.fn)))
  if (is.character(.fn)) {
    buried_nms <- buried_nms[buried_nms != .fn][seq_along(args)]
  }
  missing_args <- vapply(args, rlang::is_missing, logical(1))
  buried_args <- args[!missing_args]
  names(buried_args) <- buried_nms[!missing_args]
  .env <- list2env(buried_args, parent = .env)
  call_args <- lapply(buried_nms, as.name)
  call_args[missing_args] <- args[missing_args]
  names(call_args) <- names(args)
  if (is.function(.fn)) {
    .env$.fn <- .fn
    .fn <- ".fn"
  }
  call <- as.call(c(list(as.name(.fn)), call_args))
  rlang::eval_bare(call, .env)
}

#' @title Capitalize the first letter of each word
#'
#' @md
#' @param x A vector of character strings to be capitalized.
#' @param force_tolower Whether to force the remaining letters to be lowercase.
#'
#' @return A character vector with capitalized entries, or `NULL` if `x` is `NULL`.
#'
#' @export
#'
#' @examples
#' x <- c(
#'   "hello world",
#'   "hello World"
#' )
#' capitalize(x)
capitalize <- function(x, force_tolower = FALSE) {
  if (is.null(x)) {
    return(NULL)
  }
  if (inherits(x, "factor")) {
    x <- as.character(x)
  }
  if (!inherits(x, "character")) {
    log_message(
      "{.arg x} must be a character vector",
      message_type = "error"
    )
  }
  if (isTRUE(force_tolower)) {
    x <- paste(
      toupper(substr(x, 1, 1)),
      tolower(substr(x, 2, nchar(x))),
      sep = ""
    )
  } else {
    first_word <- vapply(strsplit(x, "\\s|-"), function(s) s[1], character(1))
    index <- which(first_word == tolower(first_word))
    x[index] <- paste(
      toupper(substr(x[index], 1, 1)),
      substr(x[index], 2, nchar(x[index])),
      sep = ""
    )
  }
  return(x)
}

#' @title Unnest a list-column
#'
#' @description
#' Implement similar functions to the `tidyr::unnest` function.
#'
#' @md
#' @param data A data frame.
#' @param cols Columns to unnest.
#' @param keep_empty By default, you get one row of output for each element of the list your unchopping/unnesting.
#' This means that if there's a size-0 element (like `NULL` or an empty data frame),
#' that entire row will be dropped from the output.
#' If you want to preserve all rows,
#' use `keep_empty = TRUE` to replace size-0 elements with a single row of missing values.
#'
#' @return A data frame with the selected list-columns expanded.
#'
#' @export
#' @examples
#' data <- data.frame(
#'   id = 1:3,
#'   x = c("a", "b", "c"),
#'   stringsAsFactors = FALSE
#' )
#' data$data <- list(
#'   c(1, 2),
#'   c(3, 4, 5),
#'   c(6)
#' )
#' unnest_fun(data, cols = "data")
#'
#' data2 <- data.frame(
#'   id = 1:3,
#'   x = c("a", "b", "c"),
#'   stringsAsFactors = FALSE
#' )
#' data2$data <- list(
#'   c(1, 2),
#'   numeric(0),
#'   c(6)
#' )
#' unnest_fun(data2, cols = "data")
#' unnest_fun(data2, cols = "data", keep_empty = TRUE)
unnest_fun <- function(
  data,
  cols,
  keep_empty = FALSE
) {
  if (nrow(data) == 0 || length(cols) == 0) {
    return(data)
  }
  for (col in cols) {
    col_expand <- unlist(data[[col]])
    expand_times <- vapply(data[[col]], length, integer(1))
    if (isTRUE(keep_empty)) {
      data[[col]][expand_times == 0] <- NA
      col_expand <- unlist(data[[col]])
      expand_times[expand_times == 0] <- 1
    }
    data <- data[rep(seq_len(nrow(data)), times = expand_times), ]
    data[, col] <- col_expand
  }
  rownames(data) <- NULL
  return(data)
}

#' @title Remove and normalize spaces
#'
#' @md
#' @param x A vector of character strings.
#' @param trim_start Whether to remove leading spaces before the first word.
#' Default is `TRUE`.
#' @param trim_end Whether to remove trailing spaces after the last word.
#' Default is `FALSE`.
#' @param collapse_multiple Whether to collapse multiple consecutive spaces between words into a single space.
#' Default is `TRUE`.
#' @param preserve_newlines Whether to preserve newline characters when collapsing spaces.
#' Default is `TRUE`.
#'
#' @return A character vector with spaces normalized according to the specified parameters.
#' @export
#'
#' @examples
#' x <- c(
#'   " hello  world ",
#'   "  test   case  ",
#'   "no space",
#'   "   multiple   spaces   "
#' )
#' remove_space(x)
#' remove_space(x, trim_start = FALSE)
#' remove_space(x, trim_end = TRUE)
#' remove_space(x, collapse_multiple = FALSE)
#' remove_space(
#'   x,
#'   trim_start = FALSE,
#'   trim_end = FALSE,
#'   collapse_multiple = FALSE
#' )
#'
#' # with newlines
#' multiline <- c(
#'   "hello\n\n  world  ",
#'   "  first  \n  second  "
#' )
#' remove_space(multiline)
#' remove_space(multiline, preserve_newlines = FALSE)
remove_space <- function(
  x,
  trim_start = TRUE,
  trim_end = FALSE,
  collapse_multiple = TRUE,
  preserve_newlines = TRUE
) {
  if (is.null(x)) {
    return(NULL)
  }
  if (inherits(x, "factor")) {
    x <- as.character(x)
  }
  if (!inherits(x, "character")) {
    log_message(
      "{.arg x} must be the type of character",
      message_type = "error"
    )
  }

  validate_logical_scalar(trim_start, "trim_start")
  validate_logical_scalar(trim_end, "trim_end")
  validate_logical_scalar(collapse_multiple, "collapse_multiple")
  validate_logical_scalar(preserve_newlines, "preserve_newlines")

  if (trim_start) {
    x <- gsub("^\\s+", "", x)
  }
  if (trim_end) {
    x <- gsub("\\s+$", "", x)
  }

  if (collapse_multiple) {
    if (preserve_newlines) {
      x <- gsub("[ \t\r\f\v]+", " ", x)
      x <- gsub("\\s*\n\\s*", "\n", x)
    } else {
      x <- gsub("\\s+", " ", x)
    }
  }

  return(x)
}

#' @title Try to evaluate an expression a set number of times before failing
#'
#' @description
#' The function is used as a fail-safe if code sometimes works and sometimes doesn't,
#' usually because it depends on a resource that may be temporarily unavailable.
#' It tries to evaluate the expression `max_tries` times.
#' If all the attempts fail, it throws an error;
#' if not, the evaluated expression is returned.
#'
#' @md
#' @param expr The expression to be evaluated.
#' @param max_tries The maximum number of attempts to evaluate the expression before giving up.
#' Default is `5`.
#' @param error_message Additional custom error message to be displayed when an error occurs.
#' @param retry_message Message displayed when a new try to evaluate the expression would be attempted.
#'
#' @return
#' The evaluated expression if successful,
#' otherwise it throws an error if all attempts are unsuccessful.
#' @export
#'
#' @examples
#' f <- function() {
#'   value <- runif(1, min = 0, max = 1)
#'   if (value > 0.5) {
#'     log_message("value is larger than 0.5")
#'     return(value)
#'   } else {
#'     log_message(
#'       "value is smaller than 0.5",
#'       message_type = "error"
#'     )
#'   }
#' }
#' f_evaluated <- try_get(expr = f())
#' f_evaluated
try_get <- function(
  expr,
  max_tries = 5,
  error_message = "",
  retry_message = "Retrying..."
) {
  out <- simpleError("start")
  ntry <- 0
  while (inherits(out, "error")) {
    ntry <- ntry + 1
    out <- tryCatch(
      expr = eval.parent(substitute(expr)),
      error = function(error) {
        log_message(error, message_type = "warning")
        log_message(error_message, message_type = "warning")
        Sys.sleep(1)
        error
      }
    )
    if (inherits(out, "error") && ntry >= max_tries) {
      log_message(
        out,
        message_type = "error"
      )
    } else {
      if (!inherits(out, "error")) {
        break
      } else {
        log_message(retry_message, message_type = "warning")
      }
    }
  }
  return(out)
}

#' @title Download file from the Internet
#'
#' @md
#' @inheritParams utils::download.file
#' @param methods Methods to be used for downloading files.
#' Can be `"auto"`, `"wget"`, `"libcurl"`, `"curl"`, `"wininet"`, `"internal"`.
#' Default is `"auto"`, which means to try different download methods.
#' @param max_tries Number of tries for each download method.
#' Default is `2`.
#' @param ... Additional parameters to other functions.
#'
#' @return `NULL`, invisibly, when the download succeeds.
#'
#' @export
download <- function(
  url,
  destfile,
  methods = c(
    "auto",
    "wget",
    "libcurl",
    "curl",
    "wininet",
    "internal"
  ),
  quiet = FALSE,
  max_tries = 2,
  ...
) {
  if (missing(url) || missing(destfile)) {
    log_message(
      "{.arg url} and {.arg destfile} must be both provided",
      message_type = "error"
    )
  }
  ntry <- 0
  status <- NULL
  while (is.null(status)) {
    for (method in methods) {
      status <- tryCatch(
        expr = {
          code <- suppressWarnings(
            utils::download.file(
              url = url,
              destfile = destfile,
              method = method,
              quiet = quiet,
              ...
            )
          )
          if (identical(as.integer(code), 0L)) {
            1L
          } else {
            log_message(
              "Failed to download using {.pkg {method}}, from {.url {url}}",
              message_type = "warning"
            )
            Sys.sleep(1)
            NULL
          }
        },
        error = function(error) {
          log_message(error)
          log_message(
            "Failed to download using {.pkg {method}}, from {.url {url}}",
            message_type = "warning"
          )
          Sys.sleep(1)
          NULL
        }
      )
      if (!is.null(status)) {
        break
      }
    }
    ntry <- ntry + 1
    if (is.null(status) && ntry >= max_tries) {
      log_message(
        "Download failed after {.val {max_tries}} tries from {.url {url}}",
        message_type = "error"
      )
    }
  }
  return(invisible(NULL))
}

#' @title Wilkinson's P-value
#'
#' @md
#' @param p A vector of P-values.
#' @param r The number of studies to include in the P-value calculation.
#' @param alpha The significance level.
#' @param log_p Whether to return the log of the P-value.
#'
#' @return A list with combined P-value `p`, order statistic `pr`, `r`, critical
#'   threshold `critp`, `alpha`, and valid input P-values `validp`.
#'
#' @references
#' Wilkinson, B. (1951). A statistical consideration in psychological research.
#' *Psychological Bulletin*, 48(2), 156-158. \doi{10.1037/h0059111}
#'
#' Dewey, M. (2024). metap: Meta-Analysis of Significance Values.
#' <https://CRAN.R-project.org/package=metap>
#'
#' @export
#'
#' @examples
#' p <- c(0.01, 0.02, 0.03, 0.04, 0.05)
#' wilkinsonp(p)
#' wilkinsonp(p, r = 2)
#' wilkinsonp(p, alpha = 0.01)
#' wilkinsonp(p, log_p = TRUE)
wilkinsonp <- function(p, r = 1, alpha = 0.05, log_p = FALSE) {
  alpha <- ifelse(alpha > 1, alpha / 100, alpha)
  if (any(is.na(alpha) | alpha <= 0 | alpha >= 1)) {
    log_message(
      "{.arg alpha} must lie strictly between 0 and 1",
      message_type = "error"
    )
  }
  alpha <- ifelse(alpha > 0.5, 1 - alpha, alpha)
  keep <- is.finite(p) & (p >= 0) & (p <= 1)
  invalid <- sum(keep) < 2
  if (invalid) {
    log_message(
      "Must have at least two valid P-values",
      message_type = "warning"
    )
    res <- list(
      p = NA_real_,
      pr = NA_real_,
      r = r,
      critp = NA_real_,
      alpha = alpha,
      validp = p[keep]
    )
  } else {
    pi <- p[keep]
    k <- length(pi)
    if (k != length(p)) {
      log_message(
        "Some studies omitted",
        message_type = "warning"
      )
    }
    if ((r < 1) || (r > k)) {
      r <- 1
      log_message(
        "Illegal r set to 1",
        message_type = "warning"
      )
    }
    pi <- sort(pi)
    pr <- pi[r]
    res <- list(
      p = stats::pbeta(pr, r, k + 1 - r, log.p = log_p),
      pr = pr,
      r = r,
      critp = stats::qbeta(alpha, r, k + 1 - r),
      alpha = alpha,
      validp = pi
    )
  }
  res
}

#' @title Maximum P-value
#'
#' @md
#' @inheritParams wilkinsonp
#'
#' @return A list with combined P-value `p`, maximum valid P-value `pr`, `r`,
#'   critical threshold `critp`, `alpha`, and valid input P-values `validp`.
#'
#' @references
#' Wilkinson, B. (1951). A statistical consideration in psychological research.
#' *Psychological Bulletin*, 48(2), 156-158. \doi{10.1037/h0059111}
#'
#' Dewey, M. (2024). metap: Meta-Analysis of Significance Values.
#' <https://CRAN.R-project.org/package=metap>
#'
#' @export
#'
#' @examples
#' p <- c(0.01, 0.02, 0.03, 0.04, 0.05)
#' maximump(p)
#' maximump(p, alpha = 0.01)
#' maximump(p, log_p = TRUE)
maximump <- function(p, alpha = 0.05, log_p = FALSE) {
  keep <- is.finite(p) & (p >= 0) & (p <= 1)
  validp <- p[keep]
  k <- length(validp)
  res <- wilkinsonp(p, r = k, alpha = alpha, log_p = log_p)
  res
}

#' @title Minimum P-value
#'
#' @md
#' @inheritParams wilkinsonp
#'
#' @return A list with combined P-value `p`, minimum valid P-value `pr`, `r`,
#'   critical threshold `critp`, `alpha`, and valid input P-values `validp`.
#'
#' @references
#' Tippett, L. H. C. (1931). *The Methods of Statistics*. Williams & Norgate, London.
#'
#' Dewey, M. (2024). metap: Meta-Analysis of Significance Values.
#' <https://CRAN.R-project.org/package=metap>
#'
#' @export
#'
#' @examples
#' p <- c(0.01, 0.02, 0.03, 0.04, 0.05)
#' minimump(p)
#' minimump(p, alpha = 0.01)
#' minimump(p, log_p = TRUE)
minimump <- function(p, alpha = 0.05, log_p = FALSE) {
  res <- wilkinsonp(p, r = 1, alpha = alpha, log_p = log_p)
  res
}

#' @title Mean P-value
#'
#' @md
#' @inheritParams wilkinsonp
#'
#' @return A list with z-statistic `z`, combined P-value `p`, and valid input P-values `validp`.
#'
#' @references
#' Edgington, E. S. (1972). A normal curve method for combining probability values
#' from independent experiments. *Journal of Psychology*, 82(1), 85-89.
#' \doi{10.1080/00223980.1972.9916970}
#'
#' Dewey, M. (2024). metap: Meta-Analysis of Significance Values.
#' <https://CRAN.R-project.org/package=metap>
#'
#' @export
#'
#' @examples
#' p <- c(0.01, 0.02, 0.03, 0.04, 0.05)
#' meanp(p)
meanp <- function(p) {
  keep <- is.finite(p) & (p >= 0) & (p <= 1)
  invalid <- sum(keep) < 4
  validp <- p[keep]
  if (invalid) {
    log_message(
      "Must have at least four valid P-values",
      message_type = "warning"
    )
    res <- list(
      z = NA_real_,
      p = NA_real_,
      validp = validp
    )
  } else {
    pi <- mean(validp)
    k <- length(validp)
    z <- (0.5 - pi) * sqrt(12 * k)
    if (k != length(p)) {
      log_message(
        "Some studies omitted",
        message_type = "warning"
      )
    }
    res <- list(
      z = z,
      p = stats::pnorm(z, lower.tail = FALSE),
      validp = validp
    )
  }
  res
}

#' @title Sum P-value
#'
#' @md
#' @inheritParams wilkinsonp
#'
#' @return A list with combined P-value `p`, conservative bound `conservativep`,
#'   and valid input P-values `validp`.
#'
#' @references
#' Edgington, E. S. (1972). An additive method for combining probability values
#' from independent experiments. *Journal of Psychology*, 80(2), 351-363.
#' \doi{10.1080/00223980.1972.9924813}
#'
#' Dewey, M. (2024). metap: Meta-Analysis of Significance Values.
#' <https://CRAN.R-project.org/package=metap>
#'
#' @export
#'
#' @examples
#' p <- c(0.01, 0.02, 0.03, 0.04, 0.05)
#' sump(p)
sump <- function(p) {
  keep <- is.finite(p) & (p >= 0) & (p <= 1)
  invalid <- sum(keep) < 2
  if (invalid) {
    log_message(
      "Must have at least two valid P-values",
      message_type = "warning"
    )
    res <- list(
      p = NA_real_,
      conservativep = NA_real_,
      validp = p[keep]
    )
  } else {
    validp <- p[keep]
    sigmap <- sum(validp)
    k <- length(validp)
    conservativep <- exp(k * log(sigmap) - lgamma(k + 1))
    nterm <- floor(sigmap) + 1
    denom <- lfactorial(k)
    i_vec <- 1:nterm
    terms <- lchoose(k, i_vec - 1) +
      k * log(sigmap - i_vec + 1) -
      denom
    pm_vec <- 2 * ((i_vec %% 2) == 1) - 1
    psum <- sum(pm_vec * exp(terms))
    if (k != length(p)) {
      log_message(
        "Some studies omitted",
        message_type = "warning"
      )
    }
    if (sigmap > 20) {
      log_message(
        "Likely to be unreliable, check with another method",
        message_type = "warning"
      )
    }
    res <- list(
      p = psum,
      conservativep = conservativep,
      validp = validp
    )
  }
  res
}

#' @title Vote P-value
#'
#' @md
#' @inheritParams wilkinsonp
#'
#' @return A list with combined P-value `p`, positive vote count `pos`, negative
#'   vote count `neg`, `alpha`, and valid input P-values `validp`.
#'
#' @references
#' Becker, B. J. (1994). Combining significance levels. In *The Handbook of
#' Research Synthesis* (pp. 215-230). Russell Sage Foundation.
#'
#' Dewey, M. (2024). metap: Meta-Analysis of Significance Values.
#' <https://CRAN.R-project.org/package=metap>
#'
#' @export
#'
#' @examples
#' p <- c(0.01, 0.02, 0.03, 0.04, 0.05)
#' votep(p)
#' votep(p, alpha = 0.01)
votep <- function(p, alpha = 0.5) {
  alpha <- ifelse(alpha > 1, alpha / 100, alpha)
  if (any(is.na(alpha) | alpha <= 0 | alpha >= 1)) {
    log_message(
      "{.arg alpha} must lie strictly between 0 and 1",
      message_type = "error"
    )
  }
  keep <- is.finite(p) & (p >= 0) & (p <= 1)
  alp <- vector("numeric", 2)
  if (alpha <= 0.5) {
    alp[1] <- alpha
    alp[2] <- 1 - alpha
  } else {
    alp[2] <- alpha
    alp[1] <- 1 - alpha
  }
  invalid <- sum(keep) < 2
  if (invalid) {
    log_message(
      "Must have at least two valid P-values",
      message_type = "warning"
    )
    res <- list(
      p = NA_real_,
      pos = NA_integer_,
      neg = NA_integer_,
      alpha = alpha,
      validp = p[keep]
    )
  } else {
    validp <- p[keep]
    k <- length(validp)
    pos <- sum(1L * (validp < alp[1]))
    neg <- sum(1L * (validp > alp[2]))
    if (k != length(p)) {
      log_message(
        "Some studies omitted",
        message_type = "warning"
      )
    }
    if ((pos + neg) <= 0) {
      log_message(
        "All P-values are within specified limits of alpha",
        message_type = "warning"
      )
      p <- 1
    } else {
      p <- stats::binom.test(
        pos,
        pos + neg,
        0.5,
        alternative = "greater"
      )$p.value
    }
    res <- list(
      p = p,
      pos = pos,
      neg = neg,
      alpha = alpha,
      validp = validp
    )
  }
  res
}

#' @title Maximum depth of a list
#'
#' @md
#' @param x A list.
#' @param depth The depth of the list.
#'
#' @return A single numeric value giving the maximum nesting depth.
#'
#' @export
#'
#' @examples
#' x <- list(
#'   a = list(b = list(c = 1)),
#'   d = list(e = list(f = 2))
#' )
#' max_depth(x)
max_depth <- function(x, depth = 0) {
  if (is.list(x)) {
    return(max(unlist(lapply(x, max_depth, depth + 1))))
  } else {
    return(depth)
  }
}

#' @title Detect outliers using MAD (Median Absolute Deviation)
#'
#' @md
#' @param x Numeric vector.
#' @param nmads Number of MADs from the median to define the boundaries for outliers.
#' Default is `2.5`.
#' @param constant Constant factor to convert the MAD to a standard deviation.
#' Default is `1.4826`, which is consistent with the MAD of a normal distribution.
#' @param type Type of outliers to detect.
#' Available options are `"both"`, `"lower"`, or `"higher"`.
#' If `type` is `"both"`, it detects both lower and higher outliers.
#' If `type` is `"lower"`, it detects only lower outliers.
#' If `type` is `"higher"`, it detects only higher outliers.
#'
#' @return Numeric vector of indices indicating the positions of outliers in `x`.
#'
#' @export
#'
#' @examples
#' x <- c(1, 2, 3, 4, 5, 100)
#' is_outlier(x) # returns 6
#'
#' x <- c(3, 4, 5, NA, 6, 7)
#' is_outlier(x, nmads = 1.5, type = "lower") # returns 4
#'
#' x <- c(10, 20, NA, 15, 35)
#' is_outlier(x, nmads = 2, type = "higher") # returns 3, 5
is_outlier <- function(
  x,
  nmads = 2.5,
  constant = 1.4826,
  type = c("both", "lower", "higher")
) {
  type <- match.arg(type, c("both", "lower", "higher"))
  mad <- stats::mad(x, constant = constant, na.rm = TRUE)
  upper <- stats::median(x, na.rm = TRUE) + nmads * mad
  lower <- stats::median(x, na.rm = TRUE) - nmads * mad
  if (type == "both") {
    out <- which(x > upper | x < lower)
  }
  if (type == "lower") {
    out <- which(x < lower)
  }
  if (type == "higher") {
    out <- which(x > upper)
  }
  out <- c(which(is.na(x)), out)
  return(out)
}

#' @title Check CI environment
#'
#' @md
#' @return
#' A logical value.
#'
#' @export
#'
#' @examples
#' check_ci_env()
check_ci_env <- function() {
  if (interactive()) {
    return(TRUE)
  }

  github_actions <- Sys.getenv("GITHUB_ACTIONS", unset = "")
  github_workflow <- Sys.getenv("GITHUB_WORKFLOW", unset = "")

  if (nzchar(github_actions) && github_actions == "true") {
    if (nzchar(github_workflow) && tolower(github_workflow) == "pkgdown") {
      return(TRUE)
    }
  }

  return(FALSE)
}

#' @title Check if the system is running on Apple Silicon
#'
#' @md
#' @return
#' A logical value.
#'
#' @export
#'
#' @examples
#' is_apple_silicon()
is_apple_silicon <- function() {
  is_osx() &&
    identical(tolower(Sys.info()[["machine"]]), "arm64")
}

#' @title Check if the operating system is Linux
#'
#' @md
#' @return
#' A logical value.
#'
#' @export
#'
#' @examples
#' is_linux()
is_linux <- function() {
  identical(tolower(Sys.info()[["sysname"]]), "linux")
}

#' @title Check if the operating system is macOS
#'
#' @md
#' @return
#' A logical value.
#'
#' @export
#'
#' @examples
#' is_osx()
is_osx <- function() {
  identical(tolower(Sys.info()[["sysname"]]), "darwin")
}

#' @title Check if the operating system is Windows
#'
#' @md
#' @return
#' A logical value.
#'
#' @export
#'
#' @examples
#' is_windows()
is_windows <- function() {
  identical(.Platform$OS.type, "windows")
}

validate_logical_scalar <- function(value, name) {
  if (!is.logical(value) || length(value) != 1L || is.na(value)) {
    log_message(
      "{.arg {name}} must be TRUE or FALSE",
      message_type = "error"
    )
  }
  invisible(value)
}

validate_nonneg_limit <- function(value, name) {
  if (
    !is.numeric(value) ||
      length(value) != 1L ||
      is.na(value) ||
      value < 0 ||
      (!is.finite(value) && !identical(value, Inf))
  ) {
    log_message(
      "{.arg {name}} must be a single non-negative number or {.val Inf}",
      message_type = "error"
    )
  }
  invisible(value)
}

validate_positive_int_scalar <- function(value, name) {
  if (
    !is.numeric(value) ||
      length(value) != 1L ||
      !is.finite(value) ||
      value < 1 ||
      value > .Machine$integer.max ||
      value != floor(value)
  ) {
    log_message(
      "{.arg {name}} must be a single positive integer",
      message_type = "error"
    )
  }
  as.integer(value)
}

format_mib <- function(bytes) {
  format(round(bytes / 1024^2, 1), nsmall = 1)
}
