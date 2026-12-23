test_that("log_message info produces message", {
  expect_message(log_message("test info"))
})

test_that("log_message success produces message", {
  expect_message(log_message("test success", message_type = "success"))
})

test_that("log_message warning produces message", {
  expect_warning(
    expect_message(log_message("Test warning", message_type = "warning")),
    "Test warning"
  )
})

test_that("quiet log_message still signals one warning without a formatted message", {
  old <- options("log_message.verbose")
  on.exit(options(old), add = TRUE)
  for (quiet in c("argument", "option")) {
    options(log_message.verbose = quiet == "argument")
    args <- list("Test {.arg value}", message_type = "warning")
    if (quiet == "argument") {
      args$verbose <- FALSE
    }
    warnings <- character()
    expect_no_message(withCallingHandlers(
      do.call(log_message, args),
      warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ))
    expect_identical(warnings, "Test `value`")
  }
})

test_that("log_message error throws error", {
  expect_error(log_message("test error", message_type = "error"))
})

test_that("log_message respects verbose = FALSE", {
  expect_silent(log_message("silent", verbose = FALSE))
})

test_that("log_message respects global verbose option", {
  old <- options(log_message.verbose = FALSE)
  on.exit(options(old))
  expect_silent(log_message("silent"))
})

test_that("log_message error still throws even when verbose = FALSE", {
  expect_error(
    log_message("err", message_type = "error", verbose = FALSE)
  )
})

test_that("log_message with cli_model = FALSE", {
  expect_message(
    log_message("test", cli_model = FALSE)
  )
})

test_that("log_message with timestamp = FALSE", {
  expect_message(log_message("test", timestamp = FALSE))
})

test_that("log_message with text_color", {
  expect_message(log_message("red text", text_color = "red"))
})

test_that("log_message with text_style", {
  expect_message(log_message("bold text", text_style = "bold"))
})

test_that("log_message with level", {
  expect_message(log_message("indented", level = 2))
})

test_that("log_message with multiline", {
  expect_message(log_message("line1\nline2", multiline_indent = TRUE))
})

test_that("log_message captures expression output and returns value", {
  expect_message(
    result <- log_message(
      expr = {
        cat("triMean is used\n")
        42
      },
      cli_model = FALSE,
      timestamp = FALSE
    ),
    "triMean is used"
  )

  expect_equal(result, 42)
})

test_that("log_message captures expression messages and preserves warning conditions", {
  expect_warning(
    expect_message(
      result <- log_message(
        expr = {
          message("Create a CellChat object")
          warning("Potential issue")
          "ok"
        },
        cli_model = FALSE,
        timestamp = FALSE
      ),
      "Create a CellChat object"
    ),
    "Potential issue"
  )

  expect_equal(result, "ok")
})

test_that("log_message captures cat output without trailing newline", {
  expect_warning(
    expect_message(
      result <- log_message(
        expr = {
          cat("This is standard output")
          message("This is a message")
          warning("This is a warning")
          2
        },
        cli_model = FALSE,
        timestamp = FALSE,
        message_type = "running"
      ),
      "This is standard output"
    ),
    "This is a warning"
  )

  expect_equal(result, 2)
})

test_that("log_message preserves output order for cat without trailing newline", {
  expect_warning(
    captured <- capture.output(
      result <- log_message(
        expr = {
          cat("This is standard output")
          message("This is a message")
          warning("This is a warning")
          2
        },
        cli_model = FALSE,
        timestamp = FALSE,
        message_type = "running"
      ),
      type = "message"
    ),
    "This is a warning"
  )

  expect_equal(
    captured,
    c(
      "RUNNING: This is standard output",
      "RUNNING: This is a message",
      "WARNING: This is a warning"
    )
  )
  expect_equal(result, 2)
})

test_that("log_message evaluates expr silently when verbose is FALSE but preserves warnings", {
  expect_silent(
    result <- log_message(
      expr = {
        cat("hidden output\n")
        message("hidden message")
        7
      },
      verbose = FALSE,
      cli_model = FALSE,
      timestamp = FALSE
    )
  )

  expect_equal(result, 7)

  expect_no_message(
    expect_warning(
      log_message(
        expr = {
          warning("quiet expr warning")
          1
        },
        verbose = FALSE
      ),
      "quiet expr warning"
    )
  )
})

test_that("log_message remaps cli alerts captured from expr", {
  captured <- capture.output(
    log_message(
      expr = {
        cli::cli_alert_info("hello")
        cli::cli_alert_warning("warn")
        cli::cli_alert_success("ok")
        cli::cli_text("plain text")
      },
      cli_model = FALSE,
      timestamp = FALSE,
      message_type = "running"
    ),
    type = "message"
  )

  expect_equal(
    captured,
    c(
      "hello",
      "WARNING: warn",
      "SUCCESS: ok",
      "RUNNING: plain text"
    )
  )
})

test_that("log_message avoids double cli prefixes for expr output", {
  captured <- capture.output(
    log_message(
      expr = {
        cli::cli_alert_info("hello")
        cli::cli_alert_warning("warn")
      },
      cli_model = TRUE,
      timestamp = FALSE
    ),
    type = "message"
  )

  expect_length(captured, 2)
  expect_false(grepl("ℹ .*ℹ ", captured[1]))
  expect_false(grepl("! .*!", captured[2]))
  expect_match(captured[1], "hello$")
  expect_match(captured[2], "warn$")
})

test_that("log_message disallows ask and error message types with expr", {
  expect_error(
    log_message(expr = 1 + 1, message_type = "ask")
  )
  expect_error(
    log_message(expr = 1 + 1, message_type = "error")
  )
})

test_that("log_message errors on invalid level", {
  expect_error(log_message("test", level = -1))
  expect_error(log_message("test", level = 1.5))
})

test_that("log_message errors on same text_color and back_color", {
  expect_error(
    log_message("test", text_color = "red", back_color = "red")
  )
})

test_that("log_message errors on invalid text_style", {
  expect_error(log_message("test", text_style = "nonexistent"))
})

test_that("get_verbose defaults to TRUE", {
  old <- options(log_message.verbose = NULL)
  on.exit(options(old))
  expect_true(get_verbose())
})

test_that("get_verbose respects explicit FALSE", {
  expect_false(get_verbose(verbose = FALSE))
})

test_that("get_verbose respects global option", {
  old <- options(log_message.verbose = FALSE)
  on.exit(options(old))
  expect_false(get_verbose())
})

test_that("local_verbose sets log_message.verbose and restores it", {
  old <- options(log_message.verbose = TRUE)
  on.exit(options(old))
  local({
    local_verbose(FALSE)
    expect_false(get_verbose())
    expect_false(isTRUE(getOption("log_message.verbose")))
  })
  expect_true(isTRUE(getOption("log_message.verbose")))
  expect_true(get_verbose())
})

test_that("get_verbose warns on invalid global option without mutating options", {
  old <- options(log_message.verbose = "invalid")
  on.exit(options(old), add = TRUE)
  expect_warning(val <- get_verbose(), "log_message.verbose")
  expect_true(val)
  expect_identical(getOption("log_message.verbose"), "invalid")
})

test_that("get_verbose gives explicit argument precedence over global option", {
  old <- options(log_message.verbose = FALSE)
  on.exit(options(old))
  expect_true(get_verbose(verbose = TRUE))
})

test_that("log_message explicit verbose overrides global option", {
  old <- options(log_message.verbose = FALSE)
  on.exit(options(old))

  expect_message(
    log_message(
      "visible",
      verbose = TRUE,
      cli_model = FALSE,
      timestamp = FALSE
    ),
    "Visible"
  )
})

test_that("log_message keeps visible expr results visible", {
  captured <- withVisible(
    log_message(
      expr = 1 + 1,
      cli_model = FALSE,
      timestamp = FALSE
    )
  )

  expect_true(captured$visible)
  expect_equal(captured$value, 2)
})

test_that("parse_inline_expressions evaluates expressions", {
  i <- 1
  result <- parse_inline_expressions("{.val {i}}")
  expect_true(grepl("1", result))
})

test_that("parse_inline_expressions handles arithmetic", {
  x <- 5
  y <- 10
  result <- parse_inline_expressions("{.pkg {x + y}}")
  expect_true(grepl("15", result))
})

test_that("log_message preserves original warning condition class and literal braces", {
  custom_warn <- structure(
    list(message = "literal {1 + 1} warning", call = NULL, extra = 42L),
    class = c("custom_test_warning", "warning", "condition")
  )
  caught <- NULL
  withCallingHandlers(
    log_message(
      expr = {
        warning(custom_warn)
        "ok"
      },
      verbose = FALSE
    ),
    warning = function(w) {
      caught <<- w
      invokeRestart("muffleWarning")
    }
  )
  expect_s3_class(caught, "custom_test_warning")
  expect_identical(caught$extra, 42L)
  expect_identical(conditionMessage(caught), "literal {1 + 1} warning")
})

test_that("positional message fragments stay separate from named controls", {
  expect_message(
    log_message("First", " second", timestamp = FALSE),
    "First second"
  )
})
