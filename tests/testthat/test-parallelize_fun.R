local_parallel_test_workers <- function(workers = 2L, .env = parent.frame()) {
  workers <- min(2L, as.integer(workers))
  testthat::local_mocked_bindings(
    detect_cores = function(cores = NULL, num_session = NULL, ...) {
      min(as.integer(workers), as.integer(cores), as.integer(num_session))
    },
    .package = "thisutils",
    .env = .env
  )
}

parallel_fork_tests_enabled <- function() {
  .Platform$OS.type != "windows" &&
    !identical(Sys.getenv("R_COVR"), "true")
}

test_that("timed-out PSOCK tasks close worker connections", {
  local_parallel_test_workers()

  observed <- NULL
  warnings <- character()
  withCallingHandlers(
    {
      observed <- tryCatch(
        suppressMessages(
          parallelize_fun(
            1:2,
            function(x) {
              Sys.sleep(5)
              x
            },
            cores = 2,
            backend = "psock",
            timeout = 0.2,
            verbose = FALSE
          )
        ),
        error = identity
      )
      gc()
    },
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  expect_s3_class(observed, "parallelize_timeout")
  expect_false(any(grepl(
    "closing unused connection",
    warnings,
    fixed = TRUE
  )))
})

test_that("parallelize_fun works with single core", {
  result <- suppressMessages(
    parallelize_fun(1:3, function(x) x^2, verbose = FALSE)
  )
  expect_equal(length(result), 3)
  expect_equal(result[[1]], 1)
  expect_equal(result[[2]], 4)
  expect_equal(result[[3]], 9)
})

test_that("parallelize_fun preserves historical positional arguments", {
  result <- suppressMessages(
    parallelize_fun(
      1:2,
      identity,
      1L,
      "unused_export",
      FALSE,
      FALSE,
      10L,
      "[test] ",
      FALSE
    )
  )

  expect_identical(unname(unlist(result)), 1:2)
})

test_that("parallelize_fun handles errors with clean_result = FALSE", {
  expect_warning(
    result <- suppressMessages(
      parallelize_fun(
        1:3,
        function(x) {
          if (x == 2) {
            stop("fail")
          }
          x
        },
        verbose = FALSE,
        throw_error = FALSE
      )
    ),
    "Found 1 failed result"
  )
  expect_equal(length(result), 3)
  expect_true(inherits(result[[2]], "parallelize_error"))
})

test_that("parallelize_fun handles errors with clean_result = TRUE", {
  expect_warning(
    result <- suppressMessages(
      parallelize_fun(
        1:3,
        function(x) {
          if (x == 2) {
            stop("fail")
          }
          x
        },
        clean_result = TRUE,
        verbose = FALSE,
        throw_error = FALSE
      )
    ),
    "Found 1 failed result"
  )
  expect_equal(length(result), 2)
})

test_that("parallelize_fun preserves names for named vectors", {
  x <- c(a = 1, b = 2, c = 3)
  result <- suppressMessages(
    parallelize_fun(x, function(v) v^2, verbose = FALSE)
  )
  expect_equal(names(result), c("a", "b", "c"))
})

test_that("parallelize_fun names output with values for unnamed vectors", {
  result <- suppressMessages(
    parallelize_fun(1:3, function(x) x^2, verbose = FALSE)
  )
  expect_equal(names(result), c("1", "2", "3"))
})

test_that("parallelize_fun does not set names for list inputs", {
  result <- suppressMessages(
    parallelize_fun(list(1, 2, 3), function(x) x^2, verbose = FALSE)
  )
  expect_null(names(result))
})

test_that("parallelize_fun handles empty and singleton inputs", {
  empty <- suppressMessages(
    parallelize_fun(integer(), identity, cores = 8, verbose = FALSE)
  )
  singleton <- suppressMessages(
    parallelize_fun(
      list(list(value = 1L)),
      identity,
      cores = 8,
      backend = "psock",
      verbose = FALSE
    )
  )

  expect_identical(empty, list())
  expect_identical(singleton, list(list(value = 1L)))
})

test_that("PSOCK matches sequential results for heterogeneous inputs", {
  local_parallel_test_workers(workers = 4L)
  x <- list(
    1:5,
    c(NA_real_, NaN, Inf, -Inf, 0),
    c("a", NA_character_, "\u4E2D\u6587"),
    as.raw(c(0, 127, 255)),
    matrix(seq_len(12), nrow = 3),
    data.frame(a = 1:3, b = c(TRUE, FALSE, NA)),
    NULL
  )
  worker <- function(value) {
    list(
      class = class(value),
      type = typeof(value),
      length = length(value),
      value = value
    )
  }

  sequential <- suppressMessages(
    parallelize_fun(x, worker, cores = 1, verbose = FALSE)
  )
  psock <- suppressMessages(
    parallelize_fun(
      x,
      worker,
      cores = 4,
      backend = "psock",
      verbose = FALSE
    )
  )

  expect_identical(psock, sequential)
})

test_that("PSOCK preserves order at a larger task count", {
  local_parallel_test_workers(workers = 4L)
  x <- seq_len(4096L)

  result <- suppressMessages(
    parallelize_fun(
      x,
      function(i) as.integer((i * 17L) %% 997L),
      cores = 4,
      backend = "psock",
      verbose = FALSE
    )
  )

  expect_identical(
    unname(unlist(result, use.names = FALSE)),
    as.integer((x * 17L) %% 997L)
  )
})

test_that("parallelize_fun restores cli options on error", {
  old_show <- getOption("cli.progress_show_after")
  old_clear <- getOption("cli.progress_clear")
  tryCatch(
    parallelize_fun(
      1:3,
      function(x) {
        stop("intentional error")
      },
      verbose = TRUE,
      throw_error = FALSE
    ),
    error = function(e) NULL,
    message = function(m) NULL
  )
  expect_equal(getOption("cli.progress_show_after"), old_show)
  expect_equal(getOption("cli.progress_clear"), old_clear)
})

test_that("parallelize_fun with verbose progress bar", {
  expect_message(
    parallelize_fun(1:3, function(x) x^2, verbose = TRUE)
  )
})

test_that("verbose lifecycle messages can be emitted without dynamic progress", {
  messages <- character()
  result <- withCallingHandlers(
    parallelize_fun(
      1:3,
      function(x) x^2,
      verbose = TRUE,
      progress = FALSE,
      timestamp_format = ""
    ),
    message = function(condition) {
      messages <<- c(messages, conditionMessage(condition))
      invokeRestart("muffleMessage")
    }
  )
  messages <- cli::ansi_strip(paste(messages, collapse = "\n"))

  expect_identical(unname(unlist(result)), c(1, 4, 9))
  expect_match(messages, "Using 1 core", fixed = TRUE)
  expect_match(messages, "Building results", fixed = TRUE)
  expect_false(grepl("Completed", messages, fixed = TRUE))
})

test_that("parallel progress bar uses supplied width", {
  bar <- parallel_progress_bar(6, 10, 12L)
  expect_equal(nchar(cli::ansi_strip(bar)), 12)
})

test_that("parallel progress bar falls back to default width", {
  bar <- parallel_progress_bar(6, 10)
  expect_equal(nchar(cli::ansi_strip(bar)), 10)
})

test_that("parallelize_fun preserves input order for multi-core execution", {
  local_parallel_test_workers()

  result <- suppressMessages(
    parallelize_fun(1:6, function(x) x, cores = 2, verbose = TRUE)
  )

  expect_equal(unname(unlist(result)), 1:6)
  expect_equal(names(result), as.character(1:6))
})

test_that("parallelize_fun preserves input order for multi-core execution without verbose", {
  local_parallel_test_workers()

  result <- suppressMessages(
    parallelize_fun(1:6, function(x) x * 2, cores = 2, verbose = FALSE)
  )

  expect_equal(unname(unlist(result)), (1:6) * 2)
  expect_equal(names(result), as.character(1:6))
})

test_that("parallelize_fun handles uneven multi-core workloads in verbose mode", {
  local_parallel_test_workers()

  delays <- c(0.15, 0.01, 0.12, 0.02, 0.08, 0.01)
  result <- suppressMessages(
    parallelize_fun(
      1:6,
      function(x) {
        Sys.sleep(delays[[x]])
        x
      },
      cores = 2,
      verbose = TRUE
    )
  )

  expect_equal(unname(unlist(result)), 1:6)
  expect_equal(names(result), as.character(1:6))
})

test_that("parallelize_fun exports requested dependencies in multi-core mode", {
  local_parallel_test_workers()

  offset <- 5
  add_offset <- function(x) x + offset

  result <- suppressMessages(
    parallelize_fun(
      1:4,
      add_offset,
      cores = 2,
      verbose = FALSE,
      export_fun = "offset"
    )
  )

  expect_equal(unname(unlist(result)), 6:9)
  expect_equal(names(result), as.character(1:4))
})

test_that("detect_cores reports a usable core count and honours max_threads", {
  detected <- detect_cores()
  expect_type(detected, "integer")
  expect_length(detected, 1L)
  expect_gte(detected, 1L)

  expect_identical(detect_cores(max_threads = 1), 1L)
  expect_lte(detect_cores(max_threads = 2), 2L)
  expect_gte(detect_cores(max_threads = 2), 1L)

  expect_identical(detect_cores(max_threads = NA_integer_), 1L)
  expect_identical(detect_cores(max_threads = 0), 1L)
  expect_identical(detect_cores(max_threads = -3), 1L)
  expect_identical(detect_cores(logical = FALSE) >= 1L, TRUE)
})

test_that("parallelize_fun normalizes invalid and oversized core requests", {
  invalid <- suppressMessages(
    parallelize_fun(1:3, identity, cores = NA, verbose = FALSE)
  )
  oversized <- suppressMessages(
    parallelize_fun(1:2, identity, cores = 128, verbose = FALSE)
  )

  expect_identical(unname(unlist(invalid)), 1:3)
  expect_identical(unname(unlist(oversized)), 1:2)
})

test_that("parallelize_fun preserves NULL results on a single core", {
  result <- suppressMessages(
    parallelize_fun(
      1:3,
      function(x) if (x == 2) NULL else x,
      verbose = FALSE
    )
  )

  expect_length(result, 3)
  expect_equal(result[[1]], 1)
  expect_null(result[[2]])
  expect_equal(result[[3]], 3)
})

test_that("parallel task chunks are bounded and preserve every input index", {
  chunks <- parallel_task_chunks(total = 1000L, cores = 4L, timeout = Inf)

  expect_lte(length(chunks), 16L)
  expect_identical(unlist(chunks, use.names = FALSE), seq_len(1000L))
  expect_true(all(lengths(chunks) > 0L))
})

test_that("finite task timeouts disable batching", {
  chunks <- parallel_task_chunks(total = 20L, cores = 4L, timeout = 1)

  expect_length(chunks, 20L)
  expect_identical(unlist(chunks, use.names = FALSE), seq_len(20L))
  expect_true(all(lengths(chunks) == 1L))
})

test_that("seed produces identical streams across worker counts", {
  local_parallel_test_workers(workers = 4L)

  worker <- function(i) c(runif(3), rnorm(2))
  sequential <- suppressMessages(
    parallelize_fun(1:40, worker, cores = 1, seed = 123, verbose = FALSE)
  )
  psock_two <- suppressMessages(
    parallelize_fun(
      1:40,
      worker,
      cores = 2,
      backend = "psock",
      seed = 123,
      verbose = FALSE
    )
  )
  psock_four <- suppressMessages(
    parallelize_fun(
      1:40,
      worker,
      cores = 4,
      backend = "psock",
      seed = 123,
      verbose = FALSE
    )
  )

  expect_identical(sequential, psock_two)
  expect_identical(psock_two, psock_four)
  expect_equal(
    length(unique(vapply(
      psock_four,
      function(value) value[[1L]],
      numeric(1)
    ))),
    40L
  )

  if (parallel_fork_tests_enabled()) {
    fork <- suppressMessages(
      parallelize_fun(
        1:40,
        worker,
        cores = 4,
        backend = "fork",
        seed = 123,
        verbose = FALSE
      )
    )
    expect_identical(sequential, fork)
  }
})

test_that("seed restores the caller random-number state", {
  set.seed(987)
  state_before <- get(".Random.seed", envir = globalenv(), inherits = FALSE)

  suppressMessages(
    parallelize_fun(
      1:20,
      function(i) runif(5),
      cores = 2,
      backend = "psock",
      seed = 42,
      verbose = FALSE
    )
  )

  expect_identical(
    get(".Random.seed", envir = globalenv(), inherits = FALSE),
    state_before
  )
})

test_that("seed restores caller state after a PSOCK timeout", {
  local_parallel_test_workers()
  set.seed(654)
  state_before <- get(".Random.seed", envir = globalenv(), inherits = FALSE)

  condition <- tryCatch(
    suppressMessages(
      parallelize_fun(
        1:2,
        function(i) {
          runif(1)
          Sys.sleep(5)
          i
        },
        cores = 2,
        backend = "psock",
        timeout = 0.2,
        seed = 42,
        verbose = FALSE
      )
    ),
    error = identity
  )

  expect_s3_class(condition, "parallelize_timeout")
  expect_identical(
    get(".Random.seed", envir = globalenv(), inherits = FALSE),
    state_before
  )
})

test_that("seeded results remain stable when some inputs fail", {
  local_parallel_test_workers(workers = 4L)
  worker <- function(i) {
    value <- c(runif(2), rnorm(2))
    if (i %% 11L == 0L) {
      stop("expected seeded failure")
    }
    value
  }

  expect_warning(
    sequential <- suppressMessages(
      parallelize_fun(
        1:500,
        worker,
        cores = 1,
        seed = 20260731,
        throw_error = FALSE,
        verbose = FALSE
      )
    ),
    "Found 45 failed results"
  )
  expect_warning(
    psock <- suppressMessages(
      parallelize_fun(
        1:500,
        worker,
        cores = 4,
        backend = "psock",
        seed = 20260731,
        throw_error = FALSE,
        verbose = FALSE
      )
    ),
    "Found 45 failed results"
  )

  expect_identical(psock, sequential)
  expect_identical(
    unname(which(vapply(psock, inherits, logical(1), "parallelize_error"))),
    which(seq_len(500L) %% 11L == 0L)
  )
})

test_that("seed validation rejects invalid values", {
  expect_error(
    parallelize_fun(1:2, identity, seed = NA, verbose = FALSE),
    "`seed` must be NULL or a single integer"
  )
  expect_error(
    parallelize_fun(1:2, identity, seed = c(1, 2), verbose = FALSE),
    "`seed` must be NULL or a single integer"
  )
  expect_error(
    parallelize_fun(1:2, identity, seed = 1.5, verbose = FALSE),
    "`seed` must be NULL or a single integer"
  )
})

test_that("parallel worker liveness checks do not terminate the process", {
  cl <- parallel::makePSOCKcluster(1L)
  on.exit(try(parallel::stopCluster(cl), silent = TRUE), add = TRUE)
  worker_pid <- parallel::clusterCall(cl, Sys.getpid)[[1L]]

  expect_true(parallel_process_alive(worker_pid))
  expect_identical(parallel::clusterCall(cl, function() TRUE), list(TRUE))
})

test_that("PSOCK launcher temporary files are scoped and removed", {
  skip_if(.Platform$OS.type != "windows")
  local_parallel_test_workers()

  old_tmpdir <- Sys.getenv("TMPDIR", unset = NA_character_)
  before <- Sys.glob(file.path(tempdir(), "thisutils-psock-*"))
  result <- suppressMessages(
    parallelize_fun(
      1:2,
      identity,
      cores = 2,
      backend = "psock",
      verbose = FALSE
    )
  )

  expect_identical(unname(unlist(result)), 1:2)
  expect_identical(
    Sys.getenv("TMPDIR", unset = NA_character_),
    old_tmpdir
  )
  expect_setequal(
    Sys.glob(file.path(tempdir(), "thisutils-psock-*")),
    before
  )
})

test_that("the auto backend always uses PSOCK", {
  local_parallel_test_workers()

  expect_identical(parallel_backend("auto"), "psock")
  main_pid <- Sys.getpid()
  worker_pids <- suppressMessages(
    parallelize_fun(
      1:4,
      function(x) Sys.getpid(),
      cores = 2,
      verbose = FALSE
    )
  )

  expect_true(all(vapply(worker_pids, is.integer, logical(1))))
  expect_false(main_pid %in% unlist(worker_pids, use.names = FALSE))
})

test_that("parallelize_fun resolves a supplied closure before PSOCK serialization", {
  local_parallel_test_workers()

  add_offset <- local({
    offset <- 11L
    function(x) x + offset
  })
  result <- suppressMessages(
    parallelize_fun(
      1:6,
      add_offset,
      cores = 2,
      backend = "psock",
      verbose = FALSE
    )
  )

  expect_identical(unname(unlist(result)), 12:17)
})

test_that("repeated PSOCK calls use the latest closure state", {
  local_parallel_test_workers()
  worker_env <- new.env(parent = baseenv())
  worker_env$offset <- 10L
  worker <- function(x) x + offset
  environment(worker) <- worker_env

  first <- suppressMessages(
    parallelize_fun(
      1:4,
      worker,
      cores = 2,
      backend = "psock",
      verbose = FALSE
    )
  )
  worker_env$offset <- 100L
  second <- suppressMessages(
    parallelize_fun(
      1:4,
      worker,
      cores = 2,
      backend = "psock",
      verbose = FALSE
    )
  )

  expect_identical(unname(unlist(first)), 11:14)
  expect_identical(unname(unlist(second)), 101:104)
})

test_that("parallelize_fun reuses PSOCK workers", {
  local_parallel_test_workers()

  worker_pids <- suppressMessages(
    parallelize_fun(
      1:12,
      function(x) Sys.getpid(),
      cores = 2,
      verbose = FALSE
    )
  )

  expect_lte(length(unique(unlist(worker_pids))), 2L)
})

test_that("completed PSOCK calls leave no worker processes", {
  local_parallel_test_workers()
  pid_base <- tempfile("thisutils-completed-worker-")
  on.exit(unlink(Sys.glob(paste0(pid_base, ".*"))), add = TRUE)
  worker <- local({
    path <- pid_base
    function(i) {
      file.create(paste0(path, ".", Sys.getpid()))
      i
    }
  })

  result <- suppressMessages(
    parallelize_fun(
      1:8,
      worker,
      cores = 2,
      backend = "psock",
      verbose = FALSE
    )
  )

  worker_files <- Sys.glob(paste0(pid_base, ".*"))
  worker_pids <- as.integer(substring(worker_files, nchar(pid_base) + 2L))
  expect_identical(unname(unlist(result)), 1:8)
  expect_length(worker_pids, 2L)
  expect_length(
    parallel_wait_for_workers(worker_pids, timeout = 1),
    0L
  )
})

test_that("PSOCK worker closures do not capture task inputs", {
  inputs <- lapply(seq_len(4L), function(i) {
    rep.int(as.raw(i), 256L * 1024L)
  })
  worker_fun <- function(x) length(x)
  environment(worker_fun) <- list2env(
    list(),
    parent = baseenv()
  )
  worker_task <- parallel_make_psock_worker_task(worker_fun)

  expect_identical(
    ls(environment(worker_task), all.names = TRUE),
    "fun"
  )
  expect_identical(
    unname(unlist(worker_task(2:3, inputs[2:3], NULL))),
    rep(256L * 1024L, 2L)
  )
  expect_lt(length(serialize(worker_task, NULL)), 100 * 1024)
})

test_that("nested PSOCK support uses a compact self-contained function", {
  nested_parallelize <- parallel_make_nested_parallelize_fun()
  nested_env <- environment(nested_parallelize)

  expect_true(is.function(nested_parallelize))
  expect_true(all(
    c(
      "parallelize_fun",
      "parallel_worker_depth",
      "parallel_validate_timeout",
      "parallel_elapsed",
      "detect_cores"
    ) %in%
      ls(nested_env, all.names = TRUE)
  ))
  expect_lt(length(serialize(nested_parallelize, NULL)), 100 * 1024)

  old_options <- options(thisutils.parallel.depth = 1L)
  on.exit(options(old_options), add = TRUE)
  result <- nested_parallelize(
    1:3,
    identity,
    cores = 2L,
    backend = "psock",
    verbose = FALSE,
    progress = FALSE
  )

  expect_identical(unname(unlist(result)), 1:3)
})

test_that("task batches suppress worker messages and warnings", {
  worker_task <- parallel_make_psock_worker_task(
    function(x) {
      message("worker message")
      warning("worker warning")
      x
    }
  )
  messages <- capture.output(
    result <- suppressWarnings(worker_task(1:3, 1:3, NULL)),
    type = "message"
  )

  expect_length(messages, 0L)
  expect_identical(unname(unlist(result)), 1:3)
})

test_that("PSOCK suppresses worker conditions across multi-input batches", {
  local_parallel_test_workers()
  messages <- character()
  warnings <- character()

  result <- withCallingHandlers(
    parallelize_fun(
      seq_len(40L),
      function(i) {
        message("worker message ", i)
        warning("worker warning ", i)
        i
      },
      cores = 2,
      backend = "psock",
      verbose = FALSE
    ),
    message = function(condition) {
      messages <<- c(messages, conditionMessage(condition))
      invokeRestart("muffleMessage")
    },
    warning = function(condition) {
      warnings <<- c(warnings, conditionMessage(condition))
      invokeRestart("muffleWarning")
    }
  )

  expect_identical(unname(unlist(result)), seq_len(40L))
  expect_length(messages, 0L)
  expect_length(warnings, 0L)
})

test_that("local PSOCK workers use native serialization", {
  observed <- NULL
  fake_cluster <- structure(list(), class = c("SOCKcluster", "cluster"))
  testthat::local_mocked_bindings(
    makePSOCKcluster = function(...) {
      observed <<- list(...)
      fake_cluster
    },
    .package = "parallel"
  )

  cl <- make_parallel_psock_cluster(2L)
  on.exit(remove_parallel_cluster_tempdir(cl), add = TRUE)

  expect_identical(observed[[1L]], 2L)
  expect_false(observed[["useXDR"]])
})

test_that("parallelize_fun supports explicit fork and PSOCK backends", {
  skip_on_os("windows")
  skip_on_covr()
  local_parallel_test_workers()

  is_fork <- function(backend) {
    suppressMessages(
      parallelize_fun(
        1:4,
        function(x) getFromNamespace("isChild", "parallel")(),
        cores = 2,
        backend = backend,
        verbose = FALSE
      )
    )
  }

  expect_true(all(unlist(is_fork("fork"))))
  expect_false(any(unlist(is_fork("psock"))))
})

test_that("the fork backend is rejected clearly on Windows", {
  skip_if(.Platform$OS.type != "windows")

  expect_error(
    parallel_backend("fork"),
    "fork backend is unavailable on Windows"
  )
})

test_that("parallel tasks fail within the requested timeout", {
  local_parallel_test_workers()

  started <- proc.time()[["elapsed"]]

  expect_error(
    suppressMessages(
      parallelize_fun(
        1:2,
        function(x) {
          Sys.sleep(30)
          x
        },
        cores = 2,
        backend = "psock",
        timeout = 0.3,
        verbose = FALSE
      )
    ),
    class = "parallelize_timeout"
  )

  expect_lt(proc.time()[["elapsed"]] - started, 10)
})

test_that("parallel calls fail within the total timeout", {
  local_parallel_test_workers()

  started <- proc.time()[["elapsed"]]
  expect_error(
    suppressMessages(
      parallelize_fun(
        1:20,
        function(x) {
          Sys.sleep(0.2)
          x
        },
        cores = 2,
        backend = "psock",
        total_timeout = 0.5,
        verbose = FALSE
      )
    ),
    class = "parallelize_total_timeout"
  )
  expect_lt(proc.time()[["elapsed"]] - started, 10)
})

test_that("single-core total timeout is enforced between inputs", {
  started <- proc.time()[["elapsed"]]
  expect_error(
    suppressMessages(
      parallelize_fun(
        1:10,
        function(x) {
          Sys.sleep(0.1)
          x
        },
        cores = 1,
        total_timeout = 0.25,
        verbose = FALSE
      )
    ),
    class = "parallelize_total_timeout"
  )
  expect_lt(proc.time()[["elapsed"]] - started, 2)
})

test_that("total timeout validates its input", {
  expect_error(
    parallelize_fun(1:2, identity, total_timeout = 0, verbose = FALSE),
    "`total_timeout` must be a positive number or Inf"
  )
})

test_that("the earliest timeout deadline determines the error class", {
  local_parallel_test_workers()

  task_first <- tryCatch(
    suppressMessages(
      parallelize_fun(
        1:2,
        function(x) {
          Sys.sleep(5)
          x
        },
        cores = 2,
        backend = "psock",
        timeout = 0.2,
        total_timeout = 10,
        verbose = FALSE
      )
    ),
    error = identity
  )
  total_first <- tryCatch(
    suppressMessages(
      parallelize_fun(
        1:2,
        function(x) {
          Sys.sleep(5)
          x
        },
        cores = 2,
        backend = "psock",
        timeout = 10,
        total_timeout = 0.2,
        verbose = FALSE
      )
    ),
    error = identity
  )

  expect_s3_class(task_first, "parallelize_timeout")
  expect_s3_class(total_first, "parallelize_total_timeout")
})

test_that("total timeouts leave no worker processes", {
  local_parallel_test_workers()

  observed_pids <- integer()
  original_terminate_parallel_cluster <- terminate_parallel_cluster
  testthat::local_mocked_bindings(
    terminate_parallel_cluster = function(cl, worker_pids, force = FALSE) {
      observed_pids <<- worker_pids
      original_terminate_parallel_cluster(cl, worker_pids, force = force)
    },
    .package = "thisutils"
  )

  expect_error(
    suppressMessages(
      parallelize_fun(
        1:4,
        function(x) {
          Sys.sleep(10)
          x
        },
        cores = 2,
        backend = "psock",
        total_timeout = 2,
        verbose = FALSE
      )
    ),
    class = "parallelize_total_timeout"
  )

  expect_gte(length(observed_pids), 1L)
  expect_false(any(vapply(
    observed_pids,
    parallel_process_alive,
    logical(1)
  )))
})

test_that("timed-out PSOCK tasks leave no worker processes", {
  local_parallel_test_workers()

  pid_base <- tempfile("thisutils-timeout-worker-")
  on.exit(unlink(Sys.glob(paste0(pid_base, ".*"))), add = TRUE)

  expect_error(
    suppressMessages(
      parallelize_fun(
        1:2,
        function(x) {
          file.create(paste0(pid_base, ".", Sys.getpid()))
          Sys.sleep(5)
          x
        },
        cores = 2,
        backend = "psock",
        timeout = 0.5,
        verbose = FALSE
      )
    ),
    class = "parallelize_timeout"
  )

  worker_files <- Sys.glob(paste0(pid_base, ".*"))
  worker_pids <- as.integer(substring(worker_files, nchar(pid_base) + 2L))
  expect_length(worker_pids, 2L)
  expect_false(any(vapply(worker_pids, parallel_process_alive, logical(1))))
})

test_that("send failures are classified without connection message text", {
  expect_false(
    parallel_rethrow_send_error(integer(), identity, list(1L), 1L)
  )
  expect_false(
    parallel_rethrow_send_error(1L, identity, list(1L), 1L)
  )

  suppressMessages(trace(
    serialize,
    quote(stop("cannot serialize this payload")),
    print = FALSE
  ))
  on.exit(suppressMessages(untrace(serialize)), add = TRUE)

  expect_true(
    parallel_rethrow_send_error(integer(), identity, list(1L), 1L)
  )
  expect_false(
    parallel_rethrow_send_error(1L, identity, list(1L), 1L)
  )
})

test_that("warning-to-error send failures stay send failures", {
  old <- options(warn = 2)
  on.exit(options(old), add = TRUE)

  fun <- function() 1
  environment(fun) <- as.environment("package:stats")
  expect_true(
    parallel_rethrow_send_error(integer(), fun, list(1L), 1L)
  )
  expect_false(
    parallel_rethrow_send_error(1L, fun, list(1L), 1L)
  )
})

test_that("fatal workers fail promptly with a worker error", {
  local_parallel_test_workers()

  backends <- if (parallel_fork_tests_enabled()) {
    c("fork", "psock")
  } else {
    "psock"
  }

  for (backend in backends) {
    pid_base <- tempfile(paste0("thisutils-fatal-", backend, "-worker-"))
    on.exit(unlink(Sys.glob(paste0(pid_base, ".*"))), add = TRUE)
    started <- proc.time()[["elapsed"]]
    expect_error(
      suppressMessages(
        parallelize_fun(
          1:2,
          function(x) {
            file.create(paste0(pid_base, ".", Sys.getpid()))
            if (x == 1L) {
              if (.Platform$OS.type == "windows") {
                q(save = "no", status = 3L, runLast = FALSE)
              } else {
                tools::pskill(Sys.getpid(), tools::SIGKILL)
              }
            }
            Sys.sleep(5)
            x
          },
          cores = 2,
          backend = backend,
          timeout = 10,
          verbose = FALSE
        )
      ),
      class = "parallelize_worker_error"
    )
    expect_lt(proc.time()[["elapsed"]] - started, 8)

    worker_files <- Sys.glob(paste0(pid_base, ".*"))
    worker_pids <- as.integer(substring(worker_files, nchar(pid_base) + 2L))
    expect_gte(length(worker_pids), 1L)
    expect_false(any(vapply(
      worker_pids,
      parallel_process_alive,
      logical(1)
    )))
  }
})

test_that("single-core and parallel modes keep the same mixed-result contract", {
  local_parallel_test_workers()

  run_backend <- function(backend, verbose, cores = 2L) {
    suppressWarnings(
      suppressMessages(
        parallelize_fun(
          1:8,
          function(x) {
            if (x %in% c(3L, 7L)) {
              stop("expected failure")
            }
            if (x == 5L) {
              return(NULL)
            }
            x * 2L
          },
          cores = cores,
          backend = backend,
          verbose = verbose,
          throw_error = FALSE
        )
      )
    )
  }

  sequential <- run_backend("auto", verbose = FALSE, cores = 1L)
  psock <- run_backend("psock", verbose = FALSE)
  progress <- run_backend("psock", verbose = TRUE)

  expect_identical(sequential, psock)
  expect_identical(psock, progress)
  expect_true(inherits(psock[[3L]], "parallelize_error"))
  expect_null(psock[[5L]])

  if (parallel_fork_tests_enabled()) {
    fork <- run_backend("fork", verbose = FALSE)
    fork_progress <- run_backend("fork", verbose = TRUE)
    expect_identical(sequential, fork)
    expect_identical(fork, fork_progress)
  }
})

test_that("nested fork calls retain the outer call context", {
  skip_on_os("windows")
  skip_on_covr()
  local_parallel_test_workers()

  result <- suppressMessages(
    parallelize_fun(
      1:4,
      function(i) {
        inner <- parallelize_fun(
          1:3,
          function(j) i + j,
          cores = 2,
          verbose = FALSE
        )
        unname(unlist(inner))
      },
      cores = 2,
      verbose = FALSE
    )
  )

  expect_identical(
    unname(result),
    list(2:4, 3:5, 4:6, 5:7)
  )
})

test_that("nested PSOCK calls resolve parallelize_fun in global closures", {
  local_parallel_test_workers()

  worker <- function(i) {
    unname(unlist(parallelize_fun(
      1:3,
      function(j) i + j,
      cores = 2,
      verbose = FALSE
    )))
  }
  environment(worker) <- globalenv()

  result <- suppressMessages(
    parallelize_fun(
      1:4,
      worker,
      cores = 2,
      backend = "psock",
      verbose = FALSE
    )
  )

  expect_identical(unname(result), list(2:4, 3:5, 4:6, 5:7))
})

test_that("nested PSOCK calls work from source-only global environments", {
  skip_on_covr()
  source_files <- sort(list.files(
    testthat::test_path("..", "..", "R"),
    pattern = "[.]R$",
    full.names = TRUE
  ))
  skip_if_not(
    length(source_files) > 0L,
    "package source files are unavailable in the installed test tree"
  )

  result <- callr::r(
    function(source_files) {
      for (path in source_files) {
        sys.source(path, envir = globalenv())
      }
      worker <- function(i) {
        unname(unlist(get("parallelize_fun", envir = globalenv())(
          1:3,
          function(j) i + j,
          cores = 2,
          backend = "psock",
          verbose = FALSE,
          progress = FALSE
        )))
      }
      environment(worker) <- globalenv()

      get("parallelize_fun", envir = globalenv())(
        1:4,
        worker,
        cores = 2,
        backend = "psock",
        verbose = FALSE,
        progress = FALSE
      )
    },
    args = list(source_files = source_files),
    libpath = .libPaths()
  )

  expect_identical(unname(result), list(2:4, 3:5, 4:6, 5:7))
})

test_that("worker depth is scoped to each task", {
  local_parallel_test_workers()
  old_options <- options(thisutils.parallel.depth = NULL)
  on.exit(options(old_options), add = TRUE)

  depths <- suppressMessages(
    parallelize_fun(
      1:8,
      function(i) {
        depth <- getOption("thisutils.parallel.depth", 0L)
        options(thisutils.parallel.depth = 99L)
        depth
      },
      cores = 2,
      backend = "psock",
      verbose = FALSE
    )
  )

  expect_identical(unname(unlist(depths)), rep(1L, 8L))
  expect_null(getOption("thisutils.parallel.depth"))
})

test_that("worker depth is isolated between tasks in the same batch", {
  local_parallel_test_workers()

  depths <- suppressMessages(
    parallelize_fun(
      seq_len(40L),
      function(i) {
        depth <- getOption("thisutils.parallel.depth", 0L)
        options(thisutils.parallel.depth = 99L)
        depth
      },
      cores = 2,
      backend = "psock",
      verbose = FALSE
    )
  )

  expect_identical(unname(unlist(depths)), rep(1L, 40L))
})

test_that("failed tasks do not leak worker state within a batch", {
  local_parallel_test_workers()
  failed_indices <- c(7L, 14L, 21L, 28L, 35L)

  expect_warning(
    result <- suppressMessages(
      parallelize_fun(
        seq_len(40L),
        function(i) {
          depth <- getOption("thisutils.parallel.depth", 0L)
          options(thisutils.parallel.depth = 99L)
          if (i %% 7L == 0L) {
            stop("expected batch failure")
          }
          depth
        },
        cores = 2,
        backend = "psock",
        verbose = FALSE
      )
    ),
    "Found 5 failed results"
  )

  expect_identical(
    unname(unlist(result[-failed_indices])),
    rep(1L, 35L)
  )
  for (i in failed_indices) {
    expect_s3_class(result[[i]], "parallelize_error")
    expect_identical(result[[i]]$index, i)
    expect_identical(result[[i]]$input, i)
    expect_identical(result[[i]]$error, "expected batch failure")
  }
})

test_that("an interrupted PSOCK call cleans workers and can be followed by another call", {
  skip_on_os("windows")
  skip_on_covr()
  local_parallel_test_workers()

  main_pid <- Sys.getpid()
  interrupter <- callr::r_bg(
    function(main_pid) {
      Sys.sleep(0.8)
      tools::pskill(main_pid, tools::SIGINT)
    },
    args = list(main_pid = main_pid)
  )
  on.exit(interrupter$kill(), add = TRUE)

  interrupted <- tryCatch(
    {
      parallelize_fun(
        1:4,
        function(i) {
          Sys.sleep(2)
          i
        },
        cores = 2,
        backend = "psock",
        verbose = FALSE
      )
      NULL
    },
    interrupt = identity
  )

  expect_s3_class(interrupted, "interrupt")
  expect_length(getFromNamespace("children", "parallel")(), 0L)
  expect_identical(
    unname(unlist(parallelize_fun(
      1:3,
      identity,
      cores = 2,
      backend = "psock",
      verbose = FALSE
    ))),
    1:3
  )
})

test_that("an externally interrupted fork call reaps workers", {
  skip_on_os("windows")
  skip_on_covr()

  marker <- tempfile("thisutils-fork-worker-")
  worker <- callr::r_bg(
    function(libpaths, marker) {
      .libPaths(libpaths)
      library(thisutils)

      testthat::local_mocked_bindings(
        detect_cores = function(cores = NULL, num_session = NULL, ...) {
          min(2L, as.integer(cores), as.integer(num_session))
        },
        .package = "thisutils"
      )

      interrupted <- tryCatch(
        parallelize_fun(
          1:4,
          function(i) {
            file.create(marker)
            Sys.sleep(30)
            i
          },
          cores = 2,
          backend = "fork",
          verbose = FALSE
        ),
        interrupt = identity
      )

      Sys.sleep(0.2)
      child_handles <- ps::ps_children(
        ps::ps_handle(Sys.getpid()),
        recursive = FALSE
      )
      child_statuses <- vapply(
        child_handles,
        function(handle) {
          tryCatch(ps::ps_status(handle), error = function(e) "gone")
        },
        character(1)
      )
      follow_up <- unname(unlist(parallelize_fun(
        1:3,
        identity,
        cores = 2,
        backend = "fork",
        verbose = FALSE
      )))

      list(
        interrupted = inherits(interrupted, "interrupt"),
        child_statuses = unname(child_statuses),
        follow_up = follow_up
      )
    },
    args = list(libpaths = .libPaths(), marker = marker),
    stdout = "|",
    stderr = "|"
  )
  on.exit(
    {
      if (worker$is_alive()) {
        worker$kill()
      }
      unlink(marker)
    },
    add = TRUE
  )

  deadline <- Sys.time() + 20
  while (!file.exists(marker) && worker$is_alive() && Sys.time() < deadline) {
    Sys.sleep(0.05)
  }
  expect_true(file.exists(marker))
  expect_true(worker$is_alive())

  worker$interrupt()
  worker$wait(timeout = 20000)
  expect_false(worker$is_alive())
  expect_identical(worker$get_exit_status(), 0L)

  result <- worker$get_result()
  expect_true(result$interrupted)
  expect_false(any(result$child_statuses == "zombie"))
  expect_identical(result$follow_up, 1:3)
})

test_that("verbose error reporting groups repeated failures", {
  messages <- character()
  result <- withCallingHandlers(
    parallelize_fun(
      c(a = 1L, b = 2L, c = 3L, d = 4L, e = 5L, f = 6L, g = 7L, h = 8L),
      function(x) {
        if (x %% 2L == 0L) {
          stop("even failure")
        }
        stop("odd failure")
      },
      cores = 1,
      verbose = TRUE,
      throw_error = TRUE
    ),
    message = function(m) {
      messages <<- c(messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    },
    warning = function(w) invokeRestart("muffleWarning")
  )

  combined <- paste(messages, collapse = "\n")
  expect_true(grepl("Error details", combined, fixed = TRUE))
  expect_true(grepl("even failure", combined, fixed = TRUE))
  expect_true(grepl("odd failure", combined, fixed = TRUE))
  expect_true(grepl("and 1 more", combined, fixed = TRUE))
  expect_true(all(vapply(result, inherits, logical(1), "parallelize_error")))
})

test_that("verbose error reporting caps distinct error details", {
  messages <- character()
  result <- withCallingHandlers(
    parallelize_fun(
      seq_len(30L),
      function(x) stop(sprintf("unique failure %02d", x)),
      cores = 1,
      verbose = TRUE,
      progress = FALSE,
      timestamp_format = ""
    ),
    message = function(m) {
      messages <<- c(messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    },
    warning = function(w) invokeRestart("muffleWarning")
  )

  combined <- cli::ansi_strip(paste(messages, collapse = "\n"))
  expect_match(
    combined,
    "10 additional distinct error types omitted",
    fixed = TRUE
  )
  expect_true(all(vapply(result, inherits, logical(1), "parallelize_error")))
})

test_that("verbose error reporting summarizes structured named inputs", {
  messages <- character()
  tasks <- list(
    first_matrix = matrix(seq_len(12), nrow = 3),
    second_matrix = matrix(seq_len(20), nrow = 4)
  )

  result <- withCallingHandlers(
    parallelize_fun(
      tasks,
      function(x) stop("expected matrix failure"),
      cores = 1,
      verbose = TRUE,
      progress = FALSE,
      timestamp_format = ""
    ),
    message = function(m) {
      messages <<- c(messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    },
    warning = function(w) invokeRestart("muffleWarning")
  )

  combined <- cli::ansi_strip(paste(messages, collapse = "\n"))
  expect_match(combined, "expected matrix failure", fixed = TRUE)
  expect_match(combined, "first_matrix", fixed = TRUE)
  expect_match(combined, "second_matrix", fixed = TRUE)
  expect_true(all(vapply(result, inherits, logical(1), "parallelize_error")))
})

test_that("verbose error reporting handles multiline messages, braces, empty errors, and special labels", {
  messages <- character()
  tasks <- c("task{1}" = 1L, "task\n2" = 2L, "task3" = 3L, "task4" = 4L)

  result <- withCallingHandlers(
    parallelize_fun(
      tasks,
      function(x) {
        if (x == 1L) {
          stop("BiocParallel errors\n  1 remote errors, element index: 1")
        }
        if (x == 2L) {
          stop("unexpected '{' and {stop('must not eval')} in expr")
        }
        if (x == 3L) {
          stop("Expecting '}'")
        }
        stop("")
      },
      cores = 1,
      verbose = TRUE,
      progress = FALSE,
      timestamp_format = ""
    ),
    message = function(m) {
      messages <<- c(messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    },
    warning = function(w) invokeRestart("muffleWarning")
  )

  combined <- cli::ansi_strip(paste(messages, collapse = "\n"))
  expect_match(combined, "BiocParallel errors", fixed = TRUE)
  expect_match(combined, "1 remote errors, element index: 1", fixed = TRUE)
  expect_match(
    combined,
    "unexpected '{' and {stop('must not eval')} in expr",
    fixed = TRUE
  )
  expect_match(combined, "Expecting '}'", fixed = TRUE)
  expect_match(combined, "(unknown error)", fixed = TRUE)
  expect_match(combined, "task{1}", fixed = TRUE)
  expect_match(combined, "task 2", fixed = TRUE)
  expect_true(all(vapply(result, inherits, logical(1), "parallelize_error")))
})

test_that("single-core verbose progress handles list inputs", {
  result <- suppressMessages(
    parallelize_fun(list(1, 2, 3), function(x) x * 2L, verbose = TRUE)
  )
  expect_identical(unname(result), list(2, 4, 6))
})

test_that("multi-core verbose progress handles named and list inputs", {
  local_parallel_test_workers()

  named <- suppressMessages(
    parallelize_fun(
      c(a = 1L, b = 2L, c = 3L),
      identity,
      cores = 2,
      backend = "psock",
      verbose = TRUE
    )
  )
  listed <- suppressMessages(
    parallelize_fun(
      list(1, 2, 3),
      identity,
      cores = 2,
      backend = "psock",
      verbose = TRUE
    )
  )

  expect_identical(named, list(a = 1L, b = 2L, c = 3L))
  expect_identical(listed, list(1, 2, 3))
})

test_that("export_fun exports objects referenced from a function environment", {
  local_parallel_test_workers()

  offset <- 4L

  result <- suppressMessages(
    parallelize_fun(
      1:4,
      function(x) x + offset,
      cores = 2,
      backend = "psock",
      export_fun = "offset",
      verbose = FALSE
    )
  )

  expect_identical(unname(unlist(result)), 5:8)
})

test_that("a worker returning an invalid batch raises a worker error", {
  local_parallel_test_workers()

  testthat::local_mocked_bindings(
    parallel_psock_worker_task = function(indices, values, rng_streams) 42L,
    .package = "thisutils"
  )

  expect_error(
    suppressMessages(
      parallelize_fun(
        1:3,
        identity,
        cores = 2,
        backend = "psock",
        verbose = FALSE
      )
    ),
    "Worker returned an invalid task batch"
  )
})

test_that("empty inputs produce no task chunks", {
  expect_identical(
    parallel_task_chunks(total = 0L, cores = 2L, timeout = Inf),
    list()
  )
  expect_identical(
    parallel_task_chunks(total = 0L, cores = 2L, timeout = 1),
    list()
  )
})

test_that("the total deadline is enforced while polling workers", {
  local_parallel_test_workers()

  started <- proc.time()[["elapsed"]]
  expect_error(
    suppressMessages(
      parallelize_fun(
        1:4,
        function(x) {
          Sys.sleep(30)
          x
        },
        cores = 2,
        backend = "psock",
        total_timeout = 0.3,
        verbose = FALSE
      )
    ),
    class = "parallelize_total_timeout"
  )
  expect_lt(proc.time()[["elapsed"]] - started, 10)
})

test_that("dead workers are detected while polling", {
  local_parallel_test_workers()

  testthat::local_mocked_bindings(
    parallel_process_alive = function(pid) FALSE,
    .package = "thisutils"
  )

  expect_error(
    suppressMessages(
      parallelize_fun(
        1:4,
        function(x) {
          Sys.sleep(5)
          x
        },
        cores = 2,
        backend = "psock",
        verbose = FALSE
      )
    ),
    "exited before returning a result"
  )
})

test_that("force cleanup escalates to SIGKILL for surviving workers", {
  local_parallel_test_workers()

  sent_signals <- integer()
  testthat::local_mocked_bindings(
    parallel_signal_workers = function(pids, signal) {
      sent_signals <<- c(sent_signals, as.integer(signal))
      invisible(NULL)
    },
    .package = "thisutils"
  )

  expect_error(
    suppressMessages(
      parallelize_fun(
        1:2,
        function(x) {
          Sys.sleep(2)
          x
        },
        cores = 2,
        backend = "psock",
        timeout = 0.3,
        verbose = FALSE
      )
    ),
    class = "parallelize_timeout"
  )

  final_signal <- if (.Platform$OS.type == "windows") {
    tools::SIGTERM
  } else {
    tools::SIGKILL
  }
  expect_true(tools::SIGTERM %in% sent_signals)
  expect_true(final_signal %in% sent_signals)
})

test_that("scheduler fallback errors clearly when parallel changes", {
  local_parallel_test_workers()

  testthat::local_mocked_bindings(
    get_namespace_fun = function(ns, name) NULL,
    .package = "thisutils"
  )

  expect_error(
    suppressMessages(
      parallelize_fun(1:2, identity, cores = 2, verbose = FALSE)
    ),
    "This R version does not provide the parallel scheduler function"
  )
})

test_that("seed restores a clean random-number state", {
  local_parallel_test_workers()

  has_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (has_seed) {
    saved_seed <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
    rm(".Random.seed", envir = globalenv())
  }
  saved_kind <- RNGkind()
  on.exit(
    {
      do.call(RNGkind, as.list(saved_kind))
      if (has_seed) {
        assign(".Random.seed", saved_seed, envir = globalenv())
      }
    },
    add = TRUE
  )

  suppressMessages(
    parallelize_fun(
      1:6,
      function(i) runif(2),
      cores = 2,
      backend = "psock",
      seed = 7,
      verbose = FALSE
    )
  )

  expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
})

test_that("worker depth falls back for invalid options", {
  old_options <- options(thisutils.parallel.depth = -1L)
  on.exit(options(old_options), add = TRUE)

  expect_identical(parallel_worker_depth(), 0L)
})

test_that("parallel progress bar handles degenerate inputs", {
  expect_equal(nchar(cli::ansi_strip(parallel_progress_bar(6, 10, 0L))), 10)
  expect_identical(parallel_progress_bar(1, 0), "")
  expect_equal(nchar(cli::ansi_strip(parallel_progress_bar(NaN, 10))), 10)
})

test_that("detect_cores handles missing sessions and degenerate hardware", {
  # Without a scheduling context it reports the probe itself, clamped by max_threads.
  expect_gte(detect_cores(), 1L)
  expect_identical(detect_cores(max_threads = 2), min(2L, detect_cores()))

  testthat::local_mocked_bindings(
    detectCores = function(...) 1L,
    .package = "parallel"
  )

  expect_identical(detect_cores(), 1L)
  expect_identical(detect_cores(max_threads = 8), 1L)
  expect_identical(detect_cores(cores = 2, num_session = 4), 1L)
})

test_that("detect_cores honors OMP_THREAD_LIMIT", {
  old_limit <- Sys.getenv("OMP_THREAD_LIMIT", unset = NA_character_)
  on.exit(
    if (is.na(old_limit)) {
      Sys.unsetenv("OMP_THREAD_LIMIT")
    } else {
      Sys.setenv(OMP_THREAD_LIMIT = old_limit)
    },
    add = TRUE
  )
  Sys.setenv(OMP_THREAD_LIMIT = "1")
  expect_identical(detect_cores(), 1L)
  expect_identical(detect_cores(max_threads = 4), 1L)
})

test_that("verbose error reporting survives multi-element list inputs", {
  # Regression: the task label used to evaluate the raw input list inline, so
  # a five-element list grew the message text to length five and crashed the
  # grepl-based replacement loop before error details were reported.
  modules <- lapply(
    paste0("TF", seq_len(4)),
    function(tf) {
      list(
        tf = tf,
        genes = paste0("G", seq_len(40)),
        context = "weight>75%",
        regulation = 1L,
        suffix = "(+)"
      )
    }
  )

  messages <- character()
  result <- withCallingHandlers(
    parallelize_fun(
      modules,
      function(x) stop("worker failure"),
      cores = 1,
      verbose = TRUE,
      progress = FALSE,
      timestamp_format = ""
    ),
    message = function(m) {
      messages <<- c(messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    },
    warning = function(w) invokeRestart("muffleWarning")
  )

  combined <- paste(messages, collapse = "\n")
  expect_true(grepl("worker failure", combined, fixed = TRUE))
  expect_true(all(vapply(result, inherits, logical(1), "parallelize_error")))
})
