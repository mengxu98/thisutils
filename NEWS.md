# thisutils 0.5.5

* **feat**: Compute detection counts, maxima and grouped summaries on sparse matrices.
* **fix**: Search all configured libraries in `check_pkg_status()` and check the version
  of the first installation found.
* **perf**: Reuse package availability checks and skip CPU detection for single-threaded
  calls to `detect_cores()` when no session count is supplied.

# thisutils 0.5.4

* **feat**: Add `check_r(strict = TRUE)` to stop with installation guidance when a
  package is unavailable. Preserve the position of `verbose`.
* **feat**: Add `sum_columns_by_group()` to sum columns in first-seen group order while
  preserving sparse inputs.
* **fix**: Preserve the original worker error when `parallelize_fun()` reports messages
  containing braces, line breaks or empty strings.

# thisutils 0.5.3

* **feat**:
  * Add `fit_trends()` for GAM and PreTSA trends, with fit scores, peak and
    valley times, and raw and adjusted P-values. Optional fitted values and
    bounds follow input order. GAM bounds use +/- 2 standard errors on the
    link scale. PreTSA bounds equal the fitted values.
  * Add `local_verbose()` to set `log_message.verbose` for the calling scope
    and restore it on exit.
  * Add `--demo` to the Python and Shell `log_message` scripts, replacing
    the standalone examples.

* **compatibility**:
  * Replace `inst/python/` with `inst/scripts/` for Python and Shell helpers.
    The scripts ignore `LOG_MESSAGE_VERBOSE`, default to visible output,
    and honour `NO_COLOR`.
  * `ask` prompts and `error` signals remain active with `verbose = FALSE`
    in R, Python, and Shell. R uses explicit `verbose`, then
    `options(log_message.verbose)`, then visible output.
  * `invoke_fun()` builds calls faster and requires a list, pairlist, or `NULL`
    for argument values. Calls with arguments use a child environment that
    contains side effects and temporary symbols. Captured calls leave large
    objects in that environment and may be unreplayable. String function names
    and explicit missing arguments retain their behaviour.

* **fix**:
  * Keep nonconstant zero-sum features in PreTSA trend significance tests and
    return a P-value of one for constant features.
  * Include zero values in `fast_aggregate()` means and align them with
    `aggregate_matrix()` means.
  * Apply grouped maximum, minimum, and custom summaries separately to each
    column, preserving dimensions and names for single-row groups.
  * Preserve missing values when sparse maxima use `na.rm = FALSE`, and
    respect symmetric and triangular sparse matrix storage.
  * Recognize pak's `github::` prefix in installed repository metadata when
    checking package sources, avoiding unnecessary reinstallation.
  * Keep the original `check_r()` installation error when the optional
    `remotes` package is not installed.
  * Report PSOCK worker exits during send or result collection as
    `parallelize_worker_error` across locales. Propagate the original
    serialization error when the worker is alive.

# thisutils 0.5.2

* **feat**:
  * Add `%|||%` for `NULL` or zero-length fallbacks. `%ss%` remains
    `NULL`-only so it does not mask rlang `%||%`.
  * Add `detect_cores()`, which reports the number of CPU cores and clamps it
    to an optional `max_threads` bound, falling back to `1` when the probe
    fails. Supplying `num_session` gives the worker-count heuristic that
    `parallelize_fun()` uses, so core detection lives in one place.
  * Add `col_maxs()`, `row_maxs()`, `fast_aggregate()`, and
    `aggregate_matrix()` for dense and sparse matrices. Sparse maxima treat
    implicit zeros as zero.

* **perf**:
  * Reduce scheduling and data transfer overhead in parallel batches. Verbose
    output summarizes up to 20 distinct errors and results retain all errors.

* **fix**:
  * Collapse vector results in `parse_inline_expressions()` to a single
    string so inline formatting can report the original error.

# thisutils 0.5.0

* **compatibility**:
  * Preserve the historical `matrix_to_table(keep_zero = TRUE)` default.
    Compact table output remains an explicit choice.
  * `run_sparse_topk_by_column()` still ranks stored entries and fills missing
    ranks with `NA` indices and zero values. `run_sparse_topk_stored()` fills
    both indices and values with `NA`. `run_sparse_topk()` includes implicit
    zeros by default.

* **feat**:
  * Add `run_dense_topk()` with an explicit `by = "col"` or `by = "row"`
    direction and a decreasing top-k default.
  * Add `run_sparse_topk()` and `run_sparse_topk_stored()` with an explicit
    `by = "col"` or `by = "row"` direction. The earlier column-wise names
    remain available as compatibility wrappers.
  * Allow `parallelize_fun(verbose = TRUE, progress = FALSE)` to retain
    standardized `log_message()` lifecycle output without a dynamic terminal
    progress bar.
  * Make Pearson `sparse_cor()` blockwise and add correlation threshold, dense
    working-memory, and opt-in sparse output-size controls. The output limit
    defaults to `Inf` for compatibility. Spearman and Kendall paths now check
    their dense allocation boundary before conversion.
  * Expose exact LISI neighbor-search strategy, C++ thread count, and dense
    input-memory controls through `compute_lisi()`.

* **fix**:
  * Recompute unstable row variances for dense and sparse inputs.
  * Replace infinite correlations with zero when `remove_inf = TRUE`.
  * Preserve the original worker error when reporting structured or matrix inputs.

# thisutils 0.4.9

* **fix**: Signal R warnings from `log_message(message_type = "warning")` so handlers
  and `options(warn = 2)` work.

# thisutils 0.4.8

* **feat**: Add `classification_metrics_compute()` and column-wise top-k selection for
  dense and sparse matrices.
* **fix**: Default `check_r()` to hard dependencies only. Report installation errors
  once per package and retry with `remotes` if `pak` cannot parse GitHub package
  metadata.

# thisutils 0.4.6

* **breaking**: Remove `compute_simpson_index()`.

# thisutils 0.4.5

* **feat**: Add `collapse_sparse_rows()` to aggregate rows by group while preserving
  sparsity and row order.
* **compatibility**: Remove the `hnsw` backend from `compute_lisi()`. Automatic
  selection now favors the exact backend only for very small inputs.
* **fix**: Preserve parallel result order, allow explicit `verbose` overrides and keep
  startup quiet in non-interactive sessions.
* **fix**: Handle constant and zero-sum vectors in `normalization()`. Align dense and
  sparse conversions for explicit zeros and duplicate coordinates.

# thisutils 0.4.4

* **feat**: Add `compute_lisi()` for per-cell diversity scores and `log_message(expr =
  ...)` for capturing output, messages and warnings.
* **feat**: Group repeated errors in `parallelize_fun()` and set the default
  `progress_bar_width` to 10.
* **fix**: Preserve result length and order across worker counts and handle missing
  physical core counts.

# thisutils 0.4.2

* **feat**: Add `check_ci_env()` for CI and pkgdown detection, `is_outlier()` for
  MAD-based filtering and `check_pkg_status()` for package and version checks.

# thisutils 0.4.1

* **docs**: Remove the installation examples from `check_r()`.

# thisutils 0.4.0

* **feat**: Add `check_r()` to install packages from CRAN, Bioconductor or GitHub with
  optional version constraints. Add `remove_r()` to remove packages from a selected
  library.

# thisutils 0.3.9

* **fix**: Preserve valid Imports and Suggests lists when `add_pkg_file()` adds `cli`.

# thisutils 0.3.8

* **feat**: Improve logo fallback in `add_pkg_file()` and show version, date and website
  in generated startup messages.

# thisutils 0.3.7

* **fix**: Preserve dimension names in matrix conversions and omit explicit zeros in
  sparse output.
* **perf**: Speed up `matrix_to_table(keep_zero = TRUE)`.

# thisutils 0.3.6

* **fix**: Resolve the CRAN check warning about `ATTRIB`.

# thisutils 0.3.5

* **feat**: Add `get_namespace_fun()` and simplify progress reporting in
  `parallelize_fun()`.

# thisutils 0.3.4

* **feat**: Add interactive prompts with `log_message(message_type = "ask")` and shorten
  progress labels for parallel tasks.

# thisutils 0.3.3

* **feat**: Expose message formatting and package generation helpers used by
  `log_message()` and `add_pkg_file()`.

# thisutils 0.3.2

* **compatibility**: Default `timestamp_style` to `FALSE` in `log_message()`.

# thisutils 0.3.1

* **docs**: Use HTTPS for `figlet()` references.

# thisutils 0.3.0

* **feat**: Add `plain_text` to `log_message()` to omit message prefixes and formatting.

# thisutils 0.2.5

* **perf**: Speed up sparsity checks, normalization and P-value combination.
* **fix**: Generate `@useDynLib` only for packages with a `src/` directory.

# thisutils 0.2.4

* **feat**: Format non-character objects, including data frames, in `log_message()`.

# thisutils 0.2.3

* **perf**: Convert `dgCMatrix` inputs in `matrix_to_table()` without allocating a dense
  matrix.
* **fix**: Apply the same absolute threshold and `keep_zero` rules in R and C++.

# thisutils 0.2.2

* **feat**: Show vector names and values in `parallelize_fun()` progress messages.

# thisutils 0.2.1

* **feat**: Check `cli` dependencies and pkgdown configuration in `add_pkg_file()`.

# thisutils 0.2.0

* **feat**: Add `get_verbose()` and respect verbosity settings in package startup
  messages.
* **fix**: Correct brace escaping in `parse_inline_expressions()`.

# thisutils 0.1.9

* **breaking**: Remove `list_figlet_fonts()` and `rescale()`.

# thisutils 0.1.7

* **feat**: Add `clean_result` to `parallelize_fun()`, `parse_inline_expressions()` for
  inline expressions and a `"running"` message type for `log_message()`.
* **compatibility**: Simplify `add_pkg_file()` by reading package metadata
  automatically.

# thisutils 0.1.6

* **feat**: Add `wilkinsonp()`, `maximump()`, `minimump()`, `meanp()`, `votep()` and
  `sump()` for combining P values. Add `max_depth()` for nested lists.

# thisutils 0.1.5

* **feat**: Read package information from `DESCRIPTION` in `add_pkg_file()`.

# thisutils 0.1.4

* **breaking**: Remove `str_wrap()`.

# thisutils 0.1.3

Maintenance release.

# thisutils 0.1.1

* **feat**: Add `matrix_process()`.

# thisutils 0.0.9

* **feat**: Add `matrix_to_table()` and `table_to_matrix()` for matrix and table
  conversion.
* **breaking**: Rename `sparse` to `return_sparse` in `as_matrix()`.

# thisutils 0.0.8

* **docs**: Update function documentation.
