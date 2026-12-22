# Changelog

## thisutils (development version)

- **fix**: Search all configured libraries in
  [`check_pkg_status()`](https://mengxu98.github.io/thisutils/reference/check_pkg_status.md)
  and compare exact versions against the first installation found.
- **perf**: Skip CPU detection for `detect_cores(max_threads = 1)` when
  no session count is supplied.

## thisutils 0.5.4

CRAN release: 2026-12-18

- **feat**: Add `check_r(strict = TRUE)` to stop with installation
  guidance when a package is unavailable. Preserve the position of
  `verbose`.
- **feat**: Add
  [`sum_columns_by_group()`](https://mengxu98.github.io/thisutils/reference/sum_columns_by_group.md)
  to sum columns in first-seen group order while preserving sparse
  inputs.
- **fix**: Preserve the original worker error when
  [`parallelize_fun()`](https://mengxu98.github.io/thisutils/reference/parallelize_fun.md)
  reports messages containing braces, line breaks or empty strings.

## thisutils 0.5.3

CRAN release: 2026-10-28

- **feat**:
  - Add
    [`fit_trends()`](https://mengxu98.github.io/thisutils/reference/fit_trends.md)
    for GAM and PreTSA trends, with fit scores, peak and valley times,
    and raw and adjusted P-values. Optional fitted values and bounds
    follow input order. GAM bounds use +/- 2 standard errors on the link
    scale. PreTSA bounds equal the fitted values.
  - Add
    [`local_verbose()`](https://mengxu98.github.io/thisutils/reference/local_verbose.md)
    to set `log_message.verbose` for the calling scope and restore it on
    exit.
  - Add `--demo` to the Python and Shell `log_message` scripts,
    replacing the standalone examples.
- **compatibility**:
  - Replace `inst/python/` with `inst/scripts/` for Python and Shell
    helpers. The scripts ignore `LOG_MESSAGE_VERBOSE`, default to
    visible output, and honour `NO_COLOR`.
  - `ask` prompts and `error` signals remain active with
    `verbose = FALSE` in R, Python, and Shell. R uses explicit
    `verbose`, then `options(log_message.verbose)`, then visible output.
  - [`invoke_fun()`](https://mengxu98.github.io/thisutils/reference/invoke_fun.md)
    builds calls faster and requires a list, pairlist, or `NULL` for
    argument values. Calls with arguments use a child environment that
    contains side effects and temporary symbols. Captured calls leave
    large objects in that environment and may be unreplayable. String
    function names and explicit missing arguments retain their
    behaviour.
- **fix**:
  - Keep nonconstant zero-sum features in PreTSA trend significance
    tests and return a P-value of one for constant features.
  - Include zero values in
    [`fast_aggregate()`](https://mengxu98.github.io/thisutils/reference/fast_aggregate.md)
    means and align them with
    [`aggregate_matrix()`](https://mengxu98.github.io/thisutils/reference/aggregate_matrix.md)
    means.
  - Apply grouped maximum, minimum, and custom summaries separately to
    each column, preserving dimensions and names for single-row groups.
  - Preserve missing values when sparse maxima use `na.rm = FALSE`, and
    respect symmetric and triangular sparse matrix storage.
  - Recognize pak’s `github::` prefix in installed repository metadata
    when checking package sources, avoiding unnecessary reinstallation.
  - Keep the original
    [`check_r()`](https://mengxu98.github.io/thisutils/reference/check_r.md)
    installation error when the optional `remotes` package is not
    installed.
  - Report PSOCK worker exits during send or result collection as
    `parallelize_worker_error` across locales. Propagate the original
    serialization error when the worker is alive.

## thisutils 0.5.2

- **feat**:
  - Add `%|||%` for `NULL` or zero-length fallbacks. `%ss%` remains
    `NULL`-only so it does not mask rlang `%||%`.
  - Add
    [`detect_cores()`](https://mengxu98.github.io/thisutils/reference/detect_cores.md),
    which reports the number of CPU cores and clamps it to an optional
    `max_threads` bound, falling back to `1` when the probe fails.
    Supplying `num_session` gives the worker-count heuristic that
    [`parallelize_fun()`](https://mengxu98.github.io/thisutils/reference/parallelize_fun.md)
    uses, so core detection lives in one place.
  - Add
    [`col_maxs()`](https://mengxu98.github.io/thisutils/reference/col_maxs.md),
    [`row_maxs()`](https://mengxu98.github.io/thisutils/reference/row_maxs.md),
    [`fast_aggregate()`](https://mengxu98.github.io/thisutils/reference/fast_aggregate.md),
    and
    [`aggregate_matrix()`](https://mengxu98.github.io/thisutils/reference/aggregate_matrix.md)
    for dense and sparse matrices. Sparse maxima treat implicit zeros as
    zero.
- **perf**:
  - Reduce scheduling and data transfer overhead in parallel batches.
    Verbose output summarizes up to 20 distinct errors and results
    retain all errors.
- **fix**:
  - Collapse vector results in
    [`parse_inline_expressions()`](https://mengxu98.github.io/thisutils/reference/parse_inline_expressions.md)
    to a single string so inline formatting can report the original
    error.

## thisutils 0.5.0

CRAN release: 2026-08-21

- **compatibility**:
  - Preserve the historical `matrix_to_table(keep_zero = TRUE)` default.
    Compact table output remains an explicit choice.
  - `run_sparse_topk_by_column()` still ranks stored entries and fills
    missing ranks with `NA` indices and zero values.
    `run_sparse_topk_stored()` fills both indices and values with `NA`.
    `run_sparse_topk()` includes implicit zeros by default.
- **feat**:
  - Add `run_dense_topk()` with an explicit `by = "col"` or `by = "row"`
    direction and a decreasing top-k default.
  - Add `run_sparse_topk()` and `run_sparse_topk_stored()` with an
    explicit `by = "col"` or `by = "row"` direction. The earlier
    column-wise names remain available as compatibility wrappers.
  - Allow `parallelize_fun(verbose = TRUE, progress = FALSE)` to retain
    standardized
    [`log_message()`](https://mengxu98.github.io/thisutils/reference/log_message.md)
    lifecycle output without a dynamic terminal progress bar.
  - Make Pearson
    [`sparse_cor()`](https://mengxu98.github.io/thisutils/reference/sparse_cor.md)
    blockwise and add correlation threshold, dense working-memory, and
    opt-in sparse output-size controls. The output limit defaults to
    `Inf` for compatibility. Spearman and Kendall paths now check their
    dense allocation boundary before conversion.
  - Expose exact LISI neighbor-search strategy, C++ thread count, and
    dense input-memory controls through
    [`compute_lisi()`](https://mengxu98.github.io/thisutils/reference/compute_lisi.md).
- **fix**:
  - Recompute unstable row variances for dense and sparse inputs.
  - Replace infinite correlations with zero when `remove_inf = TRUE`.
  - Preserve the original worker error when reporting structured or
    matrix inputs.

## thisutils 0.4.9

CRAN release: 2026-08-04

- **fix**: Signal R warnings from
  `log_message(message_type = "warning")` so handlers and
  `options(warn = 2)` work.

## thisutils 0.4.8

- **feat**: Add
  [`classification_metrics_compute()`](https://mengxu98.github.io/thisutils/reference/classification_metrics_compute.md)
  and column-wise top-k selection for dense and sparse matrices.
- **fix**: Default
  [`check_r()`](https://mengxu98.github.io/thisutils/reference/check_r.md)
  to hard dependencies only. Report installation errors once per package
  and retry with `remotes` if `pak` cannot parse GitHub package
  metadata.

## thisutils 0.4.6

- **breaking**: Remove `compute_simpson_index()`.

## thisutils 0.4.5

CRAN release: 2026-04-24

- **feat**: Add
  [`collapse_sparse_rows()`](https://mengxu98.github.io/thisutils/reference/collapse_sparse_rows.md)
  to aggregate rows by group while preserving sparsity and row order.
- **compatibility**: Remove the `hnsw` backend from
  [`compute_lisi()`](https://mengxu98.github.io/thisutils/reference/compute_lisi.md).
  Automatic selection now favors the exact backend only for very small
  inputs.
- **fix**: Preserve parallel result order, allow explicit `verbose`
  overrides and keep startup quiet in non-interactive sessions.
- **fix**: Handle constant and zero-sum vectors in
  [`normalization()`](https://mengxu98.github.io/thisutils/reference/normalization.md).
  Align dense and sparse conversions for explicit zeros and duplicate
  coordinates.

## thisutils 0.4.4

CRAN release: 2026-04-02

- **feat**: Add
  [`compute_lisi()`](https://mengxu98.github.io/thisutils/reference/compute_lisi.md)
  for per-cell diversity scores and `log_message(expr = ...)` for
  capturing output, messages and warnings.
- **feat**: Group repeated errors in
  [`parallelize_fun()`](https://mengxu98.github.io/thisutils/reference/parallelize_fun.md)
  and set the default `progress_bar_width` to 10.
- **fix**: Preserve result length and order across worker counts and
  handle missing physical core counts.

## thisutils 0.4.2

CRAN release: 2026-02-23

- **feat**: Add
  [`check_ci_env()`](https://mengxu98.github.io/thisutils/reference/check_ci_env.md)
  for CI and pkgdown detection,
  [`is_outlier()`](https://mengxu98.github.io/thisutils/reference/is_outlier.md)
  for MAD-based filtering and
  [`check_pkg_status()`](https://mengxu98.github.io/thisutils/reference/check_pkg_status.md)
  for package and version checks.

## thisutils 0.4.1

- **docs**: Remove the installation examples from
  [`check_r()`](https://mengxu98.github.io/thisutils/reference/check_r.md).

## thisutils 0.4.0

- **feat**: Add
  [`check_r()`](https://mengxu98.github.io/thisutils/reference/check_r.md)
  to install packages from CRAN, Bioconductor or GitHub with optional
  version constraints. Add
  [`remove_r()`](https://mengxu98.github.io/thisutils/reference/remove_r.md)
  to remove packages from a selected library.

## thisutils 0.3.9

- **fix**: Preserve valid Imports and Suggests lists when
  [`add_pkg_file()`](https://mengxu98.github.io/thisutils/reference/add_pkg_file.md)
  adds `cli`.

## thisutils 0.3.8

- **feat**: Improve logo fallback in
  [`add_pkg_file()`](https://mengxu98.github.io/thisutils/reference/add_pkg_file.md)
  and show version, date and website in generated startup messages.

## thisutils 0.3.7

- **fix**: Preserve dimension names in matrix conversions and omit
  explicit zeros in sparse output.
- **perf**: Speed up `matrix_to_table(keep_zero = TRUE)`.

## thisutils 0.3.6

CRAN release: 2026-01-08

- **fix**: Resolve the CRAN check warning about `ATTRIB`.

## thisutils 0.3.5

- **feat**: Add
  [`get_namespace_fun()`](https://mengxu98.github.io/thisutils/reference/get_namespace_fun.md)
  and simplify progress reporting in
  [`parallelize_fun()`](https://mengxu98.github.io/thisutils/reference/parallelize_fun.md).

## thisutils 0.3.4

- **feat**: Add interactive prompts with
  `log_message(message_type = "ask")` and shorten progress labels for
  parallel tasks.

## thisutils 0.3.3

- **feat**: Expose message formatting and package generation helpers
  used by
  [`log_message()`](https://mengxu98.github.io/thisutils/reference/log_message.md)
  and
  [`add_pkg_file()`](https://mengxu98.github.io/thisutils/reference/add_pkg_file.md).

## thisutils 0.3.2

- **compatibility**: Default `timestamp_style` to `FALSE` in
  [`log_message()`](https://mengxu98.github.io/thisutils/reference/log_message.md).

## thisutils 0.3.1

CRAN release: 2025-11-17

- **docs**: Use HTTPS for
  [`figlet()`](https://mengxu98.github.io/thisutils/reference/figlet.md)
  references.

## thisutils 0.3.0

- **feat**: Add `plain_text` to
  [`log_message()`](https://mengxu98.github.io/thisutils/reference/log_message.md)
  to omit message prefixes and formatting.

## thisutils 0.2.5

- **perf**: Speed up sparsity checks, normalization and P-value
  combination.
- **fix**: Generate `@useDynLib` only for packages with a `src/`
  directory.

## thisutils 0.2.4

- **feat**: Format non-character objects, including data frames, in
  [`log_message()`](https://mengxu98.github.io/thisutils/reference/log_message.md).

## thisutils 0.2.3

- **perf**: Convert `dgCMatrix` inputs in
  [`matrix_to_table()`](https://mengxu98.github.io/thisutils/reference/matrix_to_table.md)
  without allocating a dense matrix.
- **fix**: Apply the same absolute threshold and `keep_zero` rules in R
  and C++.

## thisutils 0.2.2

- **feat**: Show vector names and values in
  [`parallelize_fun()`](https://mengxu98.github.io/thisutils/reference/parallelize_fun.md)
  progress messages.

## thisutils 0.2.1

- **feat**: Check `cli` dependencies and pkgdown configuration in
  [`add_pkg_file()`](https://mengxu98.github.io/thisutils/reference/add_pkg_file.md).

## thisutils 0.2.0

CRAN release: 2025-10-06

- **feat**: Add
  [`get_verbose()`](https://mengxu98.github.io/thisutils/reference/get_verbose.md)
  and respect verbosity settings in package startup messages.
- **fix**: Correct brace escaping in
  [`parse_inline_expressions()`](https://mengxu98.github.io/thisutils/reference/parse_inline_expressions.md).

## thisutils 0.1.9

- **breaking**: Remove `list_figlet_fonts()` and `rescale()`.

## thisutils 0.1.7

- **feat**: Add `clean_result` to
  [`parallelize_fun()`](https://mengxu98.github.io/thisutils/reference/parallelize_fun.md),
  [`parse_inline_expressions()`](https://mengxu98.github.io/thisutils/reference/parse_inline_expressions.md)
  for inline expressions and a `"running"` message type for
  [`log_message()`](https://mengxu98.github.io/thisutils/reference/log_message.md).
- **compatibility**: Simplify
  [`add_pkg_file()`](https://mengxu98.github.io/thisutils/reference/add_pkg_file.md)
  by reading package metadata automatically.

## thisutils 0.1.6

- **feat**: Add
  [`wilkinsonp()`](https://mengxu98.github.io/thisutils/reference/wilkinsonp.md),
  [`maximump()`](https://mengxu98.github.io/thisutils/reference/maximump.md),
  [`minimump()`](https://mengxu98.github.io/thisutils/reference/minimump.md),
  [`meanp()`](https://mengxu98.github.io/thisutils/reference/meanp.md),
  [`votep()`](https://mengxu98.github.io/thisutils/reference/votep.md)
  and [`sump()`](https://mengxu98.github.io/thisutils/reference/sump.md)
  for combining P values. Add
  [`max_depth()`](https://mengxu98.github.io/thisutils/reference/max_depth.md)
  for nested lists.

## thisutils 0.1.5

CRAN release: 2025-09-11

- **feat**: Read package information from `DESCRIPTION` in
  [`add_pkg_file()`](https://mengxu98.github.io/thisutils/reference/add_pkg_file.md).

## thisutils 0.1.4

- **breaking**: Remove `str_wrap()`.

## thisutils 0.1.3

Maintenance release.

## thisutils 0.1.1

- **feat**: Add
  [`matrix_process()`](https://mengxu98.github.io/thisutils/reference/matrix_process.md).

## thisutils 0.0.9

- **feat**: Add
  [`matrix_to_table()`](https://mengxu98.github.io/thisutils/reference/matrix_to_table.md)
  and
  [`table_to_matrix()`](https://mengxu98.github.io/thisutils/reference/table_to_matrix.md)
  for matrix and table conversion.
- **breaking**: Rename `sparse` to `return_sparse` in
  [`as_matrix()`](https://mengxu98.github.io/thisutils/reference/as_matrix.md).

## thisutils 0.0.8

- **docs**: Update function documentation.
