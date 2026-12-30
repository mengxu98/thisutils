#' @title Check and install R packages
#'
#' @md
#' @inheritParams log_message
#' @param packages Package to be installed.
#' Package source can be *CRAN*, *Bioconductor* or *Github*.
#' By default, the package name is extracted according to the `packages` parameter.
#' @param lib The location of the library directories where to install the packages.
#' @param dependencies Which dependencies to install.
#' Passed to [pak::pkg_install].
#' Default is `NA`, auto install hard dependencies: *Depends*, *Imports*,
#' and *LinkingTo*, excluding *Suggests*.
#' @param force Whether to force the installation of packages.
#' Default is `FALSE`.
#' @param install Whether missing or outdated packages may be installed.
#' Set to `FALSE` for read-only diagnostics. Default is `TRUE` for backward
#' compatibility.
#' @param timeout Maximum installation time in seconds. A finite timeout runs
#' installation in a supervised R subprocess and terminates only that process
#' tree on timeout. Default is `Inf`.
#' @param load Whether to load packages after successful installation.
#' Uses `do.call()` to invoke `library()`.
#' Default is `FALSE`.
#' @param cores Number of workers used by [pak::pkg_install()]. Use `NULL`
#' (the default) to let pak select its worker count automatically.
#' @param strict Whether to stop with an error naming the packages that are
#' still unavailable after the check (and installation, when `install = TRUE`).
#' Use it before code that needs the packages. Default is `FALSE`.
#' @return Named list of logical values indicating package availability.
#'
#' @details GitHub packages are normally installed with `pak`. If `pak` cannot
#' parse a GitHub package's `DESCRIPTION` file, `check_r()` retries that package
#' with the optional `remotes` package. This preserves the fast dependency
#' resolution path while supporting legacy repositories with malformed metadata.
#' When `PKG_SUBPROCESS_TIMEOUT` is unset, the pak subprocess startup window is
#' temporarily increased to 30 seconds and restored before returning.
#'
#' @export
check_r <- function(
  packages,
  lib = .libPaths()[1],
  dependencies = NA,
  force = FALSE,
  install = TRUE,
  timeout = Inf,
  load = FALSE,
  cores = NULL,
  verbose = TRUE,
  strict = FALSE
) {
  validate_logical_scalar(install, "install")
  validate_logical_scalar(strict, "strict")
  if (
    !is.numeric(timeout) ||
      length(timeout) != 1L ||
      is.na(timeout) ||
      timeout <= 0
  ) {
    log_message(
      "{.arg timeout} must be one positive number or Inf",
      message_type = "error"
    )
  }
  packages <- as.character(packages)
  search_libs <- unique(c(lib, .libPaths()))
  plain_names <- length(packages) > 0L &&
    !anyNA(packages) &&
    !any(grepl("[/@=]", packages))
  cached_status <- NULL
  if (plain_names && !isTRUE(force)) {
    unique_names <- unique(packages)
    cached_status <- stats::setNames(
      lapply(unique_names, function(pkg_name) {
        isTRUE(check_pkg_status(pkg_name, version = NULL, lib = search_libs))
      }),
      unique_names
    )
    all_found <- all(vapply(cached_status, isTRUE, logical(1L)))
    if (all_found) {
      if (!isFALSE(verbose)) {
        log_message(
          "{.pkg {unique_names}} installed successfully",
          message_type = "success",
          verbose = verbose
        )
      }
      if (isTRUE(load)) {
        load_packages(unique_names, lib = search_libs, verbose = verbose)
      }
      return(invisible(cached_status))
    }
    if (
      !isTRUE(install) &&
        !isTRUE(strict) &&
        isFALSE(verbose) &&
        !isTRUE(load)
    ) {
      return(invisible(cached_status))
    }
  }
  package_info <- lapply(packages, function(pkg) {
    version <- NULL
    remote <- NULL
    ref <- NULL
    if (grepl("/", pkg)) {
      remote_parts <- strsplit(pkg, split = "@", fixed = TRUE)[[1]]
      remote <- remote_parts[[1]]
      if (length(remote_parts) > 1L) {
        ref <- paste(remote_parts[-1L], collapse = "@")
      }
      pkg_name <- strsplit(remote, split = "/", fixed = TRUE)[[1]][[2]]
    } else {
      pkg_info <- strsplit(pkg, split = "@|==", perl = TRUE)[[1]]
      pkg_name <- pkg_info[[1]]
      if (length(pkg_info) > 1) {
        version <- pkg_info[[2]]
      }
    }
    list(
      package = pkg,
      name = pkg_name,
      version = version,
      remote = remote,
      ref = ref
    )
  })
  package_names <- vapply(package_info, `[[`, character(1), "name")
  unique_names <- unique(package_names)
  package_info <- lapply(unique_names, function(pkg_name) {
    matches <- package_info[package_names == pkg_name]
    remote <- vapply(
      matches,
      function(info) grepl("/", info$package),
      logical(1)
    )
    remote_index <- which(remote)
    matches[[if (length(remote_index) > 0L) remote_index[[1]] else 1L]]
  })
  names(package_info) <- unique_names

  if (!is.null(cores)) {
    old_options <- options(Ncpus = detect_cores(max_threads = cores))
    on.exit(options(old_options), add = TRUE)
  }

  package_available <- function(info) {
    isTRUE(check_pkg_status(
      info$name,
      version = info$version,
      lib = search_libs
    )) &&
      check_r_remote_status(info, lib = search_libs)
  }
  status_list <- if (!is.null(cached_status)) {
    cached_status
  } else {
    lapply(package_info, package_available)
  }
  needs_install <- !vapply(status_list, isTRUE, logical(1)) | isTRUE(force)

  error_details <- list()
  packages_to_install <- vapply(
    package_info[needs_install],
    `[[`,
    character(1),
    "package"
  )
  package_names_to_install <- names(package_info)[needs_install]
  if (length(packages_to_install) > 0L && !isTRUE(install)) {
    for (index in seq_along(packages_to_install)) {
      info <- package_info[[package_names_to_install[[index]]]]
      is_outdated <- !is.null(info$version) &&
        check_pkg_status(info$name, version = NULL, lib = search_libs)
      wrong_remote <- !is.null(info$remote) &&
        check_pkg_status(info$name, version = NULL, lib = search_libs) &&
        !check_r_remote_status(info, lib = search_libs)
      error_details[[info$name]] <- if (wrong_remote) {
        "the installed package does not match the requested GitHub source and installation is disabled"
      } else if (is_outdated) {
        "the installed version does not satisfy the request and installation is disabled"
      } else {
        "the package is unavailable and installation is disabled"
      }
    }
  } else if (length(packages_to_install) > 0L) {
    pak_subprocess_timeout <- Sys.getenv(
      "PKG_SUBPROCESS_TIMEOUT",
      unset = NA_character_
    )
    if (is.na(pak_subprocess_timeout) || !nzchar(pak_subprocess_timeout)) {
      Sys.setenv(PKG_SUBPROCESS_TIMEOUT = "30000")
      on.exit(
        if (is.na(pak_subprocess_timeout)) {
          Sys.unsetenv("PKG_SUBPROCESS_TIMEOUT")
        } else {
          Sys.setenv(PKG_SUBPROCESS_TIMEOUT = pak_subprocess_timeout)
        },
        add = TRUE
      )
    }
    log_message(
      "Installing {.val {length(packages_to_install)}} R packages...",
      message_type = "running",
      verbose = verbose
    )
    if (!dir.exists(lib)) {
      dir.create(lib, recursive = TRUE, showWarnings = FALSE)
    }
    install_packages <- function(pkgs) {
      run <- function() {
        pak::pkg_install(
          pkgs,
          lib = lib,
          ask = FALSE,
          dependencies = dependencies
        )
      }
      if (isTRUE(verbose)) run() else suppressMessages(run())
    }
    install_error <- if (is.finite(timeout)) {
      NULL
    } else {
      tryCatch(install_packages(packages_to_install), error = identity)
    }
    if (is.finite(timeout) || inherits(install_error, "error")) {
      log_message(
        if (is.finite(timeout)) {
          "Installing packages individually with a timeout"
        } else {
          "Batch installation failed; retrying packages individually"
        },
        verbose = verbose
      )
      for (index in seq_along(packages_to_install)) {
        pkg <- packages_to_install[[index]]
        pkg_name <- package_names_to_install[[index]]
        error <- tryCatch(
          if (is.finite(timeout)) {
            check_r_run_install(
              pkg = pkg,
              lib = lib,
              dependencies = dependencies,
              timeout = timeout,
              verbose = verbose
            )
          } else {
            install_packages(pkg)
          },
          error = identity
        )
        if (inherits(error, "error")) {
          fallback_error <- check_r_try_remotes_fallback(
            pkg = pkg,
            error = error,
            lib = lib,
            dependencies = dependencies,
            force = force,
            verbose = verbose
          )
          if (is.null(fallback_error)) {
            next
          }
          error <- fallback_error
          error_details[[pkg_name]] <- tryCatch(
            cli::ansi_strip(rlang::cnd_message(error, inherit = TRUE)),
            error = function(...) cli::ansi_strip(conditionMessage(error))
          )
        }
      }
    }
    status_list <- lapply(package_info, package_available)
  }

  success <- sapply(status_list, isTRUE)
  failed <- names(status_list)[!success]

  if (isTRUE(strict) && length(failed) > 0) {
    requested <- vapply(package_info[failed], `[[`, character(1), "package")
    log_message(
      "Required package{?s} {.pkg {failed}} {?is/are} not available",
      if (isTRUE(install)) " and could not be installed" else "",
      ". Install with {.code thisutils::check_r(c(",
      paste0("\"", requested, "\"", collapse = ", "),
      "))}",
      message_type = "error"
    )
  }

  if (length(failed) > 0) {
    for (pkg_name in failed) {
      err <- error_details[[pkg_name]]
      if (!isTRUE(install)) {
        log_message(
          "Package unavailable: {.pkg {pkg_name}}. {.val {err}}",
          verbose = verbose
        )
      } else if (!is.null(err)) {
        log_message(
          "Failed to install: {.pkg {pkg_name}}. Error: {.val {err}}",
          message_type = "warning",
          verbose = verbose
        )
      } else {
        log_message(
          "Failed to install: {.pkg {pkg_name}}. Please install manually",
          message_type = "warning",
          verbose = verbose
        )
      }
    }
  } else {
    installed_names <- names(status_list)[success]
    log_message(
      "{.pkg {installed_names}} installed successfully",
      message_type = "success",
      verbose = verbose
    )
  }

  if (isTRUE(load)) {
    load_packages(
      names(status_list)[success],
      lib = search_libs,
      verbose = verbose
    )
  }

  return(invisible(status_list))
}

check_r_remote_status <- function(info, lib = .libPaths()) {
  if (is.null(info$remote)) {
    return(TRUE)
  }
  description <- tryCatch(
    utils::packageDescription(info$name, lib.loc = lib),
    error = function(...) NULL,
    warning = function(...) NULL
  )
  if (is.null(description)) {
    return(FALSE)
  }
  installed_remote <- description[["RemotePkgRef"]]
  if (is.null(installed_remote) || !nzchar(installed_remote)) {
    username <- description[["RemoteUsername"]]
    repository <- description[["RemoteRepo"]]
    if (is.null(username) || is.null(repository)) {
      return(FALSE)
    }
    installed_remote <- paste(username, repository, sep = "/")
  }
  normalize_remote <- function(x) {
    x <- sub("^github::", "", x, ignore.case = TRUE)
    tolower(sub("\\.git$", "", sub("@.*$", "", x)))
  }
  if (
    !identical(
      normalize_remote(installed_remote),
      normalize_remote(info$remote)
    )
  ) {
    return(FALSE)
  }
  if (is.null(info$ref) || !nzchar(info$ref)) {
    return(TRUE)
  }
  installed_refs <- unlist(
    description[c("RemoteRef", "RemoteSha")],
    use.names = FALSE
  )
  installed_refs <- installed_refs[
    !is.na(installed_refs) & nzchar(installed_refs)
  ]
  any(installed_refs == info$ref | startsWith(installed_refs, info$ref))
}

check_r_try_remotes_fallback <- function(
  pkg,
  error,
  lib,
  dependencies = NA,
  force = FALSE,
  verbose = TRUE
) {
  error_message <- tryCatch(
    cli::ansi_strip(rlang::cnd_message(error, inherit = TRUE)),
    error = function(...) cli::ansi_strip(conditionMessage(error))
  )
  needs_fallback <- grepl("/", pkg, fixed = TRUE) &&
    grepl(
      "(can't|cannot) parse DESCRIPTION|duplicate DESCRIPTION fields",
      error_message,
      ignore.case = TRUE
    )
  if (!needs_fallback) {
    return(error)
  }
  if (!nzchar(system.file(package = "remotes"))) {
    log_message(
      "Cannot retry {.pkg {pkg}} because the optional {.pkg remotes} package is not installed; the original installation failure is retained",
      verbose = verbose
    )
    return(error)
  }
  remote_parts <- strsplit(pkg, "@", fixed = TRUE)[[1]]
  repo <- remote_parts[[1]]
  ref <- if (length(remote_parts) > 1L) remote_parts[[2]] else "HEAD"
  fallback_error <- tryCatch(
    {
      install_github_fn <- get_namespace_fun("remotes", "install_github")
      if (!is.function(install_github_fn)) {
        return(error)
      }
      log_message(
        "Retrying {.pkg {pkg}} with {.pkg remotes} because {.pkg pak} could not parse its {.file DESCRIPTION} file",
        verbose = verbose
      )
      install_github_fn(
        repo = repo,
        ref = ref,
        lib = lib,
        dependencies = dependencies,
        upgrade = "never",
        force = force,
        quiet = !verbose
      )
      NULL
    },
    error = identity
  )
  fallback_error
}

check_r_run_install <- function(
  pkg,
  lib,
  dependencies = NA,
  timeout = Inf,
  verbose = TRUE
) {
  process <- callr::r_bg(
    func = function(pkg, lib, dependencies, verbose) {
      install_call <- function() {
        pak::pkg_install(
          pkg,
          lib = lib,
          ask = FALSE,
          dependencies = dependencies
        )
      }
      if (isTRUE(verbose)) {
        install_call()
      } else {
        invisible(suppressMessages(install_call()))
      }
      invisible(TRUE)
    },
    args = list(
      pkg = pkg,
      lib = lib,
      dependencies = dependencies,
      verbose = verbose
    ),
    libpath = unique(c(lib, .libPaths())),
    stdout = "|",
    stderr = "|",
    supervise = TRUE,
    package = FALSE
  )
  on.exit(
    {
      if (isTRUE(process$is_alive())) {
        process$kill_tree()
      }
    },
    add = TRUE
  )

  drain_output <- function() {
    output <- process$read_output_lines()
    errors <- process$read_error_lines()
    if (isTRUE(verbose)) {
      if (length(output) > 0L) {
        writeLines(output)
      }
      if (length(errors) > 0L) writeLines(errors, con = stderr())
    }
  }

  started_at <- Sys.time()
  while (isTRUE(process$is_alive())) {
    wait_ms <- 100L
    if (is.finite(timeout)) {
      elapsed_ms <- as.numeric(difftime(
        Sys.time(),
        started_at,
        units = "secs"
      )) *
        1000
      remaining_ms <- ceiling(timeout * 1000 - elapsed_ms)
      if (remaining_ms <= 0) {
        break
      }
      wait_ms <- as.integer(min(wait_ms, remaining_ms))
    }
    process$wait(timeout = wait_ms)
    drain_output()
  }

  drain_output()
  if (isTRUE(process$is_alive())) {
    process$kill_tree()
    log_message(
      "Package installation timed out after {.val {format(timeout)}} seconds: {.pkg {pkg}}",
      message_type = "error"
    )
  }
  process$get_result()
  invisible(TRUE)
}

load_packages <- function(pkgs, lib = .libPaths(), verbose = TRUE) {
  for (pkg in pkgs) {
    result <- tryCatch(
      expr = {
        do.call(
          "library",
          list(
            pkg,
            lib.loc = lib,
            character.only = TRUE,
            quietly = !verbose
          )
        )
        TRUE
      },
      error = function(e) FALSE
    )
    if (!isTRUE(result)) {
      log_message(
        "Failed to load: {.pkg {pkg}}",
        message_type = "warning",
        verbose = verbose
      )
    } else {
      log_message(
        "Loaded: {.pkg {pkg}}",
        message_type = "success",
        verbose = verbose
      )
    }
  }
  invisible(NULL)
}

#' @title Check and remove R packages
#'
#' @md
#' @inheritParams log_message
#' @param packages Package to be removed.
#' @param lib The location of the library directories where to remove the packages.
#'
#' @return Named list of logical values indicating whether each package is absent after removal.
#'
#' @export
remove_r <- function(
  packages,
  lib = .libPaths()[1],
  verbose = TRUE
) {
  status_list <- list()
  for (pkg in packages) {
    pkg_installed <- check_pkg_status(pkg, lib = lib)

    if (pkg_installed) {
      log_message(
        "Removing: {.pkg {pkg}}...",
        verbose = verbose
      )
      status_list[[pkg]] <- FALSE
      tryCatch(
        expr = {
          pak::pkg_remove(pkg, lib = lib)
        },
        error = function(e) {
          log_message(
            "Warning during removal: {.pkg {pkg}}. Error: {.val {e$message}}",
            message_type = "warning",
            verbose = verbose
          )
        }
      )
      status_list[[pkg]] <- !check_pkg_status(pkg, lib = lib)
    } else {
      log_message(
        "{.pkg {pkg}} is not installed, skipping removal",
        message_type = "info",
        verbose = verbose
      )
      status_list[[pkg]] <- TRUE
    }
  }

  success <- sapply(status_list, isTRUE)
  failed <- names(status_list)[!success]

  if (length(failed) > 0) {
    log_message(
      "Failed to remove: {.pkg {failed}}. Please remove manually",
      message_type = "warning",
      verbose = verbose
    )
  } else {
    log_message(
      "{.pkg {packages}} removed successfully",
      message_type = "success",
      verbose = verbose
    )
  }

  return(invisible(status_list))
}

#' @title Check if a package is installed with the specified version
#'
#' @md
#' @param pkg A single package name.
#' @param version Exact version to match, or `NULL` to check only for installation.
#' @param lib Library directories in search order. By default, all directories
#'   in `.libPaths()` are searched. Only the first installation of `pkg` counts.
#'
#' @return `TRUE` if the first installation satisfies the request, otherwise `FALSE`.
#'
#' @export
check_pkg_status <- function(
  pkg,
  version = NULL,
  lib = .libPaths()
) {
  if (
    !is.character(pkg) ||
      length(pkg) != 1L ||
      is.na(pkg) ||
      !nzchar(pkg) ||
      length(lib) == 0L
  ) {
    return(FALSE)
  }
  found <- find.package(pkg, lib.loc = lib, quiet = TRUE)
  if (length(found) > 0L && nzchar(found[[1L]])) {
    found_dir <- dirname(found[[1L]])
    in_lib <- found_dir %in% lib
    if (!in_lib) {
      search_libs <- normalizePath(lib, winslash = "/", mustWork = FALSE)
      in_lib <- normalizePath(found_dir, winslash = "/", mustWork = FALSE) %in%
        search_libs
    }
    if (in_lib) {
      if (is.null(version)) {
        return(TRUE)
      }
      installed_version <- tryCatch(
        utils::packageDescription(
          pkg,
          lib.loc = found_dir,
          fields = "Version"
        ),
        error = function(...) NA_character_
      )
      return(isTRUE(as.character(installed_version) == as.character(version)))
    }
  }
  existing <- dir.exists(lib)
  if (any(existing)) {
    desc_paths <- file.path(lib[existing], pkg, "DESCRIPTION")
    hits <- which(file.exists(desc_paths))
    if (length(hits) > 0L) {
      for (hit in hits) {
        dcf <- tryCatch(
          read.dcf(desc_paths[[hit]], fields = c("Package", "Version")),
          error = function(...) NULL
        )
        if (is.null(dcf) || nrow(dcf) < 1L) {
          next
        }
        installed_pkg <- as.character(dcf[1L, "Package"])
        installed_version <- as.character(dcf[1L, "Version"])
        valid_version <- !is.na(installed_version) &&
          nzchar(installed_version) &&
          !is.null(tryCatch(
            numeric_version(installed_version),
            error = function(...) NULL
          ))
        if (identical(installed_pkg, pkg) && valid_version) {
          return(
            is.null(version) ||
              isTRUE(installed_version == as.character(version))
          )
        }
      }
      if (all(existing)) {
        return(FALSE)
      }
    }
    if (all(existing)) {
      return(FALSE)
    }
  }
  installed <- tryCatch(
    utils::installed.packages(lib.loc = lib),
    error = function(...) NULL
  )
  if (is.null(installed) || nrow(installed) == 0L) {
    return(FALSE)
  }
  index <- match(pkg, installed[, "Package"])
  if (is.na(index)) {
    return(FALSE)
  }
  is.null(version) ||
    isTRUE(installed[index, "Version"] == as.character(version))
}
