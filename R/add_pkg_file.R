#' @title Add a package file and print package information
#'
#' @md
#' @inheritParams log_message
#' @param use_figlet Whether to use figlet for ASCII art generation.
#' Default is `TRUE`. Details see [figlet].
#' @param figlet_font Character string, figlet font to use.
#' Default is `"Slant"`.
#' @param colors Character vector, colors to use for the logo elements.
#'
#' @return
#' Creates a file named `R/<pkg_name>-package.R`.
#'
#' @export
add_pkg_file <- function(
  use_figlet = TRUE,
  figlet_font = "Slant",
  colors = c(
    "red",
    "yellow",
    "green",
    "magenta",
    "cyan",
    "yellow",
    "green",
    "white",
    "magenta",
    "cyan"
  ),
  verbose = TRUE
) {
  desc_file <- "DESCRIPTION"
  pkgdown_file <- "_pkgdown.yml"

  desc_info <- read_description(desc_file, verbose)

  pkg_name <- desc_info$Package
  title <- desc_info$Title
  pkg_description <- desc_info$Description
  author_name <- desc_info$Author
  author_email <- desc_info$Email
  github_url <- desc_info$GitHub_URL

  if (is.null(pkg_name)) {
    log_message(
      "{.cls package_name} not found in {.file {desc_file}}.
      Please add 'Package: {.cls package_name}'",
      message_type = "error"
    )
  }
  if (is.null(title)) {
    log_message(
      "{.cls package_title} not found in {.file {desc_file}}.
      Please add 'Title: {.cls package_title}'",
      message_type = "error"
    )
  }
  if (is.null(author_name)) {
    log_message(
      "{.cls author_name} not found in {.file {desc_file}}.
      Please add 'Authors@R:' or 'Maintainer:' field",
      message_type = "error"
    )
  }
  if (is.null(author_email)) {
    log_message(
      "{.cls author_email} not found in {.file {desc_file}}.
      Please add email to 'Authors@R:' or 'Maintainer:' field",
      message_type = "error"
    )
  }

  log_message(
    "Creating logo for: {.pkg {pkg_name}}",
    verbose = verbose
  )

  ascii_lines <- NULL
  if (use_figlet) {
    tryCatch(
      {
        ascii_art <- figlet(
          pkg_name,
          font = figlet_font,
          width = 60,
          justify = "centre",
          absolute = TRUE
        )
        ascii_lines <- as.character(ascii_art)
        log_message(
          "Generated ASCII art logo successfully",
          message_type = "success",
          verbose = verbose
        )
        if (verbose) {
          print(ascii_art)
        }
      },
      error = function(e) {
        log_message(
          "ASCII art logo generation failed, using simple logo",
          message_type = "warning",
          verbose = verbose
        )
      }
    )
  }

  if (is.null(ascii_lines)) {
    border <- paste0("  ", strrep("*", nchar(pkg_name) + 4L))
    ascii_lines <- c(
      border,
      paste0("  * ", pkg_name, " *"),
      border
    )
  }

  file_content <- generate_content(
    pkg_name = pkg_name,
    title = title,
    pkg_description = pkg_description,
    author_name = author_name,
    author_email = author_email,
    github_url = github_url,
    ascii_lines = ascii_lines,
    colors = colors,
    src_exist = dir.exists("src")
  )

  output_file <- file.path("R", paste0(pkg_name, "-package.R"))
  writeLines(file_content, output_file)
  log_message(
    "Written to {.file {output_file}}",
    message_type = "success",
    verbose = verbose
  )
  check_dependencies(desc_file, verbose)
  check_pkgdown(pkgdown_file, pkg_name, verbose)

  invisible(file_content)
}

generate_content <- function(
  pkg_name,
  title,
  pkg_description,
  author_name,
  author_email,
  github_url,
  ascii_lines,
  colors,
  src_exist = FALSE
) {
  ascii_with_numbers <- if (length(ascii_lines) == 0) {
    ""
  } else {
    paste(
      c(
        "          0          1        2             3     4",
        ascii_lines,
        "      5               6      7        8          9"
      ),
      collapse = "\n"
    )
  }

  use_dynlib_line <- if (src_exist) {
    c(
      paste0("#' @useDynLib ", pkg_name, ", .registration = TRUE"),
      "#'"
    )
  } else {
    NULL
  }

  content <- c(
    "# -*- coding: utf-8 -*-",
    "",
    paste0("#' @title ", title),
    "#'",
    use_dynlib_line,
    "#' @description",
    paste0("#' ", pkg_description),
    "#'",
    "#' @md",
    paste0(
      "#' @author ",
      author_name,
      " (Maintainer), <",
      author_email,
      ">"
    ),
    "#'",
    paste0("#' @source <", github_url, ">"),
    "#'",
    "#' @docType package",
    paste0("#' @name ", pkg_name, "-package"),
    "\"_PACKAGE\"",
    "",
    paste0("#' @title The logo of ", pkg_name),
    "#'",
    "#' @description",
    paste0(
      "#' The ",
      pkg_name,
      " logo, using ASCII or Unicode characters"
    ),
    "#' Use [cli::ansi_strip()] to get rid of the colors.",
    "#'",
    "#' @md",
    "#' @param unicode Unicode symbols on UTF-8 platforms.",
    "#' Default is [cli::is_utf8_output()].",
    "#'",
    "#' @return",
    paste0(
      "#' A character vector with class `",
      tolower(pkg_name),
      "_logo`."
    ),
    "#'",
    "#' @references",
    "#' <https://github.com/tidyverse/tidyverse/blob/main/R/logo.R>",
    "#'",
    "#' @export",
    "#' @examples",
    paste0("#' ", tolower(pkg_name), "_logo()"),
    paste0(
      tolower(pkg_name),
      "_logo <- function(unicode = cli::is_utf8_output()) {"
    ),
    "  logo <- c(",
    paste0(
      "    \"",
      ascii_with_numbers,
      "\""
    ),
    "  )",
    "",
    generate_hexa(length(colors), colors),
    "",
    "  col_hexa <- mapply(",
    "    function(x, y) cli::make_ansi_style(y)(x),",
    "    hexa, cols,",
    "    SIMPLIFY = FALSE",
    "  )",
    "",
    paste0(
      "  for (i in 0:",
      length(colors) - 1,
      ") {"
    ),
    "    pat <- paste0(\"\\\\b\", i, \"\\\\b\")",
    "    logo <- sub(pat, col_hexa[[i + 1]], logo)",
    "  }",
    "",
    "  structure(",
    "    cli::col_blue(logo),",
    paste0(
      "    class = \"",
      tolower(pkg_name),
      "_logo\""
    ),
    "  )",
    "}",
    "",
    "#' @title Print logo",
    "#'",
    "#' @md",
    "#' @param x Input information.",
    "#' @param ... Additional parameters to other functions.",
    "#'",
    "#' @return Print the ASCII logo",
    "#'",
    paste0(
      "#' @method print ",
      tolower(pkg_name),
      "_logo"
    ),
    "#'",
    "#' @export",
    paste0(
      "print.",
      tolower(pkg_name),
      "_logo <- function(x, ...) {"
    ),
    "  cat(x, ..., sep = \"\\n\")",
    "  invisible(x)",
    "}",
    "",
    ".onAttach <- function(libname, pkgname) {",
    "  if (!interactive()) {",
    "    return(invisible())",
    "  }",
    "  verbose <- thisutils::get_verbose()",
    "  if (isTRUE(verbose)) {",
    "    version <- utils::packageVersion(pkgname)",
    "    date <- utils::packageDate(pkgname)",
    "    url <- utils::packageDescription(",
    "      pkgname, fields = \"URL\"",
    "    )",
    "",
    "    msg <- paste0(",
    "      cli::col_grey(strrep(\"-\", 60)),",
    "      \"\\n\",",
    "      cli::col_blue(\"Version: \", version, \" (\", date, \" update)\"),",
    "      \"\\n\",",
    "      cli::col_blue(\"Website: \", cli::style_italic(url)),",
    "      \"\\n\\n\",",
    "      cli::col_grey(\"This message can be suppressed by:\"),",
    "      \"\\n\",",
    paste0(
      "      cli::col_grey(\"  suppressPackageStartupMessages(library(",
      pkg_name,
      "))\"),"
    ),
    "      \"\\n\",",
    paste0(
      "      cli::col_grey(\"  or options(log_message.verbose = FALSE)\"),"
    ),
    "      \"\\n\",",
    "      cli::col_grey(strrep(\"-\", 60))",
    "    )",
    "",
    paste0(
      "    packageStartupMessage(",
      tolower(pkg_name),
      "_logo())"
    ),
    "    packageStartupMessage(msg)",
    "  }",
    "}"
  )

  content
}

generate_hexa <- function(
  num_colors,
  colors
) {
  symbols <- rep(c("*", ".", "o"), length.out = num_colors)

  code <- c(
    paste0(
      "  hexa <- c(",
      paste0("\"", symbols, "\"", collapse = ", "),
      ")"
    ),
    "  if (unicode) {",
    "    hexa <- c(\"*\" = \"\\u2b22\", \"o\" = \"\\u2b21\", \".\" = \".\")[hexa]",
    "  }",
    "",
    "  cols <- c(",
    paste0(
      "    ",
      paste0(
        "\"",
        colors[1:(num_colors / 2)],
        "\"",
        collapse = ", "
      ),
      ","
    ),
    paste0(
      "    ",
      paste0(
        "\"",
        colors[(num_colors / 2 + 1):num_colors],
        "\"",
        collapse = ", "
      )
    ),
    "  )"
  )

  code
}

read_description <- function(
  desc_file,
  verbose
) {
  if (!file.exists(desc_file)) {
    log_message(
      "DESCRIPTION file not found",
      message_type = "error"
    )
  }

  log_message(
    "Reading package information from {.file {desc_file}}",
    verbose = verbose
  )

  desc_lines <- readLines(desc_file, warn = FALSE)
  desc_content <- paste(desc_lines, collapse = "\n")

  package_match <- regexpr(
    "Package:\\s*([^\\n]+)",
    desc_content,
    perl = TRUE
  )
  package_name <- if (package_match != -1) {
    trimws(
      sub(
        "Package:\\s*",
        "",
        regmatches(desc_content, package_match)
      )
    )
  } else {
    NULL
  }

  title_match <- regexpr(
    "Title:\\s*([^\\n]+)",
    desc_content,
    perl = TRUE
  )
  title <- if (title_match != -1) {
    trimws(
      sub(
        "Title:\\s*",
        "",
        regmatches(desc_content, title_match)
      )
    )
  } else {
    NULL
  }

  desc_match <- regexpr(
    "Description:\\s*([^\\n]+)",
    desc_content,
    perl = TRUE
  )
  description <- if (desc_match != -1) {
    trimws(
      sub(
        "Description:\\s*",
        "",
        regmatches(desc_content, desc_match)
      )
    )
  } else {
    title
  }

  authors_pattern <- "Authors@R:\\s*\\n?\\s*person\\([^)]*name\\s*=\\s*[\"']([^\"']+)[\"'][^)]*email\\s*=\\s*[\"']([^\"']+)[\"']"
  authors_match <- regexpr(
    authors_pattern,
    desc_content,
    perl = TRUE
  )

  if (authors_match != -1) {
    authors_text <- regmatches(
      desc_content,
      authors_match
    )

    name_pattern <- "name\\s*=\\s*[\"']([^\"']+)[\"']"
    name_match <- regexpr(
      name_pattern,
      authors_text,
      perl = TRUE
    )
    author_name <- if (name_match != -1) {
      sub(".*name\\s*=\\s*[\"']([^\"']+)[\"'].*", "\\1", authors_text)
    } else {
      "Author"
    }

    email_match <- regexpr(
      "email\\s*=\\s*[\"']([^\"']+)[\"']",
      authors_text,
      perl = TRUE
    )
    author_email <- if (email_match != -1) {
      sub(".*email\\s*=\\s*[\"']([^\"']+)[\"'].*", "\\1", authors_text)
    } else {
      "author@example.com"
    }
  } else {
    maintainer_match <- regexpr(
      "Maintainer:\\s*([^<]+)<([^>]+)>",
      desc_content,
      perl = TRUE
    )

    if (maintainer_match != -1) {
      maintainer_text <- regmatches(
        desc_content,
        maintainer_match
      )
      author_name <- trimws(
        sub(
          "Maintainer:\\s*([^<]+)<.*",
          "\\1",
          maintainer_text
        )
      )
      author_email <- sub(
        ".*<([^>]+)>.*",
        "\\1",
        maintainer_text
      )
    } else {
      author_name <- "Author"
      author_email <- "author@example.com"
    }
  }

  url_match <- regexpr(
    "URL:\\s*([^\\n]+)",
    desc_content,
    perl = TRUE
  )
  bug_reports_match <- regexpr(
    "BugReports:\\s*([^\\n]+)",
    desc_content,
    perl = TRUE
  )

  github_url <- NULL
  if (url_match != -1) {
    url <- trimws(
      sub("URL:\\s*", "", regmatches(desc_content, url_match))
    )
    github_url <- url
  } else if (bug_reports_match != -1) {
    bug_url <- trimws(
      sub("BugReports:\\s*", "", regmatches(desc_content, bug_reports_match))
    )
    github_url <- sub("/issues$", "", bug_url)
  }

  if (is.null(github_url) && !is.null(package_name)) {
    github_url <- paste0("https://github.com/username/", package_name)
  }

  log_message(
    "Package: {.pkg {package_name}}\n",
    "Title: {.pkg {title}}\n",
    "Description: {.pkg {description}}\n",
    "Author: {.pkg {author_name}}, {.email {author_email}}\n",
    "GitHub URL: {.url {github_url}}\n",
    message_type = "success",
    verbose = verbose
  )

  list(
    Package = package_name,
    Title = title,
    Description = description,
    Author = author_name,
    Email = author_email,
    GitHub_URL = github_url
  )
}

check_dependencies <- function(desc_file, verbose) {
  if (!file.exists(desc_file)) {
    log_message(
      "{.file {desc_file}} not found",
      message_type = "error"
    )
    return()
  }

  desc_content <- readLines(desc_file, warn = FALSE)

  imports_bounds <- find_section(desc_content, "Imports")
  if (is.null(imports_bounds)) {
    log_message(
      "No {.cls Imports} section found in {.file {desc_file}}",
      message_type = "warning",
      verbose = verbose
    )
    return()
  }

  imports_packages <- parse_packages(
    desc_content,
    imports_bounds$start,
    imports_bounds$end
  )
  imports_names <- sapply(imports_packages, `[[`, "name")
  has_cli <- "cli" %in% imports_names

  if (has_cli) {
    log_message(
      "{.pkg cli} already present in {.file {desc_file}}",
      verbose = verbose
    )
    return(invisible(NULL))
  }

  log_message(
    "Adding {.pkg cli} dependency to {.file {desc_file}}",
    verbose = verbose
  )
  imports_packages <- c(
    imports_packages,
    list(list(name = "cli", full = "cli"))
  )

  imports_lines <- format_packages(imports_packages)
  new_imports <- c("Imports:", imports_lines)

  suggests_bounds <- find_section(desc_content, "Suggests")
  suggests_packages <- NULL
  if (!is.null(suggests_bounds)) {
    suggests_packages <- parse_packages(
      desc_content,
      suggests_bounds$start,
      suggests_bounds$end
    )
  }

  if (imports_bounds$end < length(desc_content)) {
    after_imports <- desc_content[(imports_bounds$end + 1):length(desc_content)]
  } else {
    after_imports <- character(0)
  }

  if (!is.null(suggests_bounds) && suggests_bounds$start > imports_bounds$end) {
    suggests_rel_start <- suggests_bounds$start - imports_bounds$end
    suggests_rel_end <- suggests_bounds$end - imports_bounds$end

    if (suggests_rel_start <= length(after_imports)) {
      if (suggests_rel_end < length(after_imports)) {
        after_imports <- c(
          if (suggests_rel_start > 1) {
            after_imports[1:(suggests_rel_start - 1)]
          } else {
            character(0)
          },
          after_imports[(suggests_rel_end + 1):length(after_imports)]
        )
      } else {
        after_imports <- if (suggests_rel_start > 1) {
          after_imports[1:(suggests_rel_start - 1)]
        } else {
          character(0)
        }
      }
    }
  }

  new_content <- desc_content[1:(imports_bounds$start - 1)]
  new_content <- c(new_content, new_imports)

  if (!is.null(suggests_packages) && length(suggests_packages) > 0) {
    suggests_lines <- format_packages(suggests_packages)
    new_suggests <- c("Suggests:", suggests_lines)
    new_content <- c(new_content, new_suggests)
  }

  new_content <- c(new_content, after_imports)
  writeLines(new_content, desc_file)
  log_message(
    "Successfully added {.pkg cli} and sorted dependencies in {.file {desc_file}}",
    message_type = "success",
    verbose = verbose
  )
}

check_pkgdown <- function(pkgdown_file, pkg_name, verbose) {
  if (!file.exists(pkgdown_file)) {
    log_message(
      "{.file {pkgdown_file}} not found",
      message_type = "warning",
      verbose = verbose
    )
    return()
  }

  pkgdown_content <- readLines(pkgdown_file, warn = FALSE)

  reference_start <- which(grepl("^reference:", pkgdown_content))
  if (length(reference_start) == 0) {
    log_message(
      "No {.cls reference} section found in {.file {pkgdown_file}}",
      message_type = "warning",
      verbose = verbose
    )
    return()
  }
  reference_start <- reference_start[1]

  reference_end <- length(pkgdown_content)
  if (reference_start < length(pkgdown_content)) {
    for (i in (reference_start + 1):length(pkgdown_content)) {
      if (
        grepl("^[A-Za-z]", pkgdown_content[i]) &&
          !grepl("^\\s", pkgdown_content[i])
      ) {
        reference_end <- i - 1
        break
      }
    }
  }

  target_entries <- c(
    paste0("  - ", pkg_name, "-package"),
    paste0("  - ", tolower(pkg_name), "_logo"),
    paste0("  - print.", tolower(pkg_name), "_logo")
  )

  ref_lines <- if (reference_start + 1 <= reference_end) {
    pkgdown_content[(reference_start + 1):reference_end]
  } else {
    character(0)
  }
  subtitle_in_ref <- which(grepl('^- subtitle: "Package overview"$', ref_lines))

  modified <- FALSE

  if (length(subtitle_in_ref) == 0) {
    insert_block <- c(
      "",
      "- subtitle: \"Package overview\"",
      "- contents:",
      target_entries
    )

    pkgdown_content <- c(
      pkgdown_content[1:reference_start],
      insert_block,
      pkgdown_content[(reference_start + 1):length(pkgdown_content)]
    )
    modified <- TRUE
  } else {
    subtitle_global <- reference_start + subtitle_in_ref[1]

    next_subtitle_in_ref <- which(
      grepl("^- subtitle:", ref_lines) &
        (seq_along(ref_lines) > subtitle_in_ref[1])
    )
    block_end <- if (length(next_subtitle_in_ref) > 0) {
      reference_start + next_subtitle_in_ref[1] - 1
    } else {
      reference_end
    }

    if (subtitle_global + 1 <= block_end) {
      block_lines <- pkgdown_content[(subtitle_global + 1):block_end]
    } else {
      block_lines <- character(0)
    }

    contents_rel <- which(grepl("^- contents:$", block_lines))

    if (length(contents_rel) == 0) {
      pkgdown_content <- append(
        pkgdown_content,
        values = c("- contents:", target_entries),
        after = subtitle_global
      )
      modified <- TRUE
    } else {
      contents_global <- subtitle_global + contents_rel[1]

      item_start <- contents_global + 1
      item_end <- contents_global
      while (
        item_end + 1 <= block_end &&
          grepl("^  - ", pkgdown_content[item_end + 1])
      ) {
        item_end <- item_end + 1
      }

      existing_items <- if (item_end >= item_start) {
        pkgdown_content[item_start:item_end]
      } else {
        character(0)
      }

      other_items <- existing_items[!(existing_items %in% target_entries)]
      new_items <- c(target_entries, other_items)

      if (!identical(existing_items, new_items)) {
        if (item_end >= item_start) {
          pkgdown_content <- c(
            pkgdown_content[1:(item_start - 1)],
            new_items,
            pkgdown_content[(item_end + 1):length(pkgdown_content)]
          )
        } else {
          pkgdown_content <- append(
            pkgdown_content,
            values = new_items,
            after = contents_global
          )
        }
        modified <- TRUE
      }
    }
  }

  if (modified) {
    log_message(
      "Updating {.file {pkgdown_file}} with package overview section",
      message_type = "running",
      verbose = verbose
    )
    writeLines(pkgdown_content, pkgdown_file)
    log_message(
      "Successfully updated {.file {pkgdown_file}}",
      message_type = "success",
      verbose = verbose
    )
  } else {
    log_message(
      "Package overview section already present in {.file {pkgdown_file}}",
      verbose = verbose
    )
  }
}

find_section <- function(content, section_name) {
  section_start <- which(grepl(paste0("^", section_name, ":"), content))
  if (length(section_start) == 0) {
    return(NULL)
  }
  section_start <- section_start[1]

  section_end <- section_start
  if (section_start < length(content)) {
    for (i in (section_start + 1):length(content)) {
      if (grepl("^[A-Za-z]", content[i]) && !grepl("^\\s", content[i])) {
        section_end <- i - 1
        break
      }
      if (i == length(content)) {
        section_end <- length(content)
      }
    }
  }

  list(start = section_start, end = section_end)
}

parse_packages <- function(content, start, end) {
  section_lines <- content[start:end]
  section_text <- paste(section_lines, collapse = "\n")
  section_text <- sub("^[A-Za-z]+:\\s*", "", section_text)

  packages_raw <- strsplit(section_text, ",")[[1]]
  packages_raw <- trimws(packages_raw)
  packages_raw <- packages_raw[packages_raw != ""]

  packages <- lapply(packages_raw, function(pkg) {
    pkg_name <- sub("\\s*\\(.*\\)\\s*$", "", pkg)
    pkg_name <- trimws(pkg_name)
    list(name = pkg_name, full = pkg)
  })

  packages
}

format_packages <- function(packages) {
  packages <- packages[order(tolower(sapply(packages, `[[`, "name")))]

  n <- length(packages)
  lines <- character(n)
  for (i in seq_len(n)) {
    if (i < n) {
      lines[i] <- paste0("    ", packages[[i]]$full, ",")
    } else {
      lines[i] <- paste0("    ", packages[[i]]$full)
    }
  }

  lines
}
