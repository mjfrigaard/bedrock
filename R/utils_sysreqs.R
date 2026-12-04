#' Default Posit Package Manager repository for this OS
#'
#' On Linux, uses the binary repository for the distribution codename in
#' `/etc/os-release` (e.g., `noble`). On macOS, Windows, or a Linux system
#' without a codename, uses the CRAN repository.
#'
#' @param sysname Operating system name, as from `Sys.info()`.
#' @param os_release Path to the `os-release` file.
#'
#' @return A repository URL.
#'
#' @keywords internal
#' @noRd
default_repo <- function(sysname = Sys.info()[["sysname"]],
                         os_release = "/etc/os-release") {
  base <- "https://packagemanager.posit.co/cran"
  if (sysname != "Linux" || !file.exists(os_release)) {
    return(paste0(base, "/latest"))
  }
  codename <- grep("^VERSION_CODENAME=", readLines(os_release), value = TRUE)
  codename <- gsub('^VERSION_CODENAME=|"', "", codename)
  if (length(codename) == 0 || codename == "") {
    return(paste0(base, "/latest"))
  }
  paste0(base, "/__linux__/", codename, "/latest")
}

#' Set package repositories
#'
#' Sets the CRAN mirror, then replaces `repos` with the Bioconductor-aware
#' repositories (which include the CRAN mirror just set).
#'
#' @return The previous `repos` option, invisibly.
#'
#' @keywords internal
#' @noRd
set_repos <- function() {
  old <- options(repos = c(CRAN = default_repo()))
  options(repos = BiocManager::repositories())
  invisible(old)
}

#' Parse a package list
#'
#' Splits whitespace-separated text into package names and drops empty strings.
#'
#' @param x A character string (e.g., one package per line).
#'
#' @return A character vector of package names.
#'
#' @keywords internal
#' @noRd
parse_package_list <- function(x) {
  pkgs <- unlist(strsplit(x, "\\s+"))
  pkgs[pkgs != ""]
}

#' Get packages from a repository or a package list
#'
#' @param input_type Either `"repo"` or `"pkglist"`.
#' @param repository Repository URL (used when `input_type` is `"repo"`).
#' @param packagelist Package names (used when `input_type` is `"pkglist"`);
#'   the result includes all dependencies.
#'
#' @return A character vector of package names.
#'
#' @keywords internal
#' @noRd
get_packages <- function(input_type, repository, packagelist) {
  if (identical(input_type, "repo")) {
    log_debug("Fetching packages from: {repository}")
    pkgs <- as.data.frame(
      utils::available.packages(repos = repository)
    )$Package
    log_debug("Found {length(pkgs)} packages")
    return(pkgs)
  }
  pkgs <- parse_package_list(packagelist)
  log_debug("Using {length(pkgs)} packages from input")
  pkgs <- pak::pkg_deps(pkgs)$package
  log_debug("Found {length(pkgs)} packages including all dependencies")
  pkgs
}

#' Format system requirements
#'
#' @param sysreqs A list (or `pak::pkg_sysreqs()` result) with `pre_install`,
#'   `install_scripts`, and `post_install` elements.
#' @param distribution Distribution name (e.g., `"redhat-9"`).
#' @param input_type Either `"repo"` or `"pkglist"`.
#' @param repository Repository URL (used when `input_type` is `"repo"`).
#' @param packages Package names (used when `input_type` is `"pkglist"`).
#'
#' @return A single character string. Empty sections are omitted.
#'
#' @keywords internal
#' @noRd
format_sysreqs <- function(
  sysreqs,
  distribution,
  input_type,
  repository = NULL,
  packages = NULL
) {
  result <- character(0)

  if (identical(input_type, "repo")) {
    result <- c(
      result,
      paste(
        "#",
        distribution,
        "system dependencies for repo\n",
        repository,
        "\n\n"
      )
    )
  } else {
    result <- c(
      result,
      paste0(
        "# ",
        distribution,
        " system dependencies for packages\n",
        paste0(
          strwrap(paste(packages, collapse = " "), width = 70, prefix = "#    "),
          collapse = " \\\n"
        )
      )
    )
  }

  if (length(sysreqs$pre_install) > 0) {
    result <- c(
      result,
      paste0(
        "# Pre-installation commands\n",
        paste0(
          strwrap(unique(sysreqs$pre_install), width = 70, exdent = 5),
          collapse = " \\\n"
        )
      )
    )
  }

  if (length(sysreqs$install_scripts) > 0) {
    result <- c(
      result,
      paste0(
        "# Installation scripts\n",
        paste0(
          strwrap(sysreqs$install_scripts, width = 70, exdent = 5),
          collapse = " \\\n"
        )
      )
    )
  }

  if (length(sysreqs$post_install) > 0) {
    result <- c(
      result,
      paste0(
        "# Post-installation commands\n",
        paste0(
          strwrap(sysreqs$post_install, width = 70, exdent = 5),
          collapse = " \\\n"
        )
      )
    )
  }

  paste(result, collapse = "\n\n")
}

#' Generate system requirements
#'
#' Shiny-free pipeline: get packages, look up system requirements with pak, and
#' format the result. Errors at either network boundary are logged and returned
#' as `list(error = ...)`.
#'
#' @param distribution Distribution name (e.g., `"redhat-9"`).
#' @param input_type Either `"repo"` or `"pkglist"`.
#' @param repository Repository URL.
#' @param packagelist Package names as text.
#' @param progress A function with arguments `amount` and `detail`, called as
#'   the steps complete.
#'
#' @return A list with either `result` (a string) or `error` (a string).
#'
#' @keywords internal
#' @noRd
generate_sysreqs <- function(
  distribution,
  input_type,
  repository,
  packagelist,
  progress = function(amount, detail) invisible(NULL)
) {
  progress(0.2, "Getting package list")

  pkgs <- tryCatch(
    get_packages(input_type, repository, packagelist),
    error = function(e) {
      log_error("Error fetching packages: {conditionMessage(e)}")
      list(error = paste("Error fetching packages:", conditionMessage(e)))
    }
  )
  if (is.list(pkgs)) {
    return(pkgs)
  }

  progress(0.5, "Analyzing system requirements")
  log_debug("Analyzing system requirements for {distribution}")

  tryCatch(
    {
      sysreqs <- pak::pkg_sysreqs(pkgs, sysreqs_platform = distribution)
      result <- format_sysreqs(
        sysreqs,
        distribution = distribution,
        input_type = input_type,
        repository = repository,
        packages = pkgs
      )
      log_info("System requirements analysis complete")
      list(result = result)
    },
    error = function(e) {
      log_error("Error in system requirements: {conditionMessage(e)}")
      list(
        error = paste("Error analyzing system requirements:", conditionMessage(e))
      )
    }
  )
}
