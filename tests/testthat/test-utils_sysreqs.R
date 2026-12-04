sysreqs_full <- list(
  pre_install = c("apt-get update", "apt-get update"),
  install_scripts = "apt-get install -y libcurl4-openssl-dev",
  post_install = "ldconfig"
)

test_that("parse_package_list() splits on whitespace and drops empties", {
  expect_equal(parse_package_list("ggplot2\nSeurat  tidyr\n\n"), c("ggplot2", "Seurat", "tidyr"))
  expect_equal(parse_package_list(""), character(0))
})

test_that("format_sysreqs() writes the repo header", {
  out <- format_sysreqs(
    sysreqs_full,
    distribution = "redhat-9",
    input_type = "repo",
    repository = "https://example.com/repo"
  )
  expect_match(out, "^# redhat-9 system dependencies for repo\n https://example.com/repo")
  expect_no_match(out, "system dependencies for packages")
})

test_that("format_sysreqs() writes the package list header", {
  out <- format_sysreqs(
    sysreqs_full,
    distribution = "ubuntu-2204",
    input_type = "pkglist",
    packages = c("ggplot2", "tidyr")
  )
  expect_match(out, "^# ubuntu-2204 system dependencies for packages\n#    ggplot2 tidyr")
  expect_no_match(out, "for repo")
})

test_that("format_sysreqs() includes all sections and dedupes pre_install", {
  out <- format_sysreqs(sysreqs_full, "redhat-9", "pkglist", packages = "a")
  expect_match(out, "# Pre-installation commands\napt-get update\n\n", fixed = TRUE)
  expect_match(out, "# Installation scripts\napt-get install", fixed = TRUE)
  expect_match(out, "# Post-installation commands\nldconfig", fixed = TRUE)
})

test_that("format_sysreqs() omits empty sections", {
  out <- format_sysreqs(
    list(
      pre_install = character(0),
      install_scripts = "apt-get install -y libxml2-dev",
      post_install = character(0)
    ),
    distribution = "redhat-9",
    input_type = "pkglist",
    packages = "xml2"
  )
  expect_no_match(out, "Pre-installation")
  expect_no_match(out, "Post-installation")
  expect_match(out, "# Installation scripts", fixed = TRUE)
})

test_that("format_sysreqs() wraps long commands with continuation", {
  long_cmd <- paste(rep("libfoo-dev", 12), collapse = " ")
  out <- format_sysreqs(
    list(install_scripts = long_cmd),
    distribution = "redhat-9",
    input_type = "pkglist",
    packages = "a"
  )
  expect_match(out, " \\\n     libfoo-dev", fixed = TRUE)
})

test_that("generate_sysreqs() returns an error list when fetching fails", {
  local_mocked_bindings(get_packages = function(...) stop("no network"))
  out <- generate_sysreqs("redhat-9", "repo", "https://example.com", "")
  expect_equal(out, list(error = "Error fetching packages: no network"))
})

test_that("default_repo() picks the repository for the OS", {
  base <- "https://packagemanager.posit.co/cran"
  expect_equal(default_repo("Darwin"), paste0(base, "/latest"))
  expect_equal(default_repo("Windows"), paste0(base, "/latest"))
  noble <- tempfile()
  writeLines(c("ID=ubuntu", "VERSION_CODENAME=noble"), noble)
  expect_equal(default_repo("Linux", noble), paste0(base, "/__linux__/noble/latest"))
  rhel <- tempfile()
  writeLines(c("ID=\"rhel\"", "VERSION_ID=\"9.4\""), rhel)
  expect_equal(default_repo("Linux", rhel), paste0(base, "/latest"))
})
