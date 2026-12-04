test_that("mod_inputs_server() returns reactive input values", {
  shiny::testServer(mod_inputs_server, {
    session$setInputs(
      distribution = "ubuntu-2404",
      input_type = "pkglist",
      repository = "https://example.com",
      packagelist = "ggplot2 tidyr",
      generateBtn = 1
    )
    expect_equal(session$returned$distribution(), "ubuntu-2404")
    expect_equal(session$returned$input_type(), "pkglist")
    expect_equal(session$returned$repository(), "https://example.com")
    expect_equal(session$returned$packagelist(), "ggplot2 tidyr")
    expect_equal(session$returned$generate(), 1)
  })
})

test_that("mod_inputs_ui() keeps the original choices and defaults", {
  html <- as.character(mod_inputs_ui("x"))
  expect_match(html, "Linux distribution", fixed = TRUE)
  expect_match(html, '<option value="redhat-9" selected>', fixed = TRUE)
  expect_match(html, "Generate install commands", fixed = TRUE)
})

test_that("detect_os() reads the OS from a user agent", {
  expect_equal(detect_os("Mozilla/5.0 (Windows NT 10.0; Win64; x64)"), "Windows")
  expect_equal(detect_os("Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7)"), "macOS")
  expect_equal(detect_os("Mozilla/5.0 (X11; Ubuntu; Linux x86_64; rv:120.0)"), "Ubuntu")
  expect_equal(detect_os("Mozilla/5.0 (X11; Fedora; Linux x86_64; rv:120.0)"), "Red Hat family")
  expect_equal(detect_os("Mozilla/5.0 (X11; Linux x86_64)"), "Linux")
  expect_equal(detect_os("Mozilla/5.0 (Linux; Android 14)"), "unknown")
  expect_equal(detect_os(NULL), "unknown")
})

test_that("mod_inputs_server() preselects the detected distribution", {
  shiny::testServer(mod_inputs_server, {
    session$setInputs(user_agent = "Mozilla/5.0 (X11; Ubuntu; Linux x86_64)")
    expect_equal(output$detected, "Detected: Ubuntu")
  })
})
