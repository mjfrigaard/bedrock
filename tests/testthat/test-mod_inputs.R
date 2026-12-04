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
  expect_match(html, "Choose distribution:", fixed = TRUE)
  expect_match(html, '<option value="redhat-9" selected>', fixed = TRUE)
  expect_match(html, "Generate System Requirements", fixed = TRUE)
})
