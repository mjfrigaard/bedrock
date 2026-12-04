make_inputs <- function(generate = 0) {
  list(
    distribution = shiny::reactiveVal("redhat-9"),
    input_type = shiny::reactiveVal("pkglist"),
    repository = shiny::reactiveVal("https://example.com"),
    packagelist = shiny::reactiveVal("ggplot2"),
    generate = shiny::reactiveVal(generate)
  )
}

test_that("mod_outputs_server() renders the generated result", {
  local_mocked_bindings(
    generate_sysreqs = function(...) list(result = "# stub result")
  )
  inputs <- make_inputs()
  shiny::testServer(mod_outputs_server, args = list(inputs = inputs), {
    inputs$generate(1)
    session$flushReact()
    expect_equal(output$sysreqsOutput, "# stub result")
  })
})

test_that("mod_outputs_server() prefixes errors with ERROR:", {
  local_mocked_bindings(
    generate_sysreqs = function(...) list(error = "boom")
  )
  inputs <- make_inputs()
  shiny::testServer(mod_outputs_server, args = list(inputs = inputs), {
    inputs$generate(1)
    session$flushReact()
    expect_equal(output$sysreqsOutput, "ERROR: boom")
  })
})
