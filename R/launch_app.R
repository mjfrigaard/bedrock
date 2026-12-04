#' Launch the application
#'
#' @param options A list of Shiny options (e.g., `list(test.mode = TRUE)`).
#'
#' @return A `shiny.appobj`.
#'
#' @examples
#' if (interactive()) {
#'   launch_app()
#' }
#'
#' @export
launch_app <- function(options = list()) {
  log_info("Launching bedrock app")
  shiny::shinyApp(
    ui = app_ui(),
    server = app_server,
    options = options
  )
}

#' Application UI
#'
#' @return A Shiny UI definition.
#'
#' @examples
#' app_ui()
#'
#' @export
app_ui <- function() {
  shiny::fluidPage(
    shiny::titlePanel("System Dependency Generator"),
    shiny::fluidRow(
      shiny::column(
        width = 10,
        offset = 1,
        mod_inputs_ui("inputs"),
        mod_outputs_ui("outputs")
      )
    )
  )
}

#' Application server
#'
#' @param input,output,session Shiny server arguments.
#'
#' @return Called for its side effects.
#'
#' @export
app_server <- function(input, output, session) {
  set_repos()
  log_info("Session started: {session$token}")
  session$onSessionEnded(function() {
    log_info("Session ended: {session$token}")
  })
  inputs <- mod_inputs_server("inputs")
  mod_outputs_server("outputs", inputs = inputs)
}
