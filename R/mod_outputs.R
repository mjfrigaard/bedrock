#' Outputs module UI
#'
#' @param id Module ID.
#'
#' @return A [bslib::card()].
#'
#' @keywords internal
#' @noRd
mod_outputs_ui <- function(id) {
  ns <- shiny::NS(id)
  out_id <- ns("sysreqsOutput")
  bslib::card(
    class = "bedrock-output",
    full_screen = TRUE,
    bslib::card_header(
      class = "d-flex justify-content-between align-items-center",
      "Install commands",
      shiny::tags$button(
        type = "button",
        class = "btn btn-sm btn-outline-light",
        onclick = sprintf(
          "const b = this;
           navigator.clipboard.writeText(document.getElementById('%s').innerText)
             .then(() => { b.textContent = 'Copied'; setTimeout(() => b.textContent = 'Copy', 1500); });",
          out_id
        ),
        "Copy"
      )
    ),
    bslib::card_body(
      shiny::textOutput(ns("statusMessage"), container = function(...) {
        shiny::div(class = "bedrock-status", ...)
      }),
      shiny::verbatimTextOutput(out_id, placeholder = TRUE)
    )
  )
}

#' Outputs module server
#'
#' @param id Module ID.
#' @param inputs A list of reactives returned by `mod_inputs_server()`.
#'
#' @return Called for its side effects.
#'
#' @keywords internal
#' @noRd
mod_outputs_server <- function(id, inputs) {
  shiny::moduleServer(id, function(input, output, session) {
    status <- shiny::reactiveVal(NULL)

    # generate system requirements when the button is clicked
    sysreqs_data <- shiny::eventReactive(inputs$generate(), {
      log_debug("sysreqs_data is running")
      shiny::withProgress(message = "Fetching package information...", {
        generate_sysreqs(
          distribution = inputs$distribution(),
          input_type = inputs$input_type(),
          repository = inputs$repository(),
          packagelist = inputs$packagelist(),
          progress = function(amount, detail) {
            shiny::incProgress(amount, detail = detail)
          }
        )
      })
    })

    # set the status message, then force sysreqs_data to update
    shiny::observeEvent(inputs$generate(), {
      status(
        "Processing request... (If this message stays, check console for errors)"
      )
      sysreqs_data()
    })

    output$statusMessage <- shiny::renderText(status())

    output$sysreqsOutput <- shiny::renderText({
      shiny::req(sysreqs_data())
      # clear status message when results are ready
      status(NULL)

      data <- sysreqs_data()
      if (!is.null(data$error)) {
        log_error("Error in sysreqs_data: {data$error}")
        return(paste("ERROR:", data$error))
      }
      log_debug("Rendering sysreqs output")
      data$result
    })
  })
}
