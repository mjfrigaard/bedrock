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
  bslib::page_sidebar(
    title = shiny::tags$span(
      shiny::tags$span(class = "bedrock-wordmark", "bedrock"),
      shiny::tags$span(
        class = "bedrock-tagline",
        "System libraries your R packages need, by Linux distribution"
      )
    ),
    theme = bedrock_theme(),
    sidebar = bslib::sidebar(
      width = 360,
      bg = "#E6E8EB",
      mod_inputs_ui("inputs"),
      shiny::tags$footer(
        class = "bedrock-credit",
        "Inspired by ",
        shiny::tags$a(
          href = "https://github.com/sol-eng/r-system-deps-shiny",
          target = "_blank",
          "r-system-deps-shiny"
        )
      )
    ),
    mod_outputs_ui("outputs")
  )
}

#' bedrock theme
#'
#' Granite page, basalt output card, malachite accent.
#'
#' @return A [bslib::bs_theme()].
#'
#' @keywords internal
#' @noRd
bedrock_theme <- function() {
  theme <- bslib::bs_theme(
    version = 5,
    bg = "#F4F5F7",
    fg = "#1E2227",
    primary = "#2E7D6B",
    secondary = "#5B6470",
    danger = "#B5462F",
    base_font = bslib::font_google("IBM Plex Sans", wght = c(400, 500)),
    heading_font = bslib::font_google("Archivo", wght = c(600, 800)),
    code_font = bslib::font_google("IBM Plex Mono", wght = 400),
    "border-radius" = "0.25rem"
  )
  bslib::bs_add_rules(theme, "
    .bedrock-wordmark {
      font-family: $headings-font-family;
      font-weight: 800;
      font-size: 1.5rem;
      letter-spacing: -0.02em;
      margin-right: 0.75rem;
    }
    .bedrock-tagline { font-size: 0.95rem; color: $secondary; }
    .bedrock-credit {
      margin-top: auto;
      font-size: 0.8rem;
      color: $secondary;
    }
    .bedrock-output {
      background-color: #1E2227;
      color: #E6E8EB;
      border: 0;
    }
    .bedrock-output .card-header {
      background-color: #2B2F36;
      border-bottom: 1px solid #3A4048;
      font-family: $headings-font-family;
      font-weight: 600;
    }
    .bedrock-output pre {
      background: transparent;
      color: inherit;
      border: 0;
      margin: 0;
      font-size: 0.875rem;
      white-space: pre;
      overflow: auto;
    }
    .bedrock-output pre:empty::before {
      content: 'Choose a distribution and your packages, then select Generate install commands.';
      color: #8A8F98;
      font-family: $font-family-base;
      white-space: normal;
    }
    .bedrock-status:empty { display: none; }
    .bedrock-status { color: #8FD3C1; font-size: 0.875rem; }
  ")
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
