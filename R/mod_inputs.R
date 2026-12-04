#' Inputs module UI
#'
#' @param id Module ID.
#'
#' @return A [shiny::tagList()].
#'
#' @keywords internal
#' @noRd
mod_inputs_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::selectInput(
      ns("distribution"),
      "Linux distribution",
      choices = list(
        "Red Hat family" = c(
          "Rocky Linux 9" = "rockylinux-9",
          "Red Hat Enterprise Linux 7" = "redhat-7",
          "Red Hat Enterprise Linux 8" = "redhat-8",
          "Red Hat Enterprise Linux 9" = "redhat-9",
          "CentOS 7" = "centos-7"
        ),
        "Ubuntu" = c(
          "Ubuntu 20.04 (Focal)" = "ubuntu-2004",
          "Ubuntu 22.04 (Jammy)" = "ubuntu-2204",
          "Ubuntu 24.04 (Noble)" = "ubuntu-2404"
        )
      ),
      selected = "redhat-9"
    ),

    shiny::radioButtons(
      ns("input_type"),
      "Get packages from",
      choices = c("A repository" = "repo", "A list of packages" = "pkglist"),
      selected = "repo",
      inline = TRUE
    ),

    shiny::conditionalPanel(
      condition = "input.input_type == 'repo'",
      ns = ns,
      shiny::textInput(
        ns("repository"),
        "Repository URL",
        value = default_repo(),
        placeholder = "e.g. https://packagemanager.posit.co/cran/latest",
        width = "100%"
      )
    ),

    shiny::conditionalPanel(
      condition = "input.input_type == 'pkglist'",
      ns = ns,
      shiny::textAreaInput(
        ns("packagelist"),
        "Package names, one per line",
        rows = 6,
        placeholder = "e.g.\nggplot2\nSeurat\nnlmixr2\ntidyr",
        width = "100%"
      )
    ),

    shiny::actionButton(
      ns("generateBtn"),
      "Generate install commands",
      class = "btn-primary w-100"
    )
  )
}

#' Inputs module server
#'
#' @param id Module ID.
#'
#' @return A list of reactives: `distribution`, `input_type`, `repository`,
#'   `packagelist`, and `generate` (the action button count).
#'
#' @keywords internal
#' @noRd
mod_inputs_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    list(
      distribution = shiny::reactive(input$distribution),
      input_type = shiny::reactive(input$input_type),
      repository = shiny::reactive(input$repository),
      packagelist = shiny::reactive(input$packagelist),
      generate = shiny::reactive(input$generateBtn)
    )
  })
}
