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
    shiny::div(class = "form-text mb-3", shiny::textOutput(ns("detected"))),
    shiny::tags$script(shiny::HTML(sprintf(
      "$(document).on('shiny:connected', function() {
        Shiny.setInputValue('%s', navigator.userAgent);
      });",
      ns("user_agent")
    ))),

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
    shiny::observeEvent(input$user_agent, once = TRUE, {
      os <- detect_os(input$user_agent)
      distribution <- os_distribution(os)
      if (!is.null(distribution)) {
        shiny::updateSelectInput(session, "distribution", selected = distribution)
      }
      output$detected <- shiny::renderText(
        if (os == "unknown") "" else paste0("Detected: ", os)
      )
    })

    list(
      distribution = shiny::reactive(input$distribution),
      input_type = shiny::reactive(input$input_type),
      repository = shiny::reactive(input$repository),
      packagelist = shiny::reactive(input$packagelist),
      generate = shiny::reactive(input$generateBtn)
    )
  })
}

#' Detect the visitor's operating system from a browser user agent
#'
#' Browsers report the OS family. Some Linux browsers (e.g., Firefox on
#' Ubuntu or Fedora) also name the distribution, but never its version.
#'
#' @param user_agent A user agent string (`navigator.userAgent`).
#'
#' @return One of `"Windows"`, `"macOS"`, `"Ubuntu"`, `"Red Hat family"`,
#'   `"Linux"`, or `"unknown"`.
#'
#' @keywords internal
#' @noRd
detect_os <- function(user_agent) {
  ua <- if (is.null(user_agent)) "" else user_agent
  if (grepl("Android|iPhone|iPad", ua)) return("unknown")
  if (grepl("Windows", ua)) return("Windows")
  if (grepl("Macintosh|Mac OS X", ua)) return("macOS")
  if (grepl("Ubuntu", ua)) return("Ubuntu")
  if (grepl("Red Hat|Rocky|CentOS|Fedora", ua)) return("Red Hat family")
  if (grepl("Linux|X11", ua)) return("Linux")
  "unknown"
}

#' Default distribution for a detected OS
#'
#' @param os A value from `detect_os()`.
#'
#' @return A `sysreqs_platform` value, or `NULL` to keep the current choice.
#'
#' @keywords internal
#' @noRd
os_distribution <- function(os) {
  switch(os, "Ubuntu" = "ubuntu-2404", "Red Hat family" = "redhat-9", NULL)
}
