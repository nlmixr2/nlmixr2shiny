.modellib <- new.env(parent = emptyenv())
.modellib$modeldb <- NULL

.pkmodlib <- function() {
  if (is.null(.modellib$modeldb)) {
    # the exported dataset is the same object nlmixr2lib writes to its
    # inst/ copy, so read it directly instead of a serialized file
    .modellib$modeldb <- nlmixr2lib::modeldb
  }
  .modellib$modeldb
}

pkUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(3, uiOutput(ns("modelTypeSwitchUi"))),
      column(
        9,
        ## shinyFiles::shinyFilesButton(ns("modelImport"), "Model Import",
        ##                              title = "Please select a model to import:",
        ##                              multiple = FALSE)
        h4("")
      )
    ),
    uiOutput(ns("modelTypeUi"))
  )
}

#' Second absorption path input choices that PKph() accepts
#'
#' A zero-order second path cannot follow a zero-order first path, and a
#' zero-order second path cannot use a transit delay; offering only the
#' valid choices keeps PKph() from refusing the user's selection.
#'
#' @param absorption_method the first-path absorption method
#' @return named character vector of choices for the select input
#' @noRd
.daTypeChoices <- function(absorption_method) {
  .ret <- c("First Order" = "first", "Zero Order" = "zero")
  if (identical(absorption_method, "Zero Order")) {
    .ret <- .ret[.ret != "zero"]
  }
  .ret
}

#' Second absorption path delay choices that PKph() accepts
#'
#' @param da_type the second-path input type
#' @return named character vector of choices for the select input
#' @noRd
.daDelayChoices <- function(da_type) {
  .ret <- c("None" = "none", "Lag" = "lag", "Transit" = "transit")
  if (identical(da_type, "zero")) {
    .ret <- .ret[.ret != "transit"]
  }
  .ret
}

#' Keep a select input's value when it is still a valid choice
#' @noRd
.keepSelected <- function(value, choices, default = choices[[1]]) {
  if (!is.null(value) && value %in% choices) value else default
}

pkServer <- function(id, results) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    # only offer second-path combinations that PKph() can build
    observeEvent(input$absorption_method, {
      .choices <- .daTypeChoices(input$absorption_method)
      updateSelectInput(
        session,
        "da_type",
        choices = .choices,
        selected = .keepSelected(input$da_type, .choices)
      )
    })
    observeEvent(input$da_type, {
      .choices <- .daDelayChoices(input$da_type)
      updateSelectInput(
        session,
        "da_delay",
        choices = .choices,
        selected = .keepSelected(input$da_delay, .choices)
      )
    })
    ## shinyFiles::shinyFileChoose(input, ns("modelImport"),
    ##                             roots = c(wd = "."),
    ##                             ## filetypes = c("txt", "r", "R", "res", "lst",
    ##                             ##               "nmlst", "nmctl", "ctl", "mlxtran",
    ##                             ##               "xml"),
    ##                             session = session)
    output$modelTypeSwitchUi <- renderUI({
      if (isTRUE(results$modelModified)) {
        shinyWidgets::radioGroupButtons(
          inputId = ns("modelTypeSwitch"),
          label = NULL,
          choices = c("Reset Model", "Current Model"),
          selected = "Current Model"
        )
      } else if (
        length(results$modelModified) == 0 ||
          is.na(results$modelModified)
      ) {
        shinyWidgets::radioGroupButtons(
          inputId = ns("modelTypeSwitch"),
          label = NULL,
          choices = c("Model Builder", "Model Library"),
          selected = "Model Builder"
        )
        results$modelModified <- FALSE
        results$pkpdm <- NULL
      } else {
        shinyWidgets::radioGroupButtons(
          inputId = ns("modelTypeSwitch"),
          label = NULL,
          choices = c("Model Builder", "Model Library"),
          selected = "Model Builder"
        )
      }
    })
    output$modelTypeUi <- renderUI({
      req(input$modelTypeSwitch)
      if (input$modelTypeSwitch == "Reset Model") {
        results$modelModified <- NA
      } else if (input$modelTypeSwitch == "Model Builder") {
        list(
          shinyWidgets::materialSwitch(
            ns("pk_switch"),
            label = "PK",
            value = TRUE
          ),
          conditionalPanel(
            condition = paste0(
              "input['",
              ns("pk_switch"),
              "'] && !input['",
              ns("modlib_switch"),
              "']"
            ),
            fluidRow(
              column(
                3,
                selectInput(
                  ns("absorption_method"),
                  "Absorption Method",
                  choices = c(
                    "IV/Infusion/Bolus",
                    "First Order",
                    "Zero Order",
                    "Transit",
                    "Weibull"
                  ),
                  selectize = FALSE,
                  size = 5
                ),
                conditionalPanel(
                  condition = paste0(
                    "input['",
                    ns("absorption_method"),
                    "'] == 'Transit'"
                  ),
                  selectInput(
                    ns("transit_type"),
                    "Transit parameterization",
                    choices = c(
                      "Transit compartments (ODE)" = "ode",
                      "Mean transit time (analytic)" = "analytic"
                    ),
                    selectize = FALSE,
                    size = 2
                  ),
                  conditionalPanel(
                    condition = paste0(
                      "input['",
                      ns("transit_type"),
                      "'] == 'ode'"
                    ),
                    sliderInput(
                      ns("transit_compartment"),
                      "Number of Transit Compartments",
                      min = 1,
                      max = 50,
                      value = 1
                    )
                  )
                ),
                shinyWidgets::materialSwitch(
                  ns("double_absorption"),
                  label = "Double absorption (second path)",
                  value = FALSE
                ),
                conditionalPanel(
                  condition = paste0(
                    "input['",
                    ns("double_absorption"),
                    "'] && input['",
                    ns("absorption_method"),
                    "'] != 'IV/Infusion/Bolus'"
                  ),
                  selectInput(
                    ns("da_type"),
                    "Second path input",
                    choices = c("First Order" = "first", "Zero Order" = "zero"),
                    selectize = FALSE,
                    size = 2
                  ),
                  selectInput(
                    ns("da_delay"),
                    "Second path delay",
                    choices = c(
                      "None" = "none",
                      "Lag" = "lag",
                      "Transit" = "transit"
                    ),
                    selectize = FALSE,
                    size = 3
                  ),
                  conditionalPanel(
                    condition = paste0(
                      "input['",
                      ns("da_delay"),
                      "'] == 'transit'"
                    ),
                    selectInput(
                      ns("da_transit_type"),
                      "Second path transit parameterization",
                      choices = c(
                        "Transit compartments (ODE)" = "ode",
                        "Mean transit time (analytic)" = "analytic"
                      ),
                      selectize = FALSE,
                      size = 2
                    ),
                    conditionalPanel(
                      condition = paste0(
                        "input['",
                        ns("da_transit_type"),
                        "'] == 'ode'"
                      ),
                      sliderInput(
                        ns("da_n"),
                        "Second path transit compartments",
                        min = 1,
                        max = 50,
                        value = 3
                      )
                    )
                  ),
                  sliderInput(
                    ns("da_f1"),
                    "Fraction to first path (F1)",
                    min = 0.01,
                    max = 0.99,
                    value = 0.7,
                    step = 0.01
                  )
                )
              ),
              column(
                3,
                selectInput(
                  ns("distribution_model"),
                  "Distribution Model",
                  choices = c(
                    "1 compartment",
                    "2 compartment",
                    "3 compartment"
                  ),
                  selectize = FALSE,
                  size = 3
                )
              ),
              column(
                3,
                selectInput(
                  ns("elimination_method"),
                  "Elimination Method",
                  choices = c("Linear", "Michaelis-Menten"),
                  selectize = FALSE,
                  size = 2
                )
              ),
              column(3, uiOutput(ns("parameterization_ui")))
            )
          ),
          shinyWidgets::materialSwitch(
            ns("metabolite_switch"),
            label = "Metabolite",
            value = FALSE
          ),
          conditionalPanel(
            condition = paste0(
              "input['",
              ns("metabolite_switch"),
              "'] &&!input['",
              ns("modlib_switch"),
              "']"
            ),
            fluidRow(
              column(
                3,
                selectInput(
                  ns("metabolite_transform"),
                  "Metabolite formation",
                  choices = c(
                    "Fraction of parent elimination" = "fraction",
                    "Transfer rate (Kpm)" = "rate"
                  ),
                  selectize = FALSE,
                  size = 2
                ),
                conditionalPanel(
                  condition = paste0(
                    "input['",
                    ns("metabolite_transform"),
                    "'] == 'rate'"
                  ),
                  shinyWidgets::materialSwitch(
                    ns("metabolite_reversible"),
                    label = "Back-transform to parent (Kmp)",
                    value = FALSE
                  )
                ),
                selectInput(
                  ns("metabolite_elimination"),
                  "Metabolite elimination",
                  choices = c("Linear", "Michaelis-Menten"),
                  selectize = FALSE,
                  size = 2
                ),
                selectInput(
                  ns("metabolite_nperipheral"),
                  "Metabolite peripheral compartments",
                  choices = c("0" = 0, "1" = 1, "2" = 2),
                  selectize = FALSE,
                  size = 2
                ),
                shinyWidgets::materialSwitch(
                  ns("first_pass_switch"),
                  label = "First-pass effect",
                  value = FALSE
                ),
                conditionalPanel(
                  condition = paste0(
                    "input['",
                    ns("first_pass_switch"),
                    "']"
                  ),
                  sliderInput(
                    ns("first_pass_fd"),
                    "Fraction to parent (Fd)",
                    min = 0.01,
                    max = 0.99,
                    value = 0.5,
                    step = 0.01
                  )
                )
              )
            )
          ),
          shinyWidgets::materialSwitch(
            ns("pd_switch"),
            label = "PD",
            value = FALSE
          ),
          conditionalPanel(
            condition = paste0(
              "input['",
              ns("pd_switch"),
              "'] &&!input['",
              ns("modlib_switch"),
              "']"
            ),
            fluidRow(
              column(
                4,
                selectInput(
                  ns("response_type"),
                  "Response",
                  choices = c(
                    "Direct/Immediate",
                    "Indirect/Turnover",
                    "Effect Compartment"
                  ),
                  selectize = FALSE,
                  size = 3
                )
              ),
              column(4, uiOutput(ns("second_dropdown_ui"))),
              column(4, uiOutput(ns("third_dropdown_ui")))
            ),
            fluidRow(
              column(12, uiOutput(ns("sigmoidicity_ui")))
            ),
            fluidRow(
              column(12, uiOutput(ns("parameter_base_ui")))
            )
          )
        )
      } else if (input$modelTypeSwitch == "Model Library") {
        list(
          fluidRow(
            column(
              width = 12,
              shinyWidgets::pickerInput(
                inputId = ns("modlibInput"),
                label = "Select Model from Model Library",
                choices = .pkmodlib()$name,
                choicesOpt = list(
                  subtext = .pkmodlib()$description
                ),
                options = shinyWidgets::pickerOptions(
                  container = "body",
                  liveSearch = TRUE
                ),
                width = "100%",
                selected = NULL
              )
            )
          )
        )
      } else if (input$modelTypeSwitch == "Current Model") {
        list(
          fluidRow(
            column(
              width = 12,
              h4(
                "Current model in use, you reset the model to use Model Builder, Model Library, or Import a model"
              ),
              verbatimTextOutput(ns("currentModelOutput"))
            )
          )
        )
      } else {
        NULL
      }
    })
    # Render the RHandsontable for nlmixr2 model library

    # UI for parameterization based on distribution model
    output$parameterization_ui <- renderUI({
      choices <- switch(
        input$distribution_model,
        "1 compartment" = c("Cl/V", "kel", "alpha"),
        "2 compartment" = c("Cl/V", "Cl/Vss", "alpha", "k21", "aob", "kel"),
        "3 compartment" = c("Cl/V", "alpha", "k21", "kel")
      )
      selectInput(
        ns("parameterization"),
        "Parameterization",
        choices = choices,
        selectize = FALSE,
        size = length(choices)
      )
    })

    # UI for second dropdown based on response type
    output$second_dropdown_ui <- renderUI({
      if (
        input$response_type %in% c("Direct/Immediate", "Effect Compartment")
      ) {
        selectInput(
          ns("drug_action"),
          "Drug Action",
          choices = c("Emax", "Imax", "linear", "logarithmic", "quadratic"),
          selectize = FALSE,
          size = 5
        )
      } else if (input$response_type == "Indirect/Turnover") {
        selectInput(
          ns("type_of_model"),
          "Type of Model",
          choices = c(
            "stimulation of input",
            "stimulation of output",
            "inhibition of input",
            "inhibition of output"
          ),
          selectize = FALSE,
          size = 4
        )
      }
    })

    # UI for parameter baseline checkbox based on response type
    output$parameter_base_ui <- renderUI({
      if (
        length(input$response_type) == 1 &&
          input$response_type == "Indirect/Turnover"
      ) {
        fluidRow(
          column(
            12,
            checkboxInput(
              ns("par_bas"),
              label = "Parameterize baseline instead of kin",
              value = FALSE
            )
          )
        )
      }
    })

    # UI for third dropdown based on drug action and response type
    output$third_dropdown_ui <- renderUI({
      if (
        input$response_type %in% c("Direct/Immediate", "Effect Compartment")
      ) {
        selectInput(
          ns("baseline"),
          "Baseline",
          choices = c("baseline = 0", "constant", "1-exp", "linear", "exp"),
          selectize = FALSE,
          size = 5
        )
      } else if (input$response_type == "Indirect/Turnover") {
        selectInput(
          ns("drug_action"),
          "Drug Action",
          choices = c("Emax", "Imax", "linear", "logarithmic", "quadratic"),
          selectize = FALSE,
          size = 5
        )
      }
    })

    # UI for sigmoidicity checkbox based on drug action
    output$sigmoidicity_ui <- renderUI({
      if (
        length(input$drug_action) == 1 &&
          input$drug_action %in% c("Emax", "Imax")
      ) {
        fluidRow(
          column(
            12,
            checkboxInput(
              ns("sigmoidicity"),
              "Sigmoidicity or Hill Constant",
              value = FALSE
            )
          )
        )
      }
    })

    # Observe changes in the input values and update results
    observe({
      results$modelTypeSwitch <- input$modelTypeSwitch
      results$modlibInput <- input$modlibInput

      results$absorption_method <- input$absorption_method
      results$distribution_model <- input$distribution_model
      results$elimination_method <- input$elimination_method
      results$parameterization <- input$parameterization
      results$pk_switch <- input$pk_switch
      results$pd_switch <- input$pd_switch
      results$double_absorption <- isTRUE(input$double_absorption)
      results$da_type <- input$da_type
      results$da_delay <- input$da_delay
      results$da_n <- input$da_n
      results$da_f1 <- input$da_f1
      results$da_transit_type <- input$da_transit_type
      results$metabolite_switch <- isTRUE(input$metabolite_switch)
      results$metabolite_transform <- input$metabolite_transform
      results$metabolite_reversible <- isTRUE(input$metabolite_reversible)
      results$metabolite_elimination <- input$metabolite_elimination
      results$metabolite_nperipheral <- input$metabolite_nperipheral
      results$first_pass_switch <- isTRUE(input$first_pass_switch)
      results$first_pass_fd <- input$first_pass_fd
      req(input$absorption_method)
      if (input$absorption_method == "Transit") {
        results$transit_compartment <- input$transit_compartment
        results$transit_type <- input$transit_type
      }

      results$response_type <- input$response_type
      results$drug_action <- input$drug_action

      if (
        input$response_type %in% c("Direct/Immediate", "Effect Compartment")
      ) {
        results$baseline <- input$baseline
      } else if (input$response_type == "Indirect/Turnover") {
        results$type_of_model <- input$type_of_model
      }

      if (
        !is.null(input$drug_action) && input$drug_action %in% c("Emax", "Imax")
      ) {
        results$sigmoidicity <- input$sigmoidicity
      }

      if (input$response_type == "Indirect/Turnover") {
        results$par_bas <- input$par_bas
      }

      # Generate PK and PD model outputs
      pk_values <- list(
        absorption_method = results$absorption_method,
        distribution_model = results$distribution_model,
        elimination_method = results$elimination_method,
        parameterization = results$parameterization,
        double_absorption = isTRUE(results$double_absorption),
        da_type = results$da_type,
        da_delay = results$da_delay,
        da_n = results$da_n,
        da_f1 = results$da_f1
      )
      if (results$absorption_method == "Transit") {
        pk_values$transit_compartment <- results$transit_compartment
        pk_values$transit_type <- results$transit_type
      }
      if (isTRUE(results$metabolite_switch)) {
        pk_values$metabolite <- TRUE
        pk_values$metabolite_transform <- results$metabolite_transform
        pk_values$metabolite_reversible <- isTRUE(results$metabolite_reversible)
        pk_values$metabolite_elimination <- results$metabolite_elimination
        pk_values$metabolite_nperipheral <- as.integer(results$metabolite_nperipheral)
      }
      if (isTRUE(results$first_pass_switch)) {
        pk_values$first_pass <- TRUE
        pk_values$first_pass_fd <- results$first_pass_fd
      }

      pd_values <- list(
        response_type = results$response_type,
        drug_action = results$drug_action
      )
      if (
        results$response_type %in% c("Direct/Immediate", "Effect Compartment")
      ) {
        pd_values$baseline <- results$baseline
      } else if (results$response_type == "Indirect/Turnover") {
        pd_values$type_of_model <- results$type_of_model
        pd_values$par_bas <- isTRUE(results$par_bas)
      }
      if (
        length(results$drug_action) == 1 &&
          results$drug_action %in% c("Emax", "Imax")
      ) {
        pd_values$sigmoidicity <- results$sigmoidicity
      }

      # PKph() refuses some second-path combinations; an uncaught error in
      # an observer would end the Shiny session, so report it and keep the
      # last valid pipeline instead
      pk_output <- ""
      if (isTRUE(results$pk_switch)) {
        pk_output <- tryCatch(do.call(PKph, pk_values), error = function(e) {
          showNotification(conditionMessage(e), type = "error")
          NULL
        })
        if (is.null(pk_output)) return(invisible())
      }
      pd_output <- ifelse(results$pd_switch, do.call(PDph, pd_values), "")
      pkpdmod <- ifelse(
        results$pk_switch || results$pd_switch,
        jPh(pk_output, pd_output),
        ""
      )
      results$pkpdpipe <- pkpdmod
    })
  })
}
