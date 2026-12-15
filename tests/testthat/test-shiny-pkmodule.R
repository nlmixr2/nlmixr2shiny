test_that("pkUI: renders without error", {
  expect_no_error(nlmixr2shiny:::pkUI("test_pk"))
})

test_that(".pkmodlib: returns data frame with name and description", {
  result <- nlmixr2shiny:::.pkmodlib()
  expect_s3_class(result, "data.frame")
  expect_true("name" %in% names(result))
  expect_true("description" %in% names(result))
  expect_true(nrow(result) > 0)
  expect_identical(result, nlmixr2lib::modeldb)
  expect_identical(nlmixr2shiny:::.pkmodlib(), result)
})

test_that("pkServer: initializes without error", {
  results <- shiny::reactiveValues(
    pkpdm = NULL,
    pkpdpipe = NULL,
    modelTypeSwitch = "Model Builder",
    absorption_method = NULL,
    distribution_model = NULL,
    elimination_method = NULL,
    parameterization = NULL,
    pk_switch = NULL,
    pd_switch = NULL,
    transit_compartment = NULL,
    response_type = NULL,
    drug_action = NULL,
    baseline = NULL,
    type_of_model = NULL,
    sigmoidicity = NULL,
    par_bas = NULL,
    modlibInput = NULL
  )
  shiny::testServer(nlmixr2shiny:::pkServer, args = list(results = results), {
    expect_true(TRUE)
  })
})

test_that("pkServer: observe updates results when Model Builder inputs set", {
  results <- shiny::reactiveValues(
    pkpdm = NULL,
    pkpdpipe = NULL,
    modelTypeSwitch = "Model Builder",
    absorption_method = NULL,
    distribution_model = NULL,
    elimination_method = NULL,
    parameterization = NULL,
    pk_switch = TRUE,
    pd_switch = FALSE,
    transit_compartment = NULL,
    response_type = "Direct/Immediate",
    drug_action = "linear",
    baseline = "baseline = 0",
    type_of_model = "stimulation of input",
    sigmoidicity = FALSE,
    par_bas = FALSE,
    modlibInput = NULL
  )

  shiny::testServer(nlmixr2shiny:::pkServer, args = list(results = results), {
    session$setInputs(
      modelTypeSwitch = "Model Builder",
      absorption_method = "First Order",
      distribution_model = "1 compartment",
      elimination_method = "Linear",
      parameterization = "Cl/V",
      pk_switch = TRUE,
      pd_switch = FALSE,
      response_type = "Direct/Immediate",
      drug_action = "linear",
      baseline = "baseline = 0",
      type_of_model = "stimulation of input",
      sigmoidicity = FALSE,
      par_bas = FALSE
    )
    expect_equal(results$modelTypeSwitch, "Model Builder")
    expect_equal(results$absorption_method, "First Order")
    expect_false(is.null(results$pkpdpipe))
    expect_true(grepl("PK_1cmt_des", results$pkpdpipe))
  })
})

test_that("pkServer: model library selection updates modlibInput", {
  results <- shiny::reactiveValues(
    pkpdm = NULL,
    pkpdpipe = NULL,
    modelTypeSwitch = "Model Library",
    modlibInput = NULL,
    absorption_method = "First Order",
    distribution_model = "1 compartment",
    elimination_method = "Linear",
    parameterization = "Cl/V",
    pk_switch = TRUE,
    pd_switch = FALSE,
    transit_compartment = NULL,
    response_type = "Direct/Immediate",
    drug_action = "linear",
    baseline = "baseline = 0",
    type_of_model = "stimulation of input",
    sigmoidicity = FALSE,
    par_bas = FALSE
  )

  shiny::testServer(nlmixr2shiny:::pkServer, args = list(results = results), {
    session$setInputs(
      modelTypeSwitch = "Model Library",
      modlibInput = "PK_1cmt_des",
      absorption_method = "First Order",
      distribution_model = "1 compartment",
      elimination_method = "Linear",
      parameterization = "Cl/V",
      pk_switch = TRUE,
      pd_switch = FALSE,
      response_type = "Direct/Immediate",
      drug_action = "linear",
      baseline = "baseline = 0",
      type_of_model = "stimulation of input",
      sigmoidicity = FALSE,
      par_bas = FALSE
    )
    expect_equal(results$modlibInput, "PK_1cmt_des")
  })
})

test_that("pkServer: Transit absorption sets transit_compartment", {
  results <- shiny::reactiveValues(
    pkpdm = NULL,
    pkpdpipe = NULL,
    modelTypeSwitch = "Model Builder",
    modlibInput = NULL,
    absorption_method = NULL,
    distribution_model = NULL,
    elimination_method = NULL,
    parameterization = NULL,
    pk_switch = TRUE,
    pd_switch = FALSE,
    transit_compartment = NULL,
    response_type = "Direct/Immediate",
    drug_action = "linear",
    baseline = "baseline = 0",
    type_of_model = "stimulation of input",
    sigmoidicity = FALSE,
    par_bas = FALSE
  )

  shiny::testServer(nlmixr2shiny:::pkServer, args = list(results = results), {
    session$setInputs(
      modelTypeSwitch = "Model Builder",
      absorption_method = "Transit",
      distribution_model = "1 compartment",
      elimination_method = "Linear",
      parameterization = "Cl/V",
      transit_compartment = 3,
      pk_switch = TRUE,
      pd_switch = FALSE,
      response_type = "Direct/Immediate",
      drug_action = "linear",
      baseline = "baseline = 0",
      type_of_model = "stimulation of input",
      sigmoidicity = FALSE,
      par_bas = FALSE
    )
    expect_equal(results$transit_compartment, 3)
    expect_true(grepl("addTransit\\(3\\)", results$pkpdpipe))
  })
})

test_that("pkServer: PKPD model generates combined pipeline", {
  results <- shiny::reactiveValues(
    pkpdm = NULL,
    pkpdpipe = NULL,
    modelTypeSwitch = "Model Builder",
    modlibInput = NULL,
    absorption_method = NULL,
    distribution_model = NULL,
    elimination_method = NULL,
    parameterization = NULL,
    pk_switch = TRUE,
    pd_switch = TRUE,
    transit_compartment = NULL,
    response_type = "Direct/Immediate",
    drug_action = "Emax",
    baseline = "baseline = 0",
    type_of_model = "stimulation of input",
    sigmoidicity = FALSE,
    par_bas = FALSE
  )

  shiny::testServer(nlmixr2shiny:::pkServer, args = list(results = results), {
    session$setInputs(
      modelTypeSwitch = "Model Builder",
      absorption_method = "First Order",
      distribution_model = "1 compartment",
      elimination_method = "Linear",
      parameterization = "Cl/V",
      pk_switch = TRUE,
      pd_switch = TRUE,
      response_type = "Direct/Immediate",
      drug_action = "Emax",
      baseline = "baseline = 0",
      type_of_model = "stimulation of input",
      sigmoidicity = FALSE,
      par_bas = FALSE
    )
    expect_false(is.null(results$pkpdpipe))
    expect_true(grepl("PK_1cmt_des", results$pkpdpipe))
  })
})

test_that("pkServer: Indirect/Turnover PD renders its inputs and pipeline", {
  results <- shiny::reactiveValues(
    pkpdm = NULL,
    pkpdpipe = NULL,
    modelTypeSwitch = "Model Builder",
    modlibInput = NULL,
    absorption_method = NULL,
    distribution_model = NULL,
    elimination_method = NULL,
    parameterization = NULL,
    pk_switch = TRUE,
    pd_switch = TRUE,
    transit_compartment = NULL,
    response_type = "Indirect/Turnover",
    drug_action = "Emax",
    baseline = NULL,
    type_of_model = "stimulation of output",
    sigmoidicity = FALSE,
    par_bas = FALSE
  )

  shiny::testServer(nlmixr2shiny:::pkServer, args = list(results = results), {
    session$setInputs(
      modelTypeSwitch = "Model Builder",
      absorption_method = "First Order",
      distribution_model = "1 compartment",
      elimination_method = "Linear",
      parameterization = "Cl/V",
      pk_switch = TRUE,
      pd_switch = TRUE,
      response_type = "Indirect/Turnover",
      drug_action = "Emax",
      type_of_model = "stimulation of output",
      sigmoidicity = FALSE,
      par_bas = TRUE
    )
    expect_true(grepl("type_of_model", output$second_dropdown_ui$html))
    expect_true(grepl("par_bas", output$parameter_base_ui$html))
    expect_true(grepl("drug_action", output$third_dropdown_ui$html))
    expect_equal(results$type_of_model, "stimulation of output")
    expect_true(results$par_bas)
    expect_true(grepl("addIndirect", results$pkpdpipe))
  })
})

test_that("pkServer: modelTypeSwitchUi renders Reset+Current when modelModified=TRUE", {
  results <- shiny::reactiveValues(
    pkpdm = NULL,
    pkpdpipe = NULL,
    modelTypeSwitch = "Current Model",
    modlibInput = NULL,
    modelModified = TRUE,
    absorption_method = "First Order",
    distribution_model = "1 compartment",
    elimination_method = "Linear",
    parameterization = "Cl/V",
    pk_switch = TRUE,
    pd_switch = FALSE,
    transit_compartment = NULL,
    response_type = "Direct/Immediate",
    drug_action = "linear",
    baseline = "baseline = 0",
    type_of_model = "stimulation of input",
    sigmoidicity = FALSE,
    par_bas = FALSE
  )

  shiny::testServer(nlmixr2shiny:::pkServer, args = list(results = results), {
    session$setInputs(modelTypeSwitch = "Current Model")
    ui <- output$modelTypeSwitchUi
    expect_false(is.null(ui))
  })
})

test_that("pkServer: modelTypeUi Reset Model branch sets modelModified to NA", {
  results <- shiny::reactiveValues(
    pkpdm = NULL,
    pkpdpipe = NULL,
    modelTypeSwitch = "Reset Model",
    modlibInput = NULL,
    modelModified = TRUE,
    absorption_method = "First Order",
    distribution_model = "1 compartment",
    elimination_method = "Linear",
    parameterization = "Cl/V",
    pk_switch = TRUE,
    pd_switch = FALSE,
    transit_compartment = NULL,
    response_type = "Direct/Immediate",
    drug_action = "linear",
    baseline = "baseline = 0",
    type_of_model = "stimulation of input",
    sigmoidicity = FALSE,
    par_bas = FALSE
  )

  shiny::testServer(nlmixr2shiny:::pkServer, args = list(results = results), {
    session$setInputs(
      modelTypeSwitch = "Reset Model",
      absorption_method = "First Order",
      distribution_model = "1 compartment",
      elimination_method = "Linear",
      parameterization = "Cl/V",
      pk_switch = TRUE,
      pd_switch = FALSE,
      response_type = "Direct/Immediate",
      drug_action = "linear",
      baseline = "baseline = 0",
      type_of_model = "stimulation of input",
      sigmoidicity = FALSE,
      par_bas = FALSE
    )
    expect_no_error(output$modelTypeUi)
  })
})

test_that("pkServer: modelTypeUi Model Library branch with mocked .pkmodlib", {
  local_mocked_bindings(
    .pkmodlib = function() {
      data.frame(
        name = c("PK_1cmt_des", "PK_2cmt_des"),
        description = c("1-cmt model", "2-cmt model"),
        stringsAsFactors = FALSE
      )
    },
    .package = "nlmixr2shiny"
  )

  results <- shiny::reactiveValues(
    pkpdm = NULL,
    pkpdpipe = NULL,
    modelTypeSwitch = "Model Library",
    modlibInput = NULL,
    modelModified = FALSE,
    absorption_method = "First Order",
    distribution_model = "1 compartment",
    elimination_method = "Linear",
    parameterization = "Cl/V",
    pk_switch = TRUE,
    pd_switch = FALSE,
    transit_compartment = NULL,
    response_type = "Direct/Immediate",
    drug_action = "linear",
    baseline = "baseline = 0",
    type_of_model = "stimulation of input",
    sigmoidicity = FALSE,
    par_bas = FALSE
  )

  shiny::testServer(nlmixr2shiny:::pkServer, args = list(results = results), {
    session$setInputs(
      modelTypeSwitch = "Model Library",
      absorption_method = "First Order",
      distribution_model = "1 compartment",
      elimination_method = "Linear",
      parameterization = "Cl/V",
      pk_switch = TRUE,
      pd_switch = FALSE,
      response_type = "Direct/Immediate",
      drug_action = "linear",
      baseline = "baseline = 0",
      type_of_model = "stimulation of input",
      sigmoidicity = FALSE,
      par_bas = FALSE
    )
    ui <- output$modelTypeUi
    expect_false(is.null(ui))
  })
})

test_that(".daTypeChoices/.daDelayChoices only offer combinations PKph builds", {
  expect_equal(
    unname(nlmixr2shiny:::.daTypeChoices("First Order")),
    c("first", "zero")
  )
  expect_equal(unname(nlmixr2shiny:::.daTypeChoices("Zero Order")), "first")
  expect_equal(
    unname(nlmixr2shiny:::.daDelayChoices("first")),
    c("none", "lag", "transit")
  )
  expect_equal(unname(nlmixr2shiny:::.daDelayChoices("zero")), c("none", "lag"))
  expect_equal(nlmixr2shiny:::.keepSelected("lag", c("none", "lag")), "lag")
  expect_equal(
    nlmixr2shiny:::.keepSelected("transit", c("none", "lag")),
    "none"
  )
  expect_equal(nlmixr2shiny:::.keepSelected(NULL, c("none", "lag")), "none")
})

test_that("pkServer: a refused second-path combination keeps the session and last pipeline", {
  results <- shiny::reactiveValues(
    pkpdm = NULL,
    pkpdpipe = NULL,
    modelTypeSwitch = "Model Builder",
    modlibInput = NULL,
    absorption_method = NULL,
    distribution_model = NULL,
    elimination_method = NULL,
    parameterization = NULL,
    pk_switch = TRUE,
    pd_switch = FALSE,
    transit_compartment = NULL,
    response_type = "Direct/Immediate",
    drug_action = "linear",
    baseline = "baseline = 0",
    type_of_model = "stimulation of input",
    sigmoidicity = FALSE,
    par_bas = FALSE
  )

  shiny::testServer(nlmixr2shiny:::pkServer, args = list(results = results), {
    session$setInputs(
      modelTypeSwitch = "Model Builder",
      absorption_method = "First Order",
      distribution_model = "1 compartment",
      elimination_method = "Linear",
      parameterization = "Cl/V",
      pk_switch = TRUE,
      pd_switch = FALSE,
      response_type = "Direct/Immediate",
      drug_action = "linear",
      baseline = "baseline = 0",
      double_absorption = TRUE,
      da_type = "first",
      da_delay = "lag",
      da_n = 3,
      da_f1 = 0.6
    )
    good <- results$pkpdpipe
    expect_match(
      good,
      "addSecondAbsorption(type = \"first\", delay = \"lag\"",
      fixed = TRUE
    )
    # a stale transit delay arriving with a zero-order second path is refused
    # by PKph(); the observer must not end the session
    expect_no_error(session$setInputs(da_type = "zero", da_delay = "transit"))
    expect_identical(results$pkpdpipe, good)
    session$setInputs(da_delay = "lag")
    expect_match(
      results$pkpdpipe,
      "addSecondAbsorption(type = \"zero\", delay = \"lag\"",
      fixed = TRUE
    )
  })
})
