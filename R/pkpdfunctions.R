PKph <- function(absorption_method,
                 distribution_model,
                 elimination_method,
                 parameterization,
                 transit_compartment = NULL,
                 transit_type = "ode",
                 double_absorption = FALSE,
                 da_type = "first",
                 da_delay = "none",
                 da_n = 3,
                 da_f1 = 0.7,
                 da_transit_type = "ode",
                 metabolite = FALSE,
                 metabolite_transform = "fraction",
                 metabolite_reversible = FALSE,
                 metabolite_nperipheral = 0L,
                 metabolite_elimination = "linear",
                 first_pass = FALSE,
                 first_pass_fd = 0.5) {
  parme <- ""
  if(length(parameterization)==1){
    if(distribution_model=="1 compartment" && length(distribution_model)==1){
      parme <- switch(parameterization, "kel"='pkTrans("k")',
                      "Cl/V"="",
                      "alpha"='pkTrans("alpha")')
    } else if(distribution_model=="2 compartment" && length(distribution_model)==1){
      parme <- switch(parameterization, "kel"='pkTrans("k")',
                      "Cl/Vss"='pkTrans("vss")',
                      "Cl/V"="",
                      "alpha"='pkTrans("alpha")',
                      "aob"='pkTrans("aob")',
                      "k21"='pkTrans("k21")'
      )
    } else if(distribution_model=="3 compartment" && length(distribution_model)==1){
      parme <- switch(parameterization, "kel"='pkTrans("k")',
                      "Cl/V"="",
                      "alpha"='pkTrans("alpha")',
                      "k21"='pkTrans("k21")'
      )
    }
  }

  cmt <- switch(distribution_model, "1 compartment"="nlmixr2lib::readModelDb('PK_1cmt_des')",
                "2 compartment"="nlmixr2lib::readModelDb('PK_2cmt_des')",
                "3 compartment"="nlmixr2lib::readModelDb('PK_3cmt_des')")



  pkpipe <- character(0)
  pkpipe <- c(pkpipe, cmt)
  #parme <- ifelse(parameterization=="Cl/V", "",paste("pkTrans(","'",parameterization,"'",")",sep=""))
  pkpipe <- c(pkpipe, parme)
  Elim <- ifelse(elimination_method=="Linear","","convertMM()")
  pkpipe <- c(pkpipe, Elim)

  if(absorption_method=="Transit"){
    # the transit delay is either an explicit compartment chain (the ODE
    # form) or the analytic transit() input parameterized by Mtt and Ktr
    if (identical(transit_type, "analytic")) {
      tran <- "addTransitAnalytic()"
    } else {
      tran <- paste("addTransit(",transit_compartment,")",sep="")
    }
  } else if(absorption_method=="First Order"){
    tran <- ""
  }else if(absorption_method=="IV/Infusion/Bolus"){

    tran <- "removeDepot()"
  } else if(absorption_method=="Zero Order"){

    tran <- "addZeroOrderAbs()"
  } else{
    tran <- "addWeibullAbs()"
  }
  pkpipe <- c(pkpipe, tran)

  # a second absorption path fans one dose record out to depot + depot2
  # with a logit F1 split (nlmixr2lib#526); it composes with any
  # single-path absorption above except a removed depot.  Shiny inputs
  # are NULL before the conditional panels first render, so fall back
  # to the defaults rather than emitting invalid syntax (e.g. f1 = ).
  if (isTRUE(double_absorption) && absorption_method != "IV/Infusion/Bolus") {
    if (is.null(da_type)) da_type <- "first"
    if (is.null(da_delay)) da_delay <- "none"
    if (is.null(da_n)) da_n <- 3
    if (is.null(da_f1)) da_f1 <- 0.7
    da_type <- match.arg(da_type, c("first", "zero"))
    da_delay <- match.arg(da_delay, c("none", "lag", "transit"))
    # a zero-order second path is a modeled duration on central; it has no
    # transit chain to delay, so rxode2 refuses the combination
    if (da_type == "zero" && da_delay == "transit") {
      stop("a zero-order second path cannot use a transit delay; choose none or lag", call. = FALSE)
    }
    # two zero-order routes would each need a modeled duration on central
    if (da_type == "zero" && absorption_method == "Zero Order") {
      stop("a zero-order second path cannot follow a zero-order first path", call. = FALSE)
    }
    da_call <- paste0("addSecondAbsorption(type = \"", da_type,
      "\", delay = \"", da_delay, "\"")
    if (da_delay == "transit") {
      if (identical(da_transit_type, "analytic")) {
        da_call <- paste0(da_call, ", transitType = \"analytic\"")
      } else {
        da_call <- paste0(da_call, ", n = ", as.integer(da_n))
      }
    }
    da_call <- paste0(da_call, ", f1 = ", da_f1, ")")
    pkpipe <- c(pkpipe, da_call)
  }

  # a parent-metabolite model: the metabolite is formed from the parent's
  # elimination (a fraction of it, or a free transfer rate) and has its own
  # elimination and optional peripheral compartments
  if (isTRUE(metabolite)) {
    met_call <- "addMetabolite("
    if (identical(metabolite_transform, "rate")) {
      met_call <- paste0(met_call, "transform = \"rate\"")
      if (isTRUE(metabolite_reversible)) {
        met_call <- paste0(met_call, ", reversible = TRUE")
      }
    }
    if (metabolite_nperipheral > 0L) {
      met_call <- paste0(met_call, ", nperipheral = ", as.integer(metabolite_nperipheral))
    }
    if (identical(metabolite_elimination, "Michaelis-Menten")) {
      met_call <- paste0(met_call, ", elimination = \"mm\"")
    }
    met_call <- paste0(met_call, ")")
    pkpipe <- c(pkpipe, met_call)
  }

  # the first-pass effect splits the dose between the parent's and the
  # metabolite's central compartments
  if (isTRUE(first_pass)) {
    pkpipe <- c(pkpipe, paste0("addFirstPassEffect(fd = ", first_pass_fd, ")"))
  }

  pkpipe <- pkpipe[pkpipe != ""]
  pkpipe <- paste(pkpipe, collapse="|>\n\t")

  #model <- eval(str2lang(pkpipe))

  return(pkpipe)
}



PDph <- function(response_type = c("Direct/Immediate", "Indirect/Turnover", "Effect Compartment"),
                 drug_action = c("Emax", "Imax", "linear", "logarithmic", "quadratic"),
                 baseline = NULL,
                 type_of_model = c("stimulation of input", "stimulation of output",
                                   "inhibition of input", "inhibition of output"),
                 sigmoidicity = FALSE,
                 par_bas = FALSE) {

  # Check input validity for logical parameters
  checkmate::assertLogical(sigmoidicity, any.missing = FALSE, len = 1)
  checkmate::assertLogical(par_bas, any.missing = FALSE, len = 1)

  # Match the type_of_model and drug_action arguments
  type_of_model <- match.arg(type_of_model)
  drug_action <- match.arg(drug_action)

  # Initialize pdpipe
  pdpipe <- character(0)

  # Determine response type
  if (response_type == "Direct/Immediate") {
    resp <- "addDirectLin()"
  } else if (response_type == "Effect Compartment") {
    resp <- "addEffectCmtLin()"
  } else if (response_type == "Indirect/Turnover" && type_of_model == "stimulation of input") {
    resp <- 'addIndirectLin(stim="in")'
  } else if (response_type == "Indirect/Turnover" && type_of_model == "stimulation of output") {
    resp <- 'addIndirectLin(stim="out")'
  } else if (response_type == "Indirect/Turnover" && type_of_model == "inhibition of input") {
    resp <- 'addIndirectLin(inhib="in")'
  } else if (response_type == "Indirect/Turnover" && type_of_model == "inhibition of output") {
    resp <- 'addIndirectLin(inhib="out")'
  }

  pdpipe <- c(pdpipe, resp)

  # Handle baseline only if it is not NULL
  if (!is.null(baseline)) {
    baseline <- match.arg(baseline, c("baseline = 0", "constant", "1-exp", "linear", "exp"))

    basel <- switch(baseline,
                    "baseline = 0" = "",  # No action for baseline = 0
                    "constant" = "addBaselineConst()",
                    "1-exp" = "addBaseline1exp()",
                    "linear" = "addBaselineLin()",
                    "exp" = "addBaselineExp()"
    )

    pdpipe <- c(pdpipe, basel)
  }

  # Handle drug action
  if (drug_action == "linear") {
    drAc <- ""
  } else if (drug_action == "Emax" && sigmoidicity == TRUE) {
    drAc <- "convertEmaxHill()"
  } else if (drug_action == "Emax" && sigmoidicity == FALSE) {
    drAc <- "convertEmax()"
  } else if (drug_action == "Imax" && sigmoidicity == TRUE) {
    drAc <- 'convertEmaxHill(emax="Imax", ec50="IC50")'
  } else if (drug_action == "Imax" && sigmoidicity == FALSE) {
    drAc <- 'convertEmax(emax="Imax", ec50="IC50")'
  } else if (drug_action == "logarithmic") {
    drAc <- 'convertLogLin()'
  } else if (drug_action == "quadratic") {
    drAc <- 'convertQuad()'
  }

  pdpipe <- c(pdpipe, drAc)

  # Handle par_bas logic
  if (par_bas == TRUE) {
    pdpipe <- c(pdpipe, "convertKinR0()")
  }

  # Remove empty elements from pdpipe and concatenate with a pipe separator
  pdpipe <- pdpipe[pdpipe != ""]
  pdpipe <- paste(pdpipe, collapse = "|>\n\t")

  # Return the final pipe string
  return(pdpipe)
}



jPh <- function(pkO,pdO){
  checkmate::assertCharacter(pkO, len = 1, any.missing = FALSE)
  checkmate::assertCharacter(pdO, len = 1, any.missing = FALSE)
  joined <- c(pkO,pdO)
  joined <- joined[joined!=""]
  joined <- paste(joined,collapse = "|>\n\t")
  #pkpdmodel <- eval(str2lang(joined))
  return(joined)
}
