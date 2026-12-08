.gp_vars <- c("procedure", "asa", "age", "copd", "functional_status", "sepsis", "smoking")
.gp_alias <- c(age_years = "age", asa_class = "asa", asaclass = "asa", hxcopd = "copd",
               func = "functional_status", functional = "functional_status",
               functionalstatus = "functional_status", preoperative_sepsis = "sepsis",
               proc = "procedure", procedure_group = "procedure", surgery = "procedure",
               surgery_type = "procedure", smoke = "smoking", smoker = "smoking",
               current_smoker = "smoking")

#' Gupta postoperative pneumonia risk (ModelsCloud entry point)
#' @param ... The input fields as named arguments, or one unnamed list.
#' @param model_input Named list of inputs; see [pop_risk()].
#' @return See [pop_risk()]; inputs echoed under `input`.
#' @export
model_run <- function(..., model_input = NULL) {
  dots <- list(...)
  if (is.null(model_input) && length(dots) == 1L && is.null(names(dots)) && is.list(dots[[1]])) {
    model_input <- dots[[1]]
    dots <- list()
  }
  args <- .gp_normalize(model_input, dots, .gp_vars, .gp_alias)
  if (is.null(args)) stop("No input supplied.", call. = FALSE)
  missing <- setdiff(.gp_vars, names(args))
  if (length(missing))
    stop("Missing input(s): ", paste(missing, collapse = ", "),
         ". Required: procedure (code 1-21 or group name), asa (1-5), age (16-100 years), ",
         "copd (yes/no), functional_status (independent, partially dependent, totally dependent), ",
         "sepsis (none, sepsis, septic shock, SIRS), smoking (yes/no, within the year before surgery).",
         call. = FALSE)
  res <- do.call(pop_risk, args[.gp_vars])
  c(list(model = "Gupta postoperative pneumonia model (Gupta et al., Mayo Clin Proc 2013)",
         outcome = paste("Pneumonia within 30 days of the operation that was not present before it",
                         "(2007 ACS NSQIP definition)")),
    res, list(input = args[.gp_vars]))
}

#' Example inputs
#' @param n Optional number of rows.
#' @param ... Ignored.
#' @export
get_sample_input <- function(n = NULL, ...) {
  rows <- list(
    get_default_input(),
    list(procedure = "Peripheral Vascular", asa = 4, age = 75, copd = "yes",
         functional_status = "partially dependent", sepsis = "sepsis", smoking = "yes"),
    list(procedure = "Hernia (ventral, inguinal, femoral)", asa = 2, age = 45, copd = "no",
         functional_status = "independent", sepsis = "SIRS", smoking = "no"))
  if (!is.null(n)) rows <- utils::head(rows, n)
  rows
}

#' Default input (the spreadsheet's saved example)
#' @param ... Ignored.
#' @export
get_default_input <- function(...) {
  list(procedure = "Aortic", asa = 3, age = 70, copd = "no", functional_status = "independent",
       sepsis = "none", smoking = "yes")
}
