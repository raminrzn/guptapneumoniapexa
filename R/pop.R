# Gupta postoperative pneumonia (POP) model (Gupta et al., Mayo Clin Proc
# 2013;88:1241-1249). Coefficients as published by the authors in their current
# calculator (surgicalriskcalculator.com, assets/models.js):
#   L = -2.8977 + procedure + ASA + 0.0144*age + COPD + functional status
#       + sepsis + smoking
#   risk = exp(L) / (1 + exp(L))
# Reference levels are those of the authors' calculator: hernia, ASA 5, COPD yes,
# independent, SIRS for sepsis, and smoker. Predictions do not depend on this
# choice.
#
# Peripheral vascular is -0.4519, the value the authors' page calls the published
# one. The authors' 2013 spreadsheet (POPriskcalculator.xls, now withdrawn) has
# "--0.4519" in its formula, i.e. +0.4519. Every other coefficient is identical
# in the two.

.pop_intercept <- -2.8977
.pop_age <- 0.0144
.pop_proc <- c("1" = -0.847, "2" = 0.7178, "3" = -0.6282, "4" = 0.6841, "5" = -2.3318,
               "6" = 0.1382, "7" = -0.3665, "8" = 1.066, "9" = -0.3951, "10" = 0, "11" = 0.6169,
               "12" = -0.0872, "13" = -0.4101, "14" = -0.5415, "15" = 0.4021, "16" = -0.4519,
               "17" = -0.5075, "18" = -0.5672, "19" = 0.8901, "20" = -1.476, "21" = 0.1076)
.pop_asa <- c("1" = -3.0225, "2" = -1.6057, "3" = -0.4915, "4" = 0.0123, "5" = 0)
.pop_copd <- c("0" = -0.4553, "1" = 0)
.pop_func <- c("0" = 0, "1" = 0.7653, "2" = 0.94)
.pop_sepsis <- c("0" = -0.7641, "1" = -0.0842, "2" = 0.1048, "3" = 0)
.pop_smoke <- c("0" = -0.4306, "1" = 0)
.pop_sepsis_labels <- c("0" = "none", "1" = "preoperative sepsis", "2" = "preoperative septic shock",
                        "3" = "preoperative SIRS")
.pop_age_range <- c(16, 100)

.pop_yesno <- function(x, name, extra = integer()) {
  .gp_choice(x, name, c("0" = 0L, no = 0L, n = 0L, false = 0L, without = 0L, none = 0L,
                        "1" = 1L, yes = 1L, y = 1L, true = 1L, extra))
}

.pop_copd_code <- function(x) .pop_yesno(x, "copd")

.pop_smoking_code <- function(x) {
  .pop_yesno(x, "smoking", c(nonsmoker = 0L, smoker = 1L, currentsmoker = 1L))
}

.pop_sepsis_code <- function(x) {
  .gp_choice(x, "sepsis", c("0" = 0L, none = 0L, no = 0L, without = 0L,
                            "1" = 1L, sepsis = 1L, preoperativesepsis = 1L,
                            "2" = 2L, septicshock = 2L, shock = 2L, preoperativesepticshock = 2L,
                            severesepsissepticshock = 2L, severesepsisshock = 2L,
                            "3" = 3L, sirs = 3L, preoperativesirs = 3L,
                            systemicinflammatoryresponsesyndrome = 3L,
                            preoperativesystemicinflammatoryresponsesyndromesirs = 3L))
}

.pop_age_value <- function(x) {
  a <- .gp_scalar(x, "age")
  a <- suppressWarnings(as.numeric(a))
  if (is.na(a) || !is.finite(a)) stop("age must be a number.", call. = FALSE)
  if (a < .pop_age_range[1] || a > .pop_age_range[2])
    stop("age must be between 16 and 100 years.", call. = FALSE)
  a
}

# Linear predictor from coded inputs (no range checks). Terms in the calculator's order.
.pop_lp <- function(proc, asa, age, copd, func, sepsis, smoke) {
  terms <- list(intercept = .pop_intercept, procedure = .pop_proc[[as.character(proc)]],
                asa = .pop_asa[[as.character(asa)]], age = .pop_age * age,
                copd = .pop_copd[[as.character(copd)]],
                functional_status = .pop_func[[as.character(func)]],
                sepsis = .pop_sepsis[[as.character(sepsis)]],
                smoking = .pop_smoke[[as.character(smoke)]])
  list(lp = sum(unlist(terms)), terms = terms)
}

#' Gupta postoperative pneumonia risk
#'
#' Risk of pneumonia within 30 days of surgery (2007 ACS NSQIP definition) from
#' the Gupta postoperative pneumonia model, using the coefficients of the
#' authors' current calculator.
#'
#' @param procedure Procedure group: a code 1-21, the calculator's label, or a
#'   short name (e.g. `"aortic"`, `"hernia"`, `"peripheral vascular"`).
#' @param asa ASA class, 1-5.
#' @param age Age in years, 16-100 (NSQIP 2007 excluded patients under 16; the
#'   authors' calculator allows up to 100).
#' @param copd History of severe COPD, yes/no (1/0): NSQIP's definition
#'   (functional disability, past hospitalization or chronic bronchodilator
#'   therapy for COPD, or FEV1 below 75% of predicted). The authors' calculator
#'   labels it "GOLD stage 2-4 COPD".
#' @param functional_status `"independent"` (0), `"partially dependent"` (1) or
#'   `"totally dependent"` (2).
#' @param sepsis `"none"` (0), `"sepsis"` (1), `"septic shock"` (2) or `"SIRS"` (3),
#'   preoperative.
#' @param smoking Smoked cigarettes within the year before surgery, yes/no (1/0).
#' @return A list with `risk`, `risk_percent`, `risk_percent_2dp`,
#'   `linear_predictor`, `terms` and `values_used`.
#' @export
pop_risk <- function(procedure, asa, age, copd, functional_status, sepsis, smoking) {
  pr <- .gp_procedure(procedure)
  asa_c <- .gp_asa(asa)
  a <- .pop_age_value(age)
  cp <- .pop_copd_code(copd)
  fn <- .gp_functional(functional_status)
  se <- .pop_sepsis_code(sepsis)
  sm <- .pop_smoking_code(smoking)
  m <- .pop_lp(pr, asa_c, a, cp, fn, se, sm)
  risk <- stats::plogis(m$lp)
  list(
    risk = risk,
    risk_percent = 100 * risk,
    risk_percent_2dp = round(100 * risk, 2),
    linear_predictor = m$lp,
    terms = m$terms,
    values_used = list(procedure_code = pr, procedure = .gp_procedures[[as.character(pr)]],
                       asa = asa_c, age = a, copd = cp == 1L,
                       functional_status = .gp_functional_labels[[as.character(fn)]],
                       sepsis = .pop_sepsis_labels[[as.character(se)]], smoking = sm == 1L))
}
