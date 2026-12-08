cases <- jsonlite::fromJSON(test_path("pop_reference_cases.json"), simplifyVector = FALSE)

test_that("the 28 reference cases are reproduced", {
  # Cases evaluated independently (Python) from the coefficients in the authors' models.js.
  for (r in cases) {
    m <- .pop_lp(r$proc, r$asa, r$age, r$copd, r$func, r$sepsis, r$smoke)
    expect_equal(m$lp, r$linear_predictor, tolerance = 1e-12, info = r$id)
    expect_equal(stats::plogis(m$lp), r$risk, tolerance = 1e-12, info = r$id)
    if (!isTRUE(r$lp_only)) {
      o <- pop_risk(r$proc, r$asa, r$age, r$copd, r$func, r$sepsis, r$smoke)
      expect_equal(o$risk, r$risk, tolerance = 1e-12, info = r$id)
      expect_identical(sprintf("%.2f%%", o$risk_percent), r$shown, info = r$id)
    }
  }
  expect_length(cases, 28)
  expect_setequal(vapply(cases, function(r) r$proc, 1), 1:21)
})

test_that("all-reference profile gives the intercept", {
  expect_identical(.pop_lp(10, 5, 0, 1, 0, 3, 1)$lp, -2.8977)
})

test_that("the 2013 spreadsheet's cached value for its saved example", {
  # POPriskcalculator.xls (20 May 2013), Calculator!N17: aortic, ASA 3, age 70, no COPD,
  # independent, no sepsis, smoker. Not a peripheral vascular case, so the sign typo does not apply.
  expect_equal(model_run(model_input = get_default_input())$risk, 0.0530103995160626, tolerance = 1e-14)
})

test_that("peripheral vascular uses the corrected sign, -0.4519", {
  expect_identical(pop_risk("Peripheral Vascular", 3, 65, "no", "independent", "none", "yes")$terms$procedure,
                   -0.4519)
  for (r in cases) {
    if (r$proc == 16) {
      # The withdrawn spreadsheet (+0.4519) gives a higher risk for every peripheral vascular case.
      expect_gt(r$spreadsheet_2013_risk, r$risk)
      expect_equal(stats::qlogis(r$spreadsheet_2013_risk) - stats::qlogis(r$risk), 0.9038, tolerance = 1e-9,
                   info = r$id)
    } else {
      expect_equal(r$spreadsheet_2013_risk, r$risk, tolerance = 1e-14, info = r$id)
    }
  }
})

test_that("labels, codes and short names give the same result", {
  ref <- pop_risk(16, 4, 75, 1, 1, 1, 1)$risk
  expect_equal(pop_risk("peripheral vascular", "ASA 4", "75", "Yes", "Partially dependent",
                        "Preoperative sepsis", TRUE)$risk, ref)
  expect_equal(pop_risk("16", "4", 75, "yes", "partially", "sepsis", "smoker")$risk, ref)
  expect_equal(model_run(proc = "Peripheral Vascular", asa_class = 4, age = 75, hxcopd = "yes",
                         functional = 1, preoperative_sepsis = 1, smoke = "yes")$risk, ref)
  expect_identical(pop_risk(10, 5, 50, 1, 0, "Preoperative systemic inflammatory response syndrome (SIRS)", 1)$terms$sepsis,
                   0)
  expect_identical(pop_risk(10, 5, 50, 1, 0, "Without", 1)$terms$sepsis, -0.7641)
  expect_identical(pop_risk(10, 5, 50, 1, 0, "Severe sepsis/septic shock", 1)$terms$sepsis, 0.1048)
  expect_identical(pop_risk(10, 5, 50, "no", 0, 3, "no")$terms[c("copd", "smoking")],
                   list(copd = -0.4553, smoking = -0.4306))
  expect_identical(pop_risk("Neck (Thyoid and Parathyroid)", 3, 50, 0, 0, 0, 0)$values_used$procedure_code, 12L)
})

test_that("invalid inputs are rejected, not silently defaulted", {
  expect_error(pop_risk(2, 3, 15.9, 0, 0, 0, 0), "age")
  expect_error(pop_risk(2, 3, 101, 0, 0, 0, 0), "age")
  expect_error(pop_risk(2, 3, "seventy", 0, 0, 0, 0), "age")
  expect_error(pop_risk(2, 0, 70, 0, 0, 0, 0), "asa")
  expect_error(pop_risk(2, 6, 70, 0, 0, 0, 0), "asa")
  expect_error(pop_risk(0, 3, 70, 0, 0, 0, 0), "procedure")
  expect_error(pop_risk(22, 3, 70, 0, 0, 0, 0), "procedure")
  expect_error(pop_risk(2, 3, 70, 2, 0, 0, 0), "copd")
  expect_error(pop_risk(2, 3, 70, 0, 3, 0, 0), "functional_status")
  expect_error(pop_risk(2, 3, 70, 0, 0, 4, 0), "sepsis")
  expect_error(pop_risk(2, 3, 70, 0, 0, 0, "former"), "smoking")
  expect_error(model_run(model_input = list(procedure = 2, asa = 3)), "Missing input")
})

test_that("gateway and samples", {
  expect_match(gateway(model_input = get_default_input()), "0.053010399516062")
  expect_length(get_sample_input(), 3)
  expect_identical(vapply(get_sample_input(), function(s) model_run(model_input = s)$risk_percent_2dp, 1),
                   c(5.30, 17.13, 0.87))
})

test_that("live calculator values (surgicalriskcalculator.com, 7 Dec 2026)", {
  # procedure, asa, age, copd, functional status, sepsis, smoking, displayed %
  ui <- list(list(16, 3, 65, 0, 0, 0, 1, 1.59),   # peripheral vascular, corrected -0.4519
             list(16, 4, 75, 1, 1, 1, 1, 17.13),  # peripheral vascular, corrected -0.4519
             list(2, 3, 70, 0, 0, 0, 1, 5.30),
             list(11, 4, 80, 1, 2, 2, 0, 37.70),
             list(10, 2, 45, 0, 0, 3, 0, 0.87),
             list(5, 1, 30, 0, 0, 0, 0, 0.01),
             list(19, 5, 100, 1, 2, 2, 1, 61.71),
             list(12, 2, 55, 1, 1, 1, 0, 2.80))
  for (u in ui) expect_identical(do.call(pop_risk, u[1:7])$risk_percent_2dp, u[[8]], info = paste(u[1:3], collapse = "/"))
})
