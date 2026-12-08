# guptapneumoniapexa

The Gupta postoperative pneumonia (POP) model: risk of pneumonia within 30 days of surgery. Packaged as a ModelsCloud service.

**Sources**
- Gupta H, Gupta PK, Schuller D, et al. Development and validation of a risk calculator for predicting postoperative pneumonia. *Mayo Clin Proc* 2013;88:1241–1249. [doi:10.1016/j.mayocp.2013.06.027](https://doi.org/10.1016/j.mayocp.2013.06.027)
- Coefficients from the authors' calculator at [surgicalriskcalculator.com](https://www.surgicalriskcalculator.com/postoperative-pneumonia-risk-calculator), as published in its `assets/models.js`.

## Model

```
L = −2.8977 + procedure + ASA + 0.0144 × age + COPD + functional status + sepsis + smoking
risk = exp(L) / (1 + exp(L))
```

| Term | Levels (coefficient) |
|---|---|
| ASA class | 1 (−3.0225), 2 (−1.6057), 3 (−0.4915), 4 (0.0123), 5 (0) |
| COPD | no (−0.4553), yes (0) |
| Functional status | independent (0), partially dependent (0.7653), totally dependent (0.94) |
| Preoperative sepsis | none (−0.7641), SIRS (0), sepsis (−0.0842), septic shock (0.1048) |
| Smoking within the year before surgery | no (−0.4306), yes (0) |
| Procedure | 21 groups; hernia is the reference (0). Foregut/HPB 1.066, thoracic 0.8901, aortic 0.7178, … peripheral vascular −0.4519, … breast −2.3318 |

- **Peripheral vascular is −0.4519.** The authors' page calls this the published value. Their 2013 spreadsheet had a sign typo (`--0.4519`, i.e. +0.4519) and has been withdrawn. With the typo, the odds for every peripheral vascular patient are 2.47 times too high. All other coefficients in the spreadsheet are identical.
- **Outcome.** Pneumonia within 30 days of the operation that was not present before it (2007 ACS NSQIP definition).
- **COPD** is NSQIP's "history of severe COPD": functional disability, past hospitalization or chronic bronchodilator therapy for COPD, or FEV1 below 75% of predicted. The calculator labels it "GOLD stage 2-4 COPD".
- **Data.** 211,410 patients (2007 NSQIP; 1.8% had pneumonia), validated on 257,385 (2008). The C statistic was 0.860 and 0.855.
- **Age** is 16–100. NSQIP 2007 excluded patients under 16; the calculator allows up to 100.
- The reference levels are those of the authors' calculator. Predictions do not depend on this choice.
- Invalid codes are rejected. The spreadsheet instead silently used the reference level.

## Validation

| Check | Result |
|---|---|
| 28 cases computed from the authors' coefficients (every procedure, every level, 4 peripheral vascular cases) | linear predictor and risk agree to 1e-12; displayed % identical |
| 2013 spreadsheet's cached result (aortic, ASA 3, age 70, no COPD, independent, no sepsis, smoker) | 0.0530103995160626, identical |
| Coefficients vs the 2013 spreadsheet | identical except the peripheral vascular sign |
| Coefficients vs an open-access review that reproduces them (Lee & Lee, *Tuberc Respir Dis* 2025;88:90) | identical, including −0.4519 |
| Live calculator ([surgicalriskcalculator.com](https://www.surgicalriskcalculator.com/postoperative-pneumonia-risk-calculator), 7 Dec 2026), 8 cases covering every ASA class, sepsis level and functional status | 8 / 8 displayed % identical, including both peripheral vascular cases (1.59% and 17.13%; the old +0.4519 would give 3.84% and 33.80%) |

The paper's full text is paywalled and was not read, so the coefficients are not checked against the paper's own table.

## Service

`model_run()` takes `procedure` (code 1–21, label or short name), `asa` (1–5), `age`, `copd` (yes/no), `functional_status` (`independent`, `partially dependent` or `totally dependent`), `sepsis` (`none`, `sepsis`, `septic shock` or `SIRS`) and `smoking` (yes/no). It returns `risk`, `risk_percent`, `risk_percent_2dp`, the linear predictor, each term and the values used.

```r
model_run(procedure = "Aortic", asa = 3, age = 70, copd = "no", functional_status = "independent",
          sepsis = "none", smoking = "yes")
# risk 0.05301 (5.30%)
```

The authors state that their calculators "are free to download and distribute". This package is new code written from the published coefficients, with citation. It is not endorsed by the authors.
