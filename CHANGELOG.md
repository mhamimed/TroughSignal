# Changelog

## v1.0.4 - TroughSignal

First deployed version of TroughSignal.

- **Validation wording** - disclaimer, About page, Model page and README state the external result: PFS C-index 0.65 (95% CI 0.56-0.72, n = 87, AP-HM pembrolizumab cohort) and that the early-progression model could not be validated (AUC 0.63, 11 events). New *External validation* tab and two new cards on the Model page. Early progression is labelled **exploratory** (ring, plot, table, key message). Typo "validatd" fixed.
- **Impossible values stop the prediction** - Ctrough,C1 must be above 0 and at most 500 mg/L; albumin 10-60 g/L; NLR 0.1-100; ASAT and ALAT 1-1000 IU/L (limits in `HARD_LIMITS`, `fct_models.R`). A red message lists the problem. Negative values are blocked on the server side too.
- **No extrapolation of covariates** - values outside the PIONeeR range (albumin, NLR, ASAT, ALAT) are replaced by the nearest limit of that range for the prediction; a warning and the "Covariates used" table show the typed and the used value. This removes the 100% early-progression risk seen with ASAT 900 or NLR 200, and the 1.9-month median PFS seen with albumin 5.
- Settings file is now `~/.troughsignal_settings.R`; bundle metadata set to TroughSignal 1.0.4.
- **Load example** fills the predictors: pembrolizumab 9.5 mg/L, 2nd line or higher, PD-L1 <1%, albumin 35 g/L, ECOG 1, NLR 5, ASAT 25, ALAT 20 (all inside the PIONeeR range).
