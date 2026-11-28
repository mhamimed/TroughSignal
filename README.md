# TroughSignal

**Try the app online: [TroughSignal](https://01a21f83-7158-70e0-1cb2-33437cf6f39d.share.connect.posit.cloud/)**

**Early progression predictor for advanced lung cancer (NSCLC) treated with anti-PD-(L)1 antibodies.**
Version 1.0.4 - research tool from the PIONeeR study.

TroughSignal takes the drug level measured just before the second dose (the Cycle-1 trough, "Ctrough,C1") and shows:

- the exposure group of the patient (Q1 = lowest level, Q4 = highest level),
- the expected progression-free survival (PFS): median and chances at 6, 12, 18 and 24 months,
- the chance of early progression (within 16 weeks). This part is **exploratory**.

## Important - please read

- This is a **research tool**. Do not use it to make treatment decisions.
- A low drug level is a **sign** of a more severe disease (the body clears the antibody faster). It is **not** a reason to change the dose.
- The result describes **patients with these characteristics**. It cannot say what will happen to one person.

## How well does it work?

| Model | In the PIONeeR study (apparent) | In an independent cohort (87 patients, pembrolizumab) |
|---|---|---|
| PFS | C-index 0.70 | C-index 0.65 (95% CI 0.56-0.72). Moderate. |
| Early progression | AUC 0.83 | AUC 0.63, but only 11 events. **Not validated.** |

In the independent cohort, patients in the lowest exposure group (Q1) had a higher risk of progression than the others (hazard ratio 2.29, 95% CI 1.33-3.93). The model had predicted 1.48 (interval 0.85-2.78), so the result agrees with the model.

## Run the app

You need R. Then, in R:

```r
install.packages(c("shiny", "bslib", "ggplot2", "scales", "jsonlite"))
shiny::runApp("TroughSignal_app_v1.0.4")
```

You can also open `run_app.R` and click Source.

## How to use it

1. Choose the **molecule** (pembrolizumab, nivolumab or atezolizumab) and type the **Ctrough,C1** in mg/L. These two are required.
2. Add the patient data if you have them: line of treatment, PD-L1, albumin, ECOG, NLR, ASAT, ALAT. Line, PD-L1 and albumin matter most.
3. Read the results: exposure group, median PFS, PFS chances, early progression, and the same patient in the other exposure groups.

The **Load example** button fills a test patient (pembrolizumab 9.5 mg/L, 2nd line, PD-L1 below 1%, and typical lab values). The **Clear** button empties the form.

## Missing data

If you leave a field empty, the app fills it with the PIONeeR median (or most common value) and says so in the results. You can switch this off in the form. Molecule and Ctrough,C1 are never filled in.

## Values the app does not accept or changes

- **Impossible values** stop the prediction and an error message is shown. Examples: a negative number, albumin below 10 or above 60 g/L, NLR above 100, ASAT or ALAT above 1000 IU/L, Ctrough,C1 above 500 mg/L.
- **Unusual but possible values** (outside the range seen in PIONeeR) are not extrapolated. The app uses the nearest value of the PIONeeR range, shows a warning and lists the typed and the used value.

## Pages

| Page | What it shows |
|---|---|
| Risk-stratification tool | The form and the results. |
| Exposure map | Where the drug level falls among the four exposure groups of each molecule. |
| Model & performance | Model details, performance in PIONeeR, performance in the independent cohort, and limits. |
| Settings | Default choices (filling of missing data, time points, curve length, colour). Saved in your home folder in `.troughsignal_settings.R`. |

## The models

- **PFS:** log-normal model with line of treatment, PD-L1, albumin and exposure group.
- **Early progression:** logistic model with line of treatment, PD-L1, albumin, ECOG, NLR, ASAT, ALAT and exposure group.
- **Exposure groups** are quartiles inside each molecule. Cut-offs in mg/L: pembrolizumab 8.8 / 11.7 / 15.7, nivolumab 13.6 / 20.7 / 27.3, atezolizumab 55.8 / 67.6 / 81.9. Pembrolizumab alone and with chemotherapy are pooled.
- The file `data/troughsignal_models.json` holds only model numbers. It has no patient data.

## Limits

- One study cohort. The independent check used 87 patients, one centre, pembrolizumab only.
- Nivolumab and atezolizumab have only 37 and 38 patients (about 9-10 per exposure group). Read them as indicative.
- The early-progression model is exploratory (too few events to validate it).
- The app was checked by reading the code and by recalculating results outside R. Please start it once and click through before you use it.

## Contact

PIONeeR study - Aix-Marseille University / AP-HM, Marseille, France.
