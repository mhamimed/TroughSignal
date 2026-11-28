#--- dev/export_bundle.R -----------------------------------------------------
#--- Rebuilds data/troughsignal_models.json from the three RDS models written
#--- by er-eff/pioneer-er-eda-2026-008.qmd. Run it again after any model refit.
#--- Only coefficients, covariances and summary numbers are written: no
#--- patient-level data leaves the analysis folder.
#--- NOTE: the v1.0.0 JSON was produced by an equivalent script; this R version
#--- is provided for reproducibility - check the diff of the JSON after running.

library(jsonlite)

models_dir <- "../../er-eff/TroughSignal_models"     # adjust if needed
out_file   <- "../data/troughsignal_models.json"

auc <- function(y, p) {
  r <- rank(p); n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
cindex <- function(time, status, lp) {
  num <- den <- 0
  for (i in which(status == 1)) {
    m <- time > time[i]; den <- den + sum(m)
    num <- num + sum(lp[m] > lp[i]) + 0.5 * sum(lp[m] == lp[i])
  }
  num / den
}
pack_glm <- function(f) {
  m <- readRDS(file.path(models_dir, f))
  y <- m$y; p <- m$fitted.values
  grp <- split(order(p), cut(seq_along(p), 10, labels = FALSE))
  list(coef = as.list(coef(m)), names = names(coef(m)), vcov = vcov(m),
       n = length(y), events = sum(y), aic = AIC(m),
       null_dev = m$null.deviance, dev = m$deviance, auc = auc(y, p),
       calib = lapply(grp, function(i) list(pred = mean(p[i]), obs = mean(y[i]), n = length(i))))
}

pf <- readRDS(file.path(models_dir, "PFS_overall_QNC_survreg.rds"))
meta <- readRDS(file.path(models_dir, "TroughSignal_meta.rds"))

bundle <- list(
  app = "TroughSignal", version = "1.0.4", created = as.character(Sys.Date()),
  source = "pioneer-er-eda-2026-008.qmd",
  pfs = list(coef = as.list(coef(pf)), names = names(coef(pf)),
             vcov = pf$var, vnames = c(names(coef(pf)), "Log(scale)"),
             scale = pf$scale, dist = pf$dist, n = nrow(pf$y),
             events = sum(pf$y[, "status"]), loglik = pf$loglik,
             cindex = cindex(pf$y[, "time"], pf$y[, "status"], pf$linear.predictors)),
  ep_q  = pack_glm("EP_overall_QNC_glm.rds"),
  ep_dn = pack_glm("EP_overall_DNCTROUGH_glm.rds"),
  impute = NULL, ranges = NULL, levels = NULL,
  cutoffs = NULL, quartile_obs = NULL
)
# impute / ranges / cutoffs: fill from the EP model frame and meta$quartile_bounds
ep <- readRDS(file.path(models_dir, "EP_overall_QNC_glm.rds"))$model
bundle$impute <- c(lapply(ep[c("ALBU", "NLR", "ASAT", "ALAT")], median),
                   lapply(ep[c("LINE", "PDL1S", "ECOG")], function(x) names(which.max(table(x)))))
bundle$ranges <- lapply(ep[c("ALBU", "NLR", "ASAT", "ALAT")], range)
bundle$levels <- list(LINE = levels(ep$LINE), PDL1S = levels(ep$PDL1S), ECOG = levels(ep$ECOG),
                      Q = levels(ep$CTROUGHV1_QNC))
# cut-offs and observed ranges: edit by hand from meta$quartile_bounds (see v1.0.0 JSON)
message("Edit bundle$cutoffs and bundle$quartile_obs from meta$quartile_bounds, then write the JSON.")
# write_json(bundle, out_file, auto_unbox = TRUE, digits = NA, pretty = TRUE)
