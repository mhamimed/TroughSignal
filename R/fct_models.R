#--- fct_models.R ------------------------------------------------------------
#--- Pure R (no shiny): load the model bundle, assign the exposure quartile,
#--- predict PFS (log-normal AFT) and early progression (logistic).
#--- The bundle (data/troughsignal_models.json) holds coefficients and
#--- covariance matrices only - no patient-level data.

QUART_LABELS <- c("1st Quartile", "2nd Quartile", "3rd Quartile", "4th Quartile")
QUART_SHORT  <- c("Q1", "Q2", "Q3", "Q4")
QUART_COLORS <- c("#B42318", "#F79009", "#5B8DEF", "#12805C")

#--- Covariates of the final models ------------------------------------------
#--- type : cat / num ; used : models that need the covariate
VAR_INFO <- list(
  LINE  = list(label = "Line of treatment",   unit = "",       type = "cat", used = c("PFS", "EP")),
  PDL1S = list(label = "PD-L1 (tumour cells)", unit = "",      type = "cat", used = c("PFS", "EP")),
  ALBU  = list(label = "Albumin",             unit = "g/L",    type = "num", used = c("PFS", "EP")),
  ECOG  = list(label = "ECOG performance status", unit = "",   type = "cat", used = "EP"),
  NLR   = list(label = "Neutrophil-to-lymphocyte ratio", unit = "ratio", type = "num", used = "EP"),
  ASAT  = list(label = "ASAT",                unit = "IU/L",   type = "num", used = "EP"),
  ALAT  = list(label = "ALAT",                unit = "IU/L",   type = "num", used = "EP")
)
#--- Hard limits: values outside these are treated as data-entry errors and no prediction is made.
#--- (Values inside the limits but outside the PIONeeR range are capped to the PIONeeR range, see resolve_inputs.)
HARD_LIMITS <- list(
  CONC = c(0, 500),      #--- mg/L, Ctrough,C1 (must be > 0)
  ALBU = c(10, 60),      #--- g/L
  NLR  = c(0.1, 100),    #--- ratio
  ASAT = c(1, 1000),     #--- IU/L
  ALAT = c(1, 1000)      #--- IU/L
)

#--- External validation (AP-HM pembrolizumab cohort, n = 87; see the Supplementary Material)
EXT_VAL <- list(
  n = 87, c_index = 0.65, c_lo = 0.56, c_hi = 0.72, c_dev = 0.70,
  slope = "0.77 (0.37-1.16)",
  ep_n = 86, ep_events = 11, ep_auc = 0.63, ep_lo = 0.41, ep_hi = 0.84, ep_auc_dev = 0.83,
  ep_slope = "0.43 (-0.03-0.89)", ep_pred = "16.7%", ep_obs = "12.8%"
)

PFS_VARS <- names(Filter(function(v) "PFS" %in% v$used, VAR_INFO))
EP_VARS  <- names(Filter(function(v) "EP"  %in% v$used, VAR_INFO))

#--- Task: read and prepare the bundle ---------------------------------------
load_bundle <- function(path = file.path("data", "troughsignal_models.json")) {
  b <- jsonlite::fromJSON(path, simplifyVector = TRUE, simplifyMatrix = TRUE)
  for (m in c("pfs", "ep_q", "ep_dn")) {
    b[[m]]$coef <- unlist(b[[m]]$coef)
    nm <- if (m == "pfs") b[[m]]$vnames else b[[m]]$names
    V  <- as.matrix(b[[m]]$vcov)
    dimnames(V) <- list(nm, nm)
    b[[m]]$vcov <- V
  }
  b
}

#--- Task: exposure quartile (1..4) from molecule + Ctrough,C1 (mg/L) --------
#--- Intervals are left-closed: [cut_k, cut_k+1).
assign_quartile <- function(drug, conc, cutoffs) {
  cu <- cutoffs[[drug]]
  findInterval(conc, cu) + 1L
}

#--- Task: observed range of a quartile for a molecule ------------------------
quartile_range <- function(b, drug, q) {
  o <- b$quartile_obs[[drug]]
  c(o$min[q], o$max[q])
}

#--- Task: resolve covariates (entered / imputed / missing) -------------------
#--- raw   : named list, "" or NA = not provided
#--- impute: TRUE -> fill with study median (numeric) or mode (categorical)
resolve_inputs <- function(raw, impute, b) {
  vals <- list(); rows <- list(); entered <- list()
  for (v in names(VAR_INFO)) {
    info <- VAR_INFO[[v]]
    x    <- raw[[v]]
    given <- if (info$type == "num") is_num(x) else is_str(x)
    if (given) {
      vals[[v]] <- x; src <- "Entered"
      r <- b$ranges[[v]]
      #--- outside the PIONeeR range: use the nearest limit of the range (no extrapolation)
      if (info$type == "num" && !is.null(r) && (x < r[1] || x > r[2])) {
        vals[[v]] <- min(max(x, r[1]), r[2]); entered[[v]] <- x
        src <- "Entered, capped to PIONeeR range"
      }
    } else if (isTRUE(impute)) {
      vals[[v]] <- b$impute[[v]]; src <- "Imputed (study median)"
      if (info$type == "cat") src <- "Imputed (study mode)"
    } else {
      vals[[v]] <- NULL; src <- "Missing"
    }
    shown <- if (is.null(vals[[v]])) "-" else
      if (info$type == "num") {
        if (!is.null(entered[[v]])) sprintf("%s (entered %s)", format(signif(vals[[v]], 4)), format(signif(entered[[v]], 4)))
        else format(signif(vals[[v]], 4))
      } else as.character(vals[[v]])
    rows[[v]] <- data.frame(
      Covariate = info$label, Value = shown,
      Unit = info$unit, Source = src, stringsAsFactors = FALSE)
  }
  list(values = vals, table = do.call(rbind, rows), capped = entered,
       missing_pfs = setdiff(PFS_VARS, names(vals)),
       missing_ep  = setdiff(EP_VARS,  names(vals)))
}

#--- Task: check the typed values; returns a character vector of problems (empty = fine)
#--- raw : named list of covariates as typed ; conc : Ctrough,C1 as typed
input_errors <- function(raw, conc) {
  out <- character()
  if (is_num(conc) && (conc <= HARD_LIMITS$CONC[1] || conc > HARD_LIMITS$CONC[2]))
    out <- c(out, sprintf("Ctrough,C1 must be above 0 and at most %g mg/L (you typed %s).", HARD_LIMITS$CONC[2], format(signif(conc, 4))))
  for (v in c("ALBU", "NLR", "ASAT", "ALAT")) {
    x <- raw[[v]]; lim <- HARD_LIMITS[[v]]
    if (is_num(x) && (x < lim[1] || x > lim[2]))
      out <- c(out, sprintf("%s must be between %g and %g %s (you typed %s). Please check the value.",
                            VAR_INFO[[v]]$label, lim[1], lim[2], VAR_INFO[[v]]$unit, format(signif(x, 4))))
  }
  out
}

#--- Task: design vector in the order of the model coefficients -------------
design_vector <- function(nm, inp, q) {
  x <- stats::setNames(numeric(length(nm)), nm)
  set <- function(k, v) if (k %in% nm) x[[k]] <<- v
  set("(Intercept)", 1)
  set("LINE2nd line or higher", as.numeric(identical(inp$LINE, "2nd line or higher")))
  set("PDL1S<1%",               as.numeric(identical(inp$PDL1S, "<1%")))
  set("ALBU", inp$ALBU); set("NLR", inp$NLR)
  set("ECOG1", as.numeric(identical(inp$ECOG, "1")))
  set("ASAT", inp$ASAT); set("ALAT", inp$ALAT)
  for (k in 1:3) set(paste0("CTROUGHV1_QNC", QUART_LABELS[k]), as.numeric(q == k))
  x
}

#--- Task: draws from the multivariate normal of the estimates -----------------
sim_theta <- function(est, V, n = 1000, seed = 28121990) {
  set.seed(seed)
  L <- tryCatch(chol(V), error = function(e) chol(V + diag(1e-8, nrow(V))))
  Z <- matrix(stats::rnorm(n * length(est)), nrow = n)
  sweep(Z %*% L, 2, est, "+")
}

#--- Task: PFS bootstrap-free draws shared by the four quartiles ----------------
pfs_draws <- function(b, n = 1000) {
  m <- b$pfs
  est <- c(m$coef, "Log(scale)" = log(m$scale))
  sim_theta(est, m$vcov[names(est), names(est)], n)
}

#--- Task: predicted PFS for ONE covariate set and ONE quartile --------------
#--- Log-normal AFT:  log(T) = mu + sigma * eps ,  S(t) = 1 - Phi((log t - mu)/sigma)
#--- 95% bands: 2.5-97.5% of S(t) over the parameter draws.
pfs_predict <- function(b, inp, q, th, times, tgrid) {
  m  <- b$pfs; nm <- names(m$coef)
  x  <- design_vector(nm, inp, q)
  mu <- sum(x * m$coef); sg <- m$scale
  S  <- function(t, mu, sg) 1 - stats::pnorm((log(t) - mu) / sg)

  mus <- drop(th[, seq_along(nm), drop = FALSE] %*% x)
  sgs <- exp(th[, ncol(th)])
  band <- function(t) {
    M <- 1 - stats::pnorm((matrix(log(t), nrow(th), length(t), byrow = TRUE) - mus) / sgs)
    rbind(lo = apply(M, 2, stats::quantile, 0.025),
          hi = apply(M, 2, stats::quantile, 0.975))
  }
  bt <- band(times); bg <- band(tgrid)
  list(
    q = q, mu = mu, sigma = sg,
    median    = exp(mu),
    median_ci = stats::quantile(exp(mus), c(0.025, 0.975)),
    at_times  = data.frame(month = times, est = S(times, mu, sg),
                           lo = bt["lo", ], hi = bt["hi", ]),
    curve     = data.frame(t = tgrid, S = S(tgrid, mu, sg),
                           lo = bg["lo", ], hi = bg["hi", ], q = q)
  )
}

#--- Task: predicted early-progression probability (logistic) ----------------
ep_predict <- function(b, inp, q, model = "ep_q") {
  m  <- b[[model]]; nm <- names(m$coef)
  x  <- design_vector(nm, inp, q)
  V  <- m$vcov[nm, nm]
  eta <- sum(x * m$coef)
  se  <- sqrt(drop(t(x) %*% V %*% x))
  data.frame(q = q, p = stats::plogis(eta),
             lo = stats::plogis(eta - 1.96 * se),
             hi = stats::plogis(eta + 1.96 * se))
}

#--- Task: coefficient table for the Model page ------------------------------
TERM_LABELS <- c(
  "(Intercept)"               = "Intercept",
  "LINE2nd line or higher"    = "Line: 2nd or higher vs 1st",
  "PDL1S<1%"                  = "PD-L1 <1% vs \u22651%",
  "CTROUGHV1_QNC3rd Quartile" = "Ctrough,C1 Q3 vs Q4",
  "CTROUGHV1_QNC2nd Quartile" = "Ctrough,C1 Q2 vs Q4",
  "CTROUGHV1_QNC1st Quartile" = "Ctrough,C1 Q1 vs Q4",
  "ALBU"                      = "Albumin (per g/L)",
  "NLR"                       = "NLR (per unit)",
  "ECOG1"                     = "ECOG 1 vs 0",
  "ASAT"                      = "ASAT (per IU/L)",
  "ALAT"                      = "ALAT (per IU/L)",
  "Log(scale)"                = "Log(scale)"
)

coef_table <- function(m, effect_name, with_scale = FALSE) {
  est <- m$coef
  V   <- m$vcov
  nm  <- names(est)
  se  <- sqrt(diag(V))[nm]
  z   <- est / se
  p   <- 2 * stats::pnorm(-abs(z))
  fmtp <- function(p) ifelse(p < 0.001, "<0.001", formatC(p, format = "f", digits = 3))
  out <- data.frame(
    Term   = unname(TERM_LABELS[nm]),
    Coef   = formatC(est, format = "f", digits = 3),
    SE     = formatC(se,  format = "f", digits = 3),
    Effect = ifelse(nm == "(Intercept)", "-", formatC(exp(est), format = "f", digits = 2)),
    CI95   = ifelse(nm == "(Intercept)", "-",
                    sprintf("%.2f - %.2f", exp(est - 1.96 * se), exp(est + 1.96 * se))),
    p      = fmtp(p), stringsAsFactors = FALSE)
  if (with_scale) {
    ls <- log(m$scale); sel <- sqrt(V["Log(scale)", "Log(scale)"])
    out <- rbind(out, data.frame(Term = "Log(scale)", Coef = formatC(ls, format = "f", digits = 3),
                                 SE = formatC(sel, format = "f", digits = 3),
                                 Effect = "-", CI95 = "-", p = "-", stringsAsFactors = FALSE))
  }
  names(out)[4:5] <- c(effect_name, "95% CI")
  out
}

#--- Task: month formatting ----------------------------------------------------
fmt_months <- function(x, digits = 1) {
  ifelse(x > 120, ">120", formatC(x, format = "f", digits = digits))
}
fmt_pct <- function(x, digits = 0) paste0(formatC(100 * x, format = "f", digits = digits), "%")
