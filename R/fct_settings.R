#--- fct_settings.R ----------------------------------------------------------
#--- User preferences, stored as a plain R list in the user home (no package).

SETTINGS_FILE <- file.path(path.expand("~"), ".troughsignal_settings.R")

#--- Task: factory defaults --------------------------------------------------
default_settings <- function() {
  list(
    rail_color   = "#1E2430",
    accent       = "#2563EB",
    impute       = TRUE,          #--- impute missing covariates by default
    horizons     = c(6, 12),      #--- PFS probabilities shown (months)
    curve_months = 36             #--- x-axis length of the predicted PFS curve
  )
}

#--- Task: read the saved settings (falling back to defaults) ---------------
settings_load <- function(file = SETTINGS_FILE) {
  d <- default_settings()
  if (!file.exists(file)) return(d)
  s <- try(dget(file), silent = TRUE)
  if (inherits(s, "try-error") || !is.list(s)) return(d)
  utils::modifyList(d, s)
}

#--- Task: write the settings to disk ---------------------------------------
settings_save <- function(s, file = SETTINGS_FILE) {
  ok <- try(dput(s, file = file), silent = TRUE)
  !inherits(ok, "try-error")
}

#--- Task: darken a hex colour (used for the rail gradient) -----------------
darken_hex <- function(hex, factor = 0.75) {
  hex <- gsub("^#", "", hex)
  if (!grepl("^[0-9A-Fa-f]{6}$", hex)) return("#171C26")
  rgb_ <- strtoi(substring(hex, c(1, 3, 5), c(2, 4, 6)), 16L)
  sprintf("#%02X%02X%02X", round(rgb_[1] * factor), round(rgb_[2] * factor),
          round(rgb_[3] * factor))
}
