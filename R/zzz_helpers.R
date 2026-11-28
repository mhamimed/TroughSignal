#--- zzz_helpers.R -----------------------------------------------------------
#--- Tiny generic helpers used everywhere.

#--- Task: null-coalescing operator ------------------------------------------
`%||%` <- function(a, b) if (is.null(a) || (length(a) == 1 && is.na(a))) b else a

#--- Task: stop early with a friendly message in the UI ----------------------
notify <- function(msg, type = "message") {
  showNotification(msg, type = type, duration = 5)
}

#--- Task: is this a usable single number? ----------------------------------
is_num <- function(x) is.numeric(x) && length(x) == 1 && is.finite(x)

#--- Task: is this a usable non-empty string? --------------------------------
is_str <- function(x) is.character(x) && length(x) == 1 && !is.na(x) && nzchar(x)
