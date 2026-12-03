# validate_spot_cache.R
# Purpose: Validate the multi-issuance spot forecast cache and screening results before publication.
# Source: Spot forecast cache RDS; no API calls or cache modifications.


# 1. Read Cache ----

args <- commandArgs(trailingOnly = TRUE)

if (length(args) != 1L) {
  stop("Usage: Rscript validate_spot_cache.R PATH_TO_CACHE.rds")
}

path <- args[[1]]

if (!file.exists(path)) {
  stop("Cache file does not exist: ", path)
}

x <- readRDS(path)


# 2. Validate Forecast and Screening Structure ----

## 2.1 Required Cache Components ----

required <- c(
  "forecast_df",
  "sfog_tables",
  "last_refresh"
)

if (!all(required %in% names(x))) {
  stop(
    "Missing cache components: ",
    paste(
      setdiff(required, names(x)),
      collapse = ", "
    )
  )
}

df <- x$forecast_df
tables <- x$sfog_tables

if (!is.data.frame(df) || !is.list(tables)) {
  stop("Invalid forecast_df or sfog_tables type")
}


## 2.2 Empty Cache Validation ----

# An empty forecast cache is valid if no screening tables are present
# and the cache refresh timestamp is valid.
if (nrow(df) == 0L) {
  if (length(tables) != 0L) {
    stop("Empty forecast cache contains screening tables")
  }
  
  if (
    length(x$last_refresh) != 1L ||
    is.na(x$last_refresh)
  ) {
    stop("Invalid last_refresh")
  }
  
  cat("PASS: structurally valid empty forecast cache\n")
  cat("Forecast versions: 0\n")
  cat("Screening tables: 0\n")
  cat("Last refresh:", as.character(x$last_refresh), "\n")
  
  quit(save = "no", status = 0)
}


## 2.3 Forecast Identity and Version Alignment ----

# Confirm that each forecast version has a corresponding screening
# table entry, including NULL entries for unsuccessful screening.
if (nrow(df) != length(tables)) {
  stop("Forecast rows and screening tables are misaligned")
}

needed <- c(
  "spot_id",
  "issuanceTime",
  "forecast_version_id"
)

if (!all(needed %in% names(df))) {
  stop(
    "Missing forecast columns: ",
    paste(
      setdiff(needed, names(df)),
      collapse = ", "
    )
  )
}

# Validate forecast identity values.
if (
  anyNA(df$spot_id) ||
  anyNA(df$issuanceTime) ||
  anyNA(df$forecast_version_id)
) {
  stop("Missing forecast identity values")
}

if (any(!nzchar(as.character(df$forecast_version_id)))) {
  stop("Blank forecast version IDs")
}

if (anyDuplicated(df$forecast_version_id)) {
  stop("Duplicate forecast version IDs")
}

if (!inherits(df$issuanceTime, "POSIXt")) {
  stop("issuanceTime is not a datetime")
}

# Confirm that version IDs match the spot ID and UTC issuance time.
expected_id <- paste0(
  as.character(df$spot_id),
  "|",
  format(
    df$issuanceTime,
    "%Y-%m-%dT%H:%M:%OS6Z",
    tz = "UTC"
  )
)

if (!identical(as.character(df$forecast_version_id), expected_id)) {
  stop("Forecast version IDs do not match spot ID and UTC issuance")
}


## 2.4 Screening Status and Diagnostics ----

# Validate required screening status and diagnostic columns.
screening_columns <- c(
  "screening_status",
  "screening_missing_vars"
)

if (!all(screening_columns %in% names(df))) {
  stop(
    "Missing screening columns: ",
    paste(
      setdiff(screening_columns, names(df)),
      collapse = ", "
    )
  )
}

# Define supported screening outcomes.
allowed_statuses <- c(
  "available",
  "no_hourly_data",
  "missing_variables",
  "incomplete_data",
  "no_overnight_data",
  "parse_error"
)

if (
  anyNA(df$screening_status) ||
  any(!df$screening_status %in% allowed_statuses)
) {
  stop("Missing or invalid screening status")
}

if (anyNA(df$screening_missing_vars)) {
  stop("Missing screening diagnostic values")
}


## 2.5 Screening Table Validation ----

# Successfully screened forecasts must contain a nonempty screening
# table. All other screening outcomes must contain a NULL entry.
valid_tables <- vapply(
  seq_len(nrow(df)),
  function(i) {
    z <- tables[[i]]
    status <- df$screening_status[i]
    
    if (status == "available") {
      is.data.frame(z) &&
        nrow(z) > 0L &&
        "DATETIME" %in% names(z)
    } else {
      is.null(z)
    }
  },
  logical(1)
)

if (!all(valid_tables)) {
  stop(
    "Screening tables inconsistent with forecast status: ",
    paste(
      df$forecast_version_id[!valid_tables],
      collapse = ", "
    )
  )
}


# 3. Validate Local Issuance Dates ----

## 3.1 Validation Date Override ----

# Optional historical date for reproducible validation tests.
validation_date_override <- Sys.getenv(
  "VALIDATION_DATE",
  unset = ""
)

if (nzchar(validation_date_override)) {
  validation_date <- as.Date(
    validation_date_override,
    format = "%Y-%m-%d"
  )
  
  if (is.na(validation_date)) {
    stop("Invalid VALIDATION_DATE; expected YYYY-MM-DD")
  }
}


## 3.2 Local Issuance Date Validation ----

if (!"issuance_tz" %in% names(df)) {
  stop("Missing issuance_tz column")
}

# Validate issuance dates using each forecast's local time zone.
valid_dates <- vapply(
  seq_len(nrow(df)),
  function(i) {
    tz <- as.character(df$issuance_tz[i])
    
    if (
      is.na(tz) ||
      !nzchar(tz) ||
      !tz %in% OlsonNames()
    ) {
      stop("Missing or invalid forecast issuance time zone")
    }
    
    local_issued <- as.Date(
      df$issuanceTime[i],
      tz = tz
    )
    
    local_today <- if (nzchar(validation_date_override)) {
      validation_date
    } else {
      lubridate::today(tzone = tz)
    }
    
    local_issued %in% c(local_today, local_today - 1L)
  },
  logical(1)
)

if (!all(valid_dates)) {
  stop("Forecast issuance outside today/yesterday in local time zone")
}

# Validate the cache refresh timestamp.
if (
  length(x$last_refresh) != 1L ||
  is.na(x$last_refresh)
) {
  stop("Invalid last_refresh")
}


# 4. Report Validation Result ----

cat("PASS: cache structure and issuance dates\n")
cat("Forecast versions:", nrow(df), "\n")
cat("Screening table entries:", length(tables), "\n")
cat("Distinct spot IDs:", length(unique(df$spot_id)), "\n")

# Summarize screening availability.
cat(
  "Successfully screened forecasts:",
  sum(df$screening_status == "available"),
  "\n"
)

cat(
  "Forecasts unable to be screened:",
  sum(df$screening_status != "available"),
  "\n"
)

cat("\nScreening status summary:\n")

print(
  table(
    factor(
      df$screening_status,
      levels = allowed_statuses
    )
  )
)

# Report cache refresh information.
cat("\nLast refresh:", as.character(x$last_refresh), "\n")

if (
  is.null(x$last_successful_fetch) ||
  is.na(x$last_successful_fetch)
) {
  warning(
    "No recorded successful API fetch; review before production publication"
  )
}