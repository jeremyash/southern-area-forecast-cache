# build_spot_superfog_cache.R
# Purpose: Accumulate distinct NWS FWS issuance versions for today and yesterday.
# Source: NWS FWS/STQ APIs and the previously published cache-data RDS.

# 1. Libraries ----

library(tidyverse)
library(lubridate)
library(lutz)
library(httr2)
library(jsonlite)
library(sf)

# 2. Initialization ----

## 2.1 Logging ----

Sys.setenv(TZ = "America/New_York")

log_msg <- function(...) {
  cat(
    format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
    " - ",
    paste(..., collapse = " "),
    "\n"
  )
}

# Track individual NWS product retrieval failures.
api_failures <- character()

record_api_failure <- function(product_type, url, message) {
  api_failures <<- c(
    api_failures,
    paste(product_type, url, message, sep = " | ")
  )
}

log_msg("Starting cache update")

## 2.2 GitHub Actions Run Mode ----

force_run <- identical(Sys.getenv("FORCE_RUN"), "true")

if (force_run) {
  log_msg("FORCE_RUN detected.")
} else {
  log_msg("Scheduled run detected.")
}

## 2.3 Working Directory ----

dir.create("cache", showWarnings = FALSE, recursive = TRUE)

log_msg(paste("Working directory:", getwd()))

## 2.4 Static Data and API Endpoints ----

wfo <- read_csv("./data/r8_wfo.csv", show_col_types = FALSE)

r8_forests <- readRDS("./data/r8_forests_simplified.rds")

r8 <- st_read("./data/region_8", quiet = TRUE) |>
  st_transform(4326)

r8_forests$forest_id <- seq_len(nrow(r8_forests))

fws_nws_base_url <- "https://api.weather.gov/products/types/FWS"
stq_nws_base_url <- "https://api.weather.gov/products/types/STQ"

## 2.5 Cache Paths ----

out_dir <- Sys.getenv("CACHE_OUT_DIR", unset = "cache")

dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

cache_path <- file.path(out_dir, "spot_superfog_cache.rds")

# 3. Forecast Retrieval and Parsing Helpers ----

## 3.1 Empty Cache ----

empty_cache <- function() {
  list(
    forecast_df = tibble(),
    sfog_tables = list(),
    last_refresh = Sys.time()
  )
}

## 3.2 NWS Product Retrieval ----

spot_df_fun <- function(SPOT_URL) {
  tryCatch({
    spot_api_ls <- request(SPOT_URL) %>%
      req_perform() %>%
      resp_body_json()
    
    if (is.null(spot_api_ls$productText) || length(spot_api_ls$productText) == 0) {
      log_msg("FWS missing productText:", SPOT_URL)
      return(tibble())
    }
    
    out <- as.data.frame(spot_api_ls[2:9]) %>%
      mutate(
        spot_id = str_extract(productText, "(?<=\\.TAG\\s)[0-9.]+"),
        usda = str_detect(productText, regex("\\busda\\.gov\\b|\\busfs\\b", ignore_case = TRUE)),
        issuanceTime = ymd_hms(issuanceTime, tz = "UTC"),
        date_issued = as.Date(issuanceTime, tz = "America/New_York")
      ) %>%
      filter(usda == TRUE)
    
    if (nrow(out) == 0) {
      log_msg("FWS parsed but no USDA records:", SPOT_URL)
    }
    
    out
  }, error = function(e) {
    log_msg("FWS parse failed:", SPOT_URL, "::", e$message)
    record_api_failure("FWS", SPOT_URL, e$message)
    tibble()
  })
}

stq_df_fun <- function(STQ_URL) {
  tryCatch({
    stq_api_ls <- request(STQ_URL) %>%
      req_perform() %>%
      resp_body_json()
    
    if (is.null(stq_api_ls$productText) || length(stq_api_ls$productText) == 0) {
      log_msg("STQ missing productText:", STQ_URL)
      return(tibble())
    }
    
    out <- as.data.frame(stq_api_ls[2:9]) %>%
      mutate(
        spot_id = str_match(productText, "OFILE:\\s*([0-9.]+)")[, 2],
        project_name = str_match(productText, "PROJECT NAME:\\s*([^\\n]+)")[, 2],
        project_type = str_match(productText, "PROJECT TYPE:\\s*([^\\n]+)")[, 2],
        lat = as.numeric(str_match(productText, "DLAT:\\s*(-?[0-9.]+)")[, 2]),
        lon = -abs(as.numeric(str_match(productText, "DLON:\\s*(-?[0-9.]+)")[, 2])),
        date = str_match(productText, "DATE:\\s*(\\d{2}/\\d{2}/\\d{2})")[, 2],
        time = str_match(productText, "TIME:\\s*(\\d{4})")[, 2]
      ) %>%
      filter(!is.na(spot_id))
    
    if (nrow(out) == 0) {
      log_msg("STQ parsed but no valid OFILE spot_id:", STQ_URL)
    }
    
    out
  }, error = function(e) {
    log_msg("STQ parse failed:", STQ_URL, "::", e$message)
    record_api_failure("STQ", STQ_URL, e$message)
    tibble()
  })
}

## 3.3 Time Conversion ----

convert_to_24hr <- function(time_str) {
  if (length(time_str) != 1 || is.na(time_str)) return(NA_character_)
  
  x <- toupper(trimws(as.character(time_str)))
  if (!nzchar(x)) return(NA_character_)
  
  x <- gsub("^MID(NGT|NIGHT)?$", "12AM", x)
  x <- gsub("^NOON$", "12PM", x)
  x <- gsub("^([0-9]{1,2})\\s*A(M)?$", "\\1AM", x)
  x <- gsub("^([0-9]{1,2})\\s*P(M)?$", "\\1PM", x)
  x <- gsub("^([0-9]{1,2})A$", "\\1AM", x)
  x <- gsub("^([0-9]{1,2})P$", "\\1PM", x)
  
  if (!grepl("^[0-9]{1,2}(AM|PM)$", x)) return(NA_character_)
  
  hour <- as.integer(sub("^([0-9]{1,2})(AM|PM)$", "\\1", x))
  period <- sub("^([0-9]{1,2})(AM|PM)$", "\\2", x)
  
  if (is.na(hour) || hour < 1 || hour > 12) return(NA_character_)
  
  if (period == "AM") {
    if (hour == 12) "00" else sprintf("%02d", hour)
  } else {
    if (hour == 12) sprintf("%02d", hour) else sprintf("%02d", hour + 12)
  }
}
## 3.4 Forecast Start Date ----

# Extract the date in the FWS ignition-time statement.
# Choose the nearest calendar year to the forecast issuance date,
# including forecasts that cross December/January.
# Return NA if the statement is missing or cannot be parsed.
extract_fws_base_date <- function(product_text, issuance_time) {
  if (length(product_text) != 1 || is.na(product_text) ||
      length(issuance_time) != 1 || is.na(issuance_time)) {
    return(as.Date(NA))
  }
  
  ignition_line <- stringr::str_extract(
    product_text,
    stringr::regex(
      "Forecast is based on ignition time[^\\n]*",
      ignore_case = TRUE
    )
  )
  
  if (is.na(ignition_line)) return(as.Date(NA))
  
  date_text <- stringr::str_match(
    ignition_line,
    stringr::regex(
      "on\\s+([A-Za-z]+\\s+\\d{1,2})",
      ignore_case = TRUE
    )
  )[, 2]
  
  if (is.na(date_text)) return(as.Date(NA))
  
  issuance_date <- as.Date(issuance_time, tz = "UTC")
  issuance_year <- as.integer(format(issuance_date, "%Y"))
  candidate_years <- issuance_year + c(-1, 0, 1)
  candidate_dates <- as.Date(
    paste(date_text, candidate_years),
    format = "%B %d %Y"
  )
  
  if (all(is.na(candidate_dates))) return(as.Date(NA))
  
  differences <- abs(as.numeric(candidate_dates - issuance_date))
  differences[is.na(differences)] <- Inf
  candidate_dates[which.min(differences)]
}

# 4. Superfog Screening ----

parse_spot_forecasts <- function(df) {
  if (nrow(df) == 0) return(list())
  
  # Return screening results and diagnostic information together.
  screening_result <- function(status,
                               table = NULL,
                               missing_vars = character()) {
    list(
      status = status,
      table = table,
      missing_vars = missing_vars
    )
  }
  
  map(seq_len(nrow(df)), function(i) {
    tryCatch({
      ## 4.1 Foecast Table Detection ----
      
      spot_txt <- df$productText[i]
      spot_info <- df[i, ]
      
      spot_chunks <- strsplit(spot_txt, "\n\n")[[1]]
      time_chunks <- spot_chunks[grepl("(^TIME\\s|\\nTIME\\s)", spot_chunks)]
      
      if (length(time_chunks) == 0) {
        return(screening_result("no_hourly_data"))
      }
      
      ## 4.2 Forecast Table Parsing ----
      
      parse_time_chunk <- function(chunk) {
        lines <- strsplit(chunk, "\n")[[1]]
        lines <- lines[nzchar(trimws(lines))]
        lines_trim <- trimws(lines)
        
        time_line <- lines_trim[grepl("^TIME", lines_trim)]
        if (length(time_line) == 0) return(NULL)
        time_line <- time_line[1]
        
        time_line_norm <- toupper(time_line)
        time_line_norm <- gsub("\\(.*?\\)", " ", time_line_norm)
        time_line_norm <- gsub("MIDNGT", "12AM", time_line_norm, ignore.case = TRUE)
        time_line_norm <- gsub("\\bMID\\b", "12AM", time_line_norm, ignore.case = TRUE)
        time_line_norm <- gsub("\\bNOON\\b", "12PM", time_line_norm, ignore.case = TRUE)
        time_line_norm <- gsub("([0-9]{1,2})\\s+(AM|PM)\\b", "\\1\\2", time_line_norm, ignore.case = TRUE)
        time_line_norm <- gsub("\\b([0-9]{1,2})A\\b", "\\1AM", time_line_norm, ignore.case = TRUE)
        time_line_norm <- gsub("\\b([0-9]{1,2})P\\b", "\\1PM", time_line_norm, ignore.case = TRUE)
        
        time_vals <- stringr::str_extract_all(
          time_line_norm,
          "\\b\\d{1,2}(AM|PM)\\b"
        )[[1]]
        
        if (length(time_vals) == 0) return(NULL)
        
        out <- tibble(TIME = time_vals)
        
        strip_label <- function(x, type) {
          switch(
            type,
            SKY = {
              x <- sub("^Sky\\s*\\(\\s*%\\s*\\)\\.*\\s*", "", x, ignore.case = TRUE)
              x <- sub("^Sky cover\\.*\\s*", "", x, ignore.case = TRUE)
              x
            },
            TEMP = sub("^Temp\\.*\\s*", "", x, ignore.case = TRUE),
            RH = sub("^RH\\.*\\s*", "", x, ignore.case = TRUE),
            WIND = {
              x <- sub("^Surface\\s*(wnd|wind)\\s*spd\\.*\\s*", "", x, ignore.case = TRUE)
              x <- sub("^20\\s*ft\\s*wind\\s*spd\\.*\\s*", "", x, ignore.case = TRUE)
              x <- sub("^20\\s*ft\\s*wind\\s*mph\\.*\\s*", "", x, ignore.case = TRUE)
              x <- sub("^20\\s*ft\\s*wind\\.*\\s*", "", x, ignore.case = TRUE)
              x
            },
            x
          )
        }
        
        split_cells <- function(x, n_expected = NULL, allow_single_space_fallback = FALSE) {
          x <- gsub("\\s+$", "", x)
          x <- trimws(x)
          
          if (!nzchar(x)) return(character(0))
          
          vals <- unlist(strsplit(x, "\\s{2,}"))
          vals <- trimws(vals)
          vals <- vals[nzchar(vals)]
          
          if (allow_single_space_fallback &&
              !is.null(n_expected) &&
              length(vals) != n_expected) {
            vals2 <- unlist(strsplit(x, "\\s+"))
            vals2 <- trimws(vals2)
            vals2 <- vals2[nzchar(vals2)]
            
            if (length(vals2) == n_expected) {
              vals <- vals2
            }
          }
          
          vals
        }
        
        split_sky_cells <- function(x, n_expected) {
          x <- trimws(x)
          if (!nzchar(x)) return(rep(NA_character_, n_expected))
          
          if (grepl("[A-Za-z]", x)) {
            vals <- unlist(strsplit(x, "\\s+"))
            vals <- trimws(vals)
            vals <- vals[nzchar(vals)]
          } else {
            vals <- unlist(strsplit(x, "\\s{2,}"))
            vals <- trimws(vals)
            vals <- vals[nzchar(vals)]
            
            if (length(vals) != n_expected) {
              vals2 <- unlist(strsplit(x, "\\s+"))
              vals2 <- trimws(vals2)
              vals2 <- vals2[nzchar(vals2)]
              if (length(vals2) == n_expected) vals <- vals2
            }
          }
          
          if (length(vals) < n_expected) vals <- c(vals, rep(NA_character_, n_expected - length(vals)))
          if (length(vals) > n_expected) vals <- vals[seq_len(n_expected)]
          vals
        }
        
        pad_vals <- function(vals, n) {
          vals <- as.character(vals)
          if (length(vals) < n) vals <- c(vals, rep(NA_character_, n - length(vals)))
          if (length(vals) > n) vals <- vals[seq_len(n)]
          vals
        }
        
        sky_line <- lines_trim[
          grepl("^Sky\\s*\\(\\s*%\\s*\\)", lines_trim, ignore.case = TRUE) |
            grepl("^Sky cover", lines_trim, ignore.case = TRUE)
        ]
        if (length(sky_line) > 0) {
          sky_raw <- strip_label(sky_line[1], "SKY")
          out$SKY <- split_sky_cells(sky_raw, length(time_vals))
        }
        
        temp_line <- lines_trim[grepl("^Temp", lines_trim, ignore.case = TRUE)]
        if (length(temp_line) > 0) {
          temp_raw <- strip_label(temp_line[1], "TEMP")
          temp_vals <- split_cells(
            temp_raw,
            n_expected = length(time_vals),
            allow_single_space_fallback = FALSE
          )
          out$TEMP <- pad_vals(temp_vals, length(time_vals))
        }
        
        rh_line <- lines_trim[grepl("^RH", lines_trim, ignore.case = TRUE)]
        if (length(rh_line) > 0) {
          rh_raw <- strip_label(rh_line[1], "RH")
          rh_vals <- unlist(strsplit(trimws(rh_raw), "\\s+"))
          rh_vals <- trimws(rh_vals)
          rh_vals <- rh_vals[nzchar(rh_vals)]
          out$RH <- pad_vals(rh_vals, length(time_vals))
        }
        
        wind_line <- lines_trim[
          grepl("^Surface\\s*(wnd|wind)\\s*spd", lines_trim, ignore.case = TRUE) |
            grepl("^20\\s*ft\\s*wind\\s*spd", lines_trim, ignore.case = TRUE) |
            grepl("^20\\s*ft\\s*wind\\s*mph", lines_trim, ignore.case = TRUE) |
            (grepl("^20\\s*ft\\s*wind", lines_trim, ignore.case = TRUE) &
               !grepl("^20\\s*ft\\s*wind\\s*(dir|gust)", lines_trim, ignore.case = TRUE))
        ]
        
        if (length(wind_line) > 0) {
          wind_raw <- strip_label(wind_line[1], "WIND")
          wind_cells <- split_cells(
            wind_raw,
            n_expected = length(time_vals),
            allow_single_space_fallback = FALSE
          )
          wind_cells <- pad_vals(wind_cells, length(time_vals))
          wind_vals <- stringr::str_extract(wind_cells, "\\d+")
          out$WIND <- wind_vals
        }
        
        out
      }
      
      ## 4.3 Combine Forecast Tables ----
      
      chunk_dfs <- purrr::map(time_chunks, parse_time_chunk)
      
      # Do not silently discard unparseable hourly tables.
      if (any(purrr::map_lgl(chunk_dfs, is.null))) {
        return(screening_result("parse_error"))
      }
      
      t_all_times_df <- dplyr::bind_rows(chunk_dfs)
      
      if (nrow(t_all_times_df) == 0) {
        return(screening_result("parse_error"))
      }
      
      # Identify required weather variables absent from the forecast.
      required_vars <- c("SKY", "TEMP", "RH", "WIND")
      
      missing_vars <- setdiff(
        required_vars,
        names(t_all_times_df)
      )
      
      if (length(missing_vars) > 0) {
        return(
          screening_result(
            status = "missing_variables",
            missing_vars = missing_vars
          )
        )
      }
      
      # Convert forecast times to 24-hour format.
      t_all_times_df <- t_all_times_df %>%
        mutate(
          TIME = as.character(TIME),
          TIME_24 = vapply(TIME, convert_to_24hr, character(1)),
          hour_num = suppressWarnings(as.integer(TIME_24))
        ) %>%
        filter(!is.na(TIME_24))
      
      if (nrow(t_all_times_df) == 0) {
        return(screening_result("parse_error"))
      }
      
      ## 4.4 Forecast Dates and Overnight Window ----
      
      # Use the FWS forecast start date, not the possibly older STQ request date.
      # Fall back to STQ date, then local FWS issuance date if needed.
      base_date <- extract_fws_base_date(
        product_text = spot_info$productText,
        issuance_time = spot_info$issuanceTime_utc
      )
      
      if (is.na(base_date)) {
        base_date <- as.Date(spot_info$date, format = "%m/%d/%y")
      }
      
      if (is.na(base_date)) {
        base_date <- as.Date(spot_info$issuanceTime_utc, tz = spot_info$tz)
      }
      
      if (is.na(base_date)) {
        log_msg("parse_spot_forecasts row", i, ": base_date is NA")
        return(screening_result("parse_error"))
      }
      
      forecast_dates <- rep(base_date, nrow(t_all_times_df))
      if (nrow(t_all_times_df) > 1) {
        for (j in 2:nrow(t_all_times_df)) {
          forecast_dates[j] <- forecast_dates[j - 1]
          if (t_all_times_df$hour_num[j] < t_all_times_df$hour_num[j - 1]) {
            forecast_dates[j] <- forecast_dates[j] + 1
          }
        }
      }
      
      filter_start <- as.POSIXct(
        paste(base_date, "18:00:00"),
        tz = spot_info$tz
      )
      
      filter_end <- as.POSIXct(
        paste(base_date + 1, "08:00:00"),
        tz = spot_info$tz
      )
      
      time_all_times_df <- t_all_times_df %>%
        mutate(
          TEMP = suppressWarnings(as.numeric(TEMP)),
          RH = suppressWarnings(as.numeric(RH)),
          WIND = suppressWarnings(as.numeric(WIND)),
          SKY_RAW = trimws(as.character(SKY)),
          SKY_NUM = suppressWarnings(as.numeric(SKY_RAW)),
          forecast_date = forecast_dates,
          DATETIME = as.POSIXct(
            paste(forecast_date, paste0(TIME_24, ":00:00")),
            tz = spot_info$tz
          )
        ) %>%
        filter(DATETIME >= filter_start, DATETIME <= filter_end) %>%
        arrange(DATETIME) %>%
        select(DATETIME, TEMP, RH, WIND, SKY = SKY_RAW, SKY_NUM)
      
      rownames(time_all_times_df) <- NULL
      
      # Confirm that forecast data exist within the overnight screening window.
      if (nrow(time_all_times_df) == 0) {
        return(screening_result("no_overnight_data"))
      }
      
      # Identify missing or unusable overnight weather values.
      incomplete_vars <- required_vars[
        vapply(
          required_vars,
          function(var) {
            values <- time_all_times_df[[var]]
            
            any(
              is.na(values) |
                trimws(as.character(values)) == ""
            )
          },
          logical(1)
        )
      ]
      
      if (length(incomplete_vars) > 0) {
        return(
          screening_result(
            status = "incomplete_data",
            missing_vars = incomplete_vars
          )
        )
      }
      
      # Recognize supported categorical sky cover values.
      valid_sky_categories <- c(
        "mcr", "clr", "clear", "mclear",
        "pc", "pcldy", "pcloudy",
        "mc", "mcldy", "mcloudy",
        "cdy", "cldy", "cloudy", "ovc", "overcast"
      )
      
      # Identify unrecognized nonnumeric sky cover values.
      invalid_sky <- is.na(time_all_times_df$SKY_NUM) &
        !tolower(trimws(time_all_times_df$SKY)) %in%
        valid_sky_categories
      
      if (any(invalid_sky)) {
        log_msg(
          "Unrecognized sky cover for spot",
          spot_info$spot_id,
          ":",
          paste(
            unique(time_all_times_df$SKY[invalid_sky]),
            collapse = ", "
          )
        )
        
        return(
          screening_result(
            status = "parse_error",
            missing_vars = "SKY"
          )
        )
      }
      
      ## 4.5 Screening Criteria ----
      
      sfog_df <- time_all_times_df %>%
        mutate(
          sky_screen = case_when(
            !is.na(SKY_NUM) & SKY_NUM <= 40 ~ "critical",
            !is.na(SKY_NUM) & SKY_NUM > 60 ~ "minimal",
            !is.na(SKY_NUM) ~ "watch_out",
            tolower(trimws(SKY)) %in% c("mcr", "clr", "clear", "mclear") ~ "critical",
            tolower(trimws(SKY)) %in% c("pc", "pcldy", "pcloudy") ~ "watch_out",
            TRUE ~ "minimal"
          ),
          temp_screen = ifelse(TEMP <= 55, "critical", ifelse(TEMP > 70, "minimal", "watch_out")),
          rh_screen = ifelse(RH >= 90, "critical", ifelse(RH < 70, "minimal", "watch_out")),
          wind_screen = ifelse(WIND <= 4, "critical", ifelse(WIND > 7, "minimal", "watch_out"))
        ) %>%
        select(DATETIME, TEMP, RH, WIND, SKY, sky_screen, temp_screen, rh_screen, wind_screen)
      
      screening_result(
        status = "available",
        table = sfog_df
      )
      
    }, error = function(e) {
      log_msg("parse_spot_forecasts failed for row", i, ":", e$message)
      
      screening_result("parse_error")
    })
  })
}

# 5. Persistent Cache Helpers ----

## 5.1 Forecast Version Identity ----

version_key <- function(df) {
  paste0(as.character(df$spot_id), "|",
         format(as.POSIXct(df$issuanceTime, tz = "UTC"),
                "%Y-%m-%dT%H:%M:%OS6Z", tz = "UTC"))
}

## 5.2 Read Previous Cache ----

read_previous_cache <- function(path) {
  if (!file.exists(path)) return(empty_cache())
  tryCatch(readRDS(path), error = function(e) {
    log_msg("Could not read previous cache:", e$message)
    stop("Refusing to overwrite unreadable previous cache")
  })
}

## 5.3 Merge and Retain Forecast Versions ----

# Keep rows and screening tables paired by index while combining old/new data.
# The same issuance in a fresh pull replaces the saved copy.
merge_forecast_caches <- function(previous, incoming, today_val,
                                  fetched_successfully = FALSE) {
  entries <- list()
  previous_success <- previous$last_successful_fetch
  if (is.null(previous_success)) previous_success <- as.POSIXct(NA)
  
  add_entries <- function(obj) {
    df <- obj$forecast_df
    tables <- obj$sfog_tables
    if (is.null(df) || nrow(df) == 0) return(invisible(NULL))
    if (is.null(tables) || length(tables) != nrow(df)) {
      stop("Forecast/screening table alignment failed; cache not saved")
    }
    
    # Maintain compatibility with previously published caches.
    if (!"screening_status" %in% names(df)) {
      df$screening_status <- purrr::map_chr(
        tables,
        function(x) {
          if (!is.null(x) && nrow(x) > 0) {
            "available"
          } else {
            "parse_error"
          }
        }
      )
    }
    
    if (!"screening_missing_vars" %in% names(df)) {
      df$screening_missing_vars <- rep("", nrow(df))
    }
    needed <- c("spot_id", "issuanceTime")
    if (!all(needed %in% names(df))) stop("Missing cache identity columns")
    # Retain forecasts issued today or yesterday in their local time zone.
    valid <- vapply(seq_len(nrow(df)), function(i) {
      if (is.na(df$spot_id[i]) || is.na(df$issuanceTime[i])) {
        return(FALSE)
      }
      
      tz <- if ("issuance_tz" %in% names(df)) {
        as.character(df$issuance_tz[i])
      } else {
        "America/New_York"
      }
      
      if (is.na(tz) || !nzchar(tz) || !tz %in% OlsonNames()) {
        stop("Missing or invalid forecast issuance time zone")
      }
      
      local_issued <- as.Date(
        lubridate::with_tz(df$issuanceTime[i], tz),
        tz = tz
      )
      
      local_today <- lubridate::today(tzone = tz)
      
      local_issued %in% c(local_today, local_today - 1L)
    }, logical(1))
    for (i in which(valid)) {
      key <- version_key(df[i, , drop = FALSE])
      if (is.na(key) || !nzchar(key)) next
      entries[[key]] <<- list(row = df[i, , drop = FALSE], table = tables[[i]])
    }
    invisible(NULL)
  }
  
  add_entries(previous)
  add_entries(incoming)
  if (length(entries) == 0) {
    result <- empty_cache()
  } else {
    result <- list(
      forecast_df = dplyr::bind_rows(lapply(entries, `[[`, "row")),
      sfog_tables = lapply(entries, `[[`, "table"),
      last_refresh = Sys.time()
    )
    result$forecast_df$forecast_version_id <- version_key(result$forecast_df)
    ordering <- order(result$forecast_df$issuanceTime, decreasing = TRUE)
    result$forecast_df <- result$forecast_df[ordering, , drop = FALSE]
    result$sfog_tables <- result$sfog_tables[ordering]
    # Refresh Today/Yesterday labels for both new and retained forecasts.
    result$forecast_df$issued <- vapply(
      seq_len(nrow(result$forecast_df)),
      function(i) {
        tz <- as.character(result$forecast_df$issuance_tz[i])
        
        local_issued <- as.Date(
          result$forecast_df$issuanceTime[i],
          tz = tz
        )
        
        local_today <- lubridate::today(tzone = tz)
        
        if (local_issued == local_today) {
          "Today"
        } else if (local_issued == local_today - 1L) {
          "Yesterday"
        } else {
          NA_character_
        }
      },
      character(1)
    )
  }
  result$last_successful_fetch <- if (fetched_successfully) Sys.time() else previous_success
  result
}

# 6. Build New API Cache ----

build_cache <- function() {
  ## 6.1 NWS Product Listings ----
  
  today_val <- today(tzone = "America/New_York")
  
  fws_ls <- request(fws_nws_base_url) %>%
    req_perform() %>%
    resp_body_json()
  
  stq_ls <- request(stq_nws_base_url) %>%
    req_perform() %>%
    resp_body_json()
  
  fws_df <- bind_rows(fws_ls$`@graph`) %>%
    mutate(
      issuingOffice = str_sub(issuingOffice, 2),
      date_issued = as.Date(
        ymd_hms(issuanceTime, tz = "UTC"),
        tz = "America/New_York"
      )
    ) %>%
    filter(issuingOffice %in% wfo$WFO) %>%
    filter(productName == "Suppression Forecast") %>%
    rename(api_url = "@id") %>%
    # Include an extra day for forecasts near Eastern/Central date boundaries.
    # Final retention is determined using each forecast's local time zone.
    filter(date_issued %in% c(today_val, today_val - 1, today_val - 2))
  
  stq_df <- bind_rows(stq_ls$`@graph`) %>%
    mutate(
      issuingOffice = str_sub(issuingOffice, 2),
      date_issued = as.Date(
        ymd_hms(issuanceTime, tz = "UTC"),
        tz = "America/New_York"
      )
    ) %>%
    filter(issuingOffice %in% wfo$WFO) %>%
    filter(productName == "Spot Forecast Request") %>%
    rename(api_url = "@id") %>%
    filter(date_issued %in% c(today_val, today_val - 1, today_val - 2))
  
  log_msg("FWS products found:", nrow(fws_df))
  log_msg("STQ products found:", nrow(stq_df))
  
  if (nrow(fws_df) == 0 || nrow(stq_df) == 0) {
    log_msg("No FWS or STQ products found. Returning empty incoming cache for merge.")
    return(empty_cache())
  }
  
  ## 6.2 Retrieve Forecasts and Requests ----
  
  log_msg("Starting FWS parse on", nrow(fws_df), "records")
  
  spot_api_df <- purrr::imap_dfr(fws_df$api_url, function(u, i) {
    log_msg("Parsing FWS", i, "of", nrow(fws_df))
    spot_df_fun(u)
  }) %>%
    distinct(spot_id, issuanceTime, .keep_all = TRUE)
  
  log_msg("FWS spot forecasts retained:", nrow(spot_api_df))
  
  if (nrow(spot_api_df) == 0) {
    log_msg("No spot forecasts returned from FWS products. Returning empty incoming cache for merge.")
    return(empty_cache())
  }
  
  log_msg("Starting STQ parse on", nrow(stq_df), "records")
  
  request_api_df <- purrr::imap_dfr(stq_df$api_url, function(u, i) {
    log_msg("Parsing STQ", i, "of", nrow(stq_df))
    stq_df_fun(u)
  }) %>%
    filter(spot_id %in% spot_api_df$spot_id) %>%
    select(req_api_id = X.id, spot_id:time, issuanceTime) %>%
    arrange(desc(issuanceTime)) %>%
    distinct(spot_id, .keep_all = TRUE) %>%
    select(-issuanceTime)
  
  log_msg("Matching STQ requests retained:", nrow(request_api_df))
  
  if (nrow(request_api_df) == 0) {
    log_msg("No matching STQ requests found. Returning empty incoming cache for merge.")
    return(empty_cache())
  }
  
  ## 6.3 Request Metadata and Forecast Join ----
  
  request_api_df <- request_api_df %>%
    mutate(
      tz = purrr::pmap_chr(
        list(lat, lon),
        function(lat, lon) {
          tryCatch(
            tz_lookup_coords(lat, lon, method = "accurate"),
            error = function(e) {
              log_msg("tz_lookup_coords failed for lat/lon:", lat, lon, "::", e$message)
              NA_character_
            }
          )
        }
      )
    ) %>%
    filter(!is.na(tz)) %>%
    rowwise() %>%
    mutate(
      forecast_date_time_obj = paste(date, time),
      forecast_date_time = as.POSIXct(
        forecast_date_time_obj,
        format = "%m/%d/%y %H%M",
        tz = tz
      )
    ) %>%
    ungroup()
  
  forecast_df <- left_join(request_api_df, spot_api_df, by = "spot_id") %>%
    mutate(
      spot_id_clean = gsub("\\..*$", "", spot_id),
      nws_spot_url = paste0("https://spot.weather.gov/forecasts/", spot_id_clean)
    ) %>%
    filter(str_to_upper(str_trim(project_type)) == "PRESCRIBED") %>%
    distinct(spot_id, issuanceTime, .keep_all = TRUE)
  
  log_msg("Joined forecast rows:", nrow(forecast_df))
  
  if (nrow(forecast_df) == 0) {
    log_msg("Joined forecast data is empty. Returning empty incoming cache for merge.")
    return(empty_cache())
  }
  
  ## 6.4 Region 8 Geographic Filtering ----
  
  r8_bbox <- st_bbox(r8)
  
  forecast_df_bbox <- forecast_df %>%
    filter(
      lon >= r8_bbox["xmin"],
      lon <= r8_bbox["xmax"],
      lat >= r8_bbox["ymin"],
      lat <= r8_bbox["ymax"]
    )
  
  log_msg("After bbox filter:", nrow(forecast_df_bbox))
  
  if (nrow(forecast_df_bbox) == 0) {
    log_msg("No forecasts inside Region 8 bounding box. Returning empty incoming cache for merge.")
    return(empty_cache())
  }
  
  spots_sf <- st_as_sf(
    forecast_df_bbox,
    coords = c("lon", "lat"),
    crs = 4326,
    remove = FALSE
  )
  
  spots_sf <- spots_sf[lengths(st_intersects(spots_sf, r8)) > 0, ]
  forecast_df <- st_drop_geometry(spots_sf)
  
  ## 6.5 Local Issuance Times ----
  
  # Assign local issuance time zones and display values.
  forecast_df <- forecast_df %>%
    rowwise() %>%
    mutate(
      issuanceTime_utc = issuanceTime,
      issuance_tz = tz,
      issuance_display = format(
        lubridate::with_tz(
          issuanceTime_utc,
          issuance_tz
        ),
        "%b %d, %I:%M %p %Z"
      )
    ) %>%
    ungroup()
  
  # Label forecasts using their individual local issuance time zones.
  forecast_df$issued <- vapply(seq_len(nrow(forecast_df)), function(i) {
    tz <- as.character(forecast_df$issuance_tz[i])
    
    local_issued <- as.Date(forecast_df$issuanceTime[i], tz = tz)
    local_today <- lubridate::today(tzone = tz)
    
    if (local_issued == local_today) {
      "Today"
    } else if (local_issued == local_today - 1L) {
      "Yesterday"
    } else {
      NA_character_
    }
  }, character(1))
  
  log_msg("Inside Region 8 polygon:", nrow(forecast_df))
  
  if (nrow(forecast_df) == 0) {
    log_msg("No forecasts inside Region 8 polygon. Returning empty incoming cache for merge.")
    return(empty_cache())
  }
  
  ## 6.6 Superfog Screening Tables ----
  
  screening_results <- parse_spot_forecasts(forecast_df)
  
  # Retain screening status and affected weather variables.
  forecast_df$screening_status <- purrr::map_chr(
    screening_results,
    "status"
  )
  
  forecast_df$screening_missing_vars <- purrr::map_chr(
    screening_results,
    ~ paste(.x$missing_vars, collapse = ", ")
  )
  
  # Preserve one screening table entry per forecast version,
  # including NULL entries for unsuccessful screening.
  sfog_tables <- purrr::map(
    screening_results,
    "table"
  )
  
  # Summarize screening availability.
  log_msg(
    "Successfully screened forecasts:",
    sum(forecast_df$screening_status == "available"),
    "of",
    nrow(forecast_df)
  )
  
  screening_counts <- table(forecast_df$screening_status)
  
  for (status in names(screening_counts)) {
    log_msg(
      "Screening status:",
      status,
      "=",
      screening_counts[[status]]
    )
  }
  
  # Verify that forecast rows and screening tables remain aligned.
  stopifnot(
    nrow(forecast_df) == length(sfog_tables)
  )
  
  ## 6.7 Cache Output ----
  
  list(
    forecast_df = forecast_df,
    sfog_tables = sfog_tables,
    last_refresh = Sys.time()
  )
}

# 7. Merge and Publish Cache ----

## 7.1 Retrieve New Data ----

# Read before making API requests. An API failure must not erase retained data.
previous_cache <- read_previous_cache(cache_path)

api_result <- tryCatch(
  list(cache = build_cache(), succeeded = TRUE),
  error = function(e) {
    log_msg("Cache API build failed:", e$message)
    list(cache = empty_cache(), succeeded = FALSE)
  }
)

# Empty results are not evidence of a successful forecast retrieval.
usable_new_data <- api_result$succeeded &&
  nrow(api_result$cache$forecast_df) > 0

# Prevent publication of an empty cache after an incomplete API retrieval.
if (
  nrow(api_result$cache$forecast_df) == 0L &&
  (!api_result$succeeded || length(api_failures) > 0L)
) {
  stop(
    "Refusing empty cache after failed or incomplete NWS retrieval. ",
    "Individual product failures: ", length(api_failures)
  )
}

## 7.2 Merge with Previous Cache ----

cache_obj <- merge_forecast_caches(
  previous = previous_cache,
  incoming = api_result$cache,
  today_val = today(tzone = "America/New_York"),
  fetched_successfully = usable_new_data
)

log_msg("Retained forecast versions:", nrow(cache_obj$forecast_df))
log_msg("Last successful forecast fetch:", as.character(cache_obj$last_successful_fetch))

## 7.3 Atomic Write and Verification ----

# Write atomically, to avoid leaving a truncated RDS on interruption.
tmp_path <- tempfile(pattern = "spot-cache-", tmpdir = dirname(cache_path))
saveRDS(cache_obj, tmp_path)
if (!file.rename(tmp_path, cache_path)) {
  unlink(tmp_path)
  stop("Could not replace cache file")
}

check_obj <- readRDS(cache_path)
stopifnot(nrow(check_obj$forecast_df) == length(check_obj$sfog_tables))
log_msg("Cache updated successfully at", as.character(check_obj$last_refresh))
