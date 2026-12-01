# ==============================================================================
# IMSLU CCC DASHBOARD - GLOBAL CONFIGURATION
# R/global.R
# ==============================================================================
#
# This file sets up:
# - Package installation (gmed from GitHub)
# - REDCap configuration
# - Period definitions
# - Data loading function with period calculation
# - Helper functions for form data access
#
# ==============================================================================

if (!require("gmed", quietly = TRUE)) {
  if (!require("remotes", quietly = TRUE)) {
    install.packages("remotes")
  }
  remotes::install_github("fbuckhold3/gmed", upgrade = "never")
  library(gmed)
}

# ==============================================================================
# PACKAGE INSTALLATION
# ==============================================================================

# Install gmed package from GitHub if not already installed
if (!require("gmed", quietly = TRUE)) {
  if (!require("remotes", quietly = TRUE)) {
    install.packages("remotes")
  }
  remotes::install_github("fbuckhold3/gmed", upgrade = "never")
  library(gmed)
}

# ==============================================================================
# API CONFIGURATION
# ==============================================================================

# REDCap API configuration
REDCAP_CONFIG <- list(
  url = "https://redcapsurvey.slu.edu/api/",
  rdm_token = Sys.getenv("RDM_TOKEN"),
  timeout = 300  # 5 minutes for large data pulls
)

# Validate required tokens
if (!nzchar(REDCAP_CONFIG$rdm_token)) {
  stop("RDM_TOKEN not found. Please set in .Renviron file")
}

# ==============================================================================
# PERIOD DEFINITIONS
# ==============================================================================
# Based on RDM 2.0 structure - using gmed's period system

# Period names (in chronological order)
PERIOD_NAMES <- c(
  "Entering Residency",  # Period 0 (July orientation)
  "Mid Intern",          # Period 1 (December)
  "End Intern",          # Period 2 (June)
  "Mid PGY2",            # Period 3 (December)
  "End PGY2",            # Period 4 (June)
  "Mid PGY3",            # Period 5 (December)
  "Graduating"           # Period 6 (April/May)
)

# Period number mapping (for REDCap instances)
PERIOD_TO_NUMBER <- setNames(0:6, PERIOD_NAMES)

# Reverse mapping
NUMBER_TO_PERIOD <- setNames(PERIOD_NAMES, 0:6)

#' Get Current CCC Review Period
#'
#' Determines which CCC review period we're currently in based on the date
#' CCC reviews happen twice per year: December (mid-year) and June (end of year)
#'
#' @param current_date Date to check (defaults to today)
#' @return Character string "Mid Year" or "End Year"
#' @export
get_current_ccc_period <- function(current_date = Sys.Date()) {
  month <- as.numeric(format(current_date, "%m"))

  # Mid-year reviews: September - January (periods 1, 3, 5)
  # End-year reviews: February - August (periods 2, 4, 6)

  if (month >= 9 || month <= 1) {
    return("Mid Year")
  } else {
    return("End Year")
  }
}

#' Get Period Number from Name
#'
#' @param period_name Character string of period name
#' @return Integer period number (0-6) or NA if invalid
#' @export
get_period_number <- function(period_name) {
  if (is.na(period_name) || is.null(period_name)) return(NA_integer_)
  PERIOD_TO_NUMBER[period_name]
}

#' Get Period Name from Number
#'
#' @param period_number Integer period number (0-6)
#' @return Character string of period name or NA if invalid
#' @export
get_period_name <- function(period_number) {
  if (is.na(period_number) || is.null(period_number)) return(NA_character_)
  NUMBER_TO_PERIOD[as.character(period_number)]
}

# ==============================================================================
# DATA LOADING FUNCTION
# ==============================================================================

#' Load RDM Data for CCC Dashboard
#'
#' Loads all necessary data from REDCap using gmed::load_rdm_complete()
#' Calculates expected periods for all residents using gmed logic
#'
#' @param redcap_url REDCap API URL
#' @param rdm_token RDM REDCap token
#' @param include_archived Logical, whether to include archived residents
#' @return List with all_forms, residents, milestone_medians, data_dict
#' @export
load_ccc_data <- function(
  redcap_url = REDCAP_CONFIG$url,
  rdm_token = REDCAP_CONFIG$rdm_token,
  include_archived = FALSE
) {

  # Use gmed's data loading function with raw format.
  # per_form = TRUE: parallel per-instrument export (~4 s vs ~26 s for the
  # single flat export; verified identical output against prod RDM). Falls
  # back to the single export automatically if a per-instrument call fails.
  # Requires gmed >= 45c650c.
  rdm_data <- gmed::load_rdm_complete(
    redcap_url = redcap_url,
    rdm_token = rdm_token,
    raw_or_label = "raw",  # Required for numeric fields and checkboxes
    per_form = TRUE
  )

  # Ensure every form has redcap_repeat_instrument — some REDCap/gmed versions
  # omit it when a project has only one repeating instrument per form
  if (!is.null(rdm_data$all_forms)) {
    for (fn in names(rdm_data$all_forms)) {
      df <- rdm_data$all_forms[[fn]]
      if (!is.null(df) && !"redcap_repeat_instrument" %in% names(df)) {
        df$redcap_repeat_instrument <- fn
        rdm_data$all_forms[[fn]] <- df
      }
    }
  }

  # Filter archived residents if requested
  if (!include_archived && "residents" %in% names(rdm_data)) {
    if ("res_archive" %in% names(rdm_data$residents)) {
      archived_records <- rdm_data$residents %>%
        filter(!is.na(res_archive) & res_archive == "1") %>%
        pull(record_id)

      if (length(archived_records) > 0) {
        # Filter from residents
        rdm_data$residents <- rdm_data$residents %>%
          filter(!(record_id %in% archived_records))

        # Filter from all_forms
        for (form_name in names(rdm_data$all_forms)) {
          if ("record_id" %in% names(rdm_data$all_forms[[form_name]])) {
            rdm_data$all_forms[[form_name]] <- rdm_data$all_forms[[form_name]] %>%
              filter(!(record_id %in% archived_records))
          }
        }
      }
    }
  }

  # Translate type and grad_yr from codes to labels
  if (!is.null(rdm_data$data_dict) && "residents" %in% names(rdm_data)) {
    # Translate type field
    type_choices <- rdm_data$data_dict %>%
      filter(field_name == "type") %>%
      pull(select_choices_or_calculations)

    if (length(type_choices) > 0 && !is.na(type_choices[1])) {
      choice_pairs <- strsplit(type_choices[1], "\\|")[[1]]
      type_map <- list()
      for (pair in choice_pairs) {
        parts <- strsplit(trimws(pair), ",", fixed = TRUE)[[1]]
        if (length(parts) >= 2) {
          code <- trimws(parts[1])
          label <- trimws(paste(parts[-1], collapse = ","))
          type_map[[code]] <- label
        }
      }
      type_map <- unlist(type_map)

      rdm_data$residents <- rdm_data$residents %>%
        mutate(
          type_code = type,  # Keep original code
          type = if_else(!is.na(type) & type %in% names(type_map),
                        type_map[type], type)
        )
    }

    # Translate grad_yr field
    grad_yr_choices <- rdm_data$data_dict %>%
      filter(field_name == "grad_yr") %>%
      pull(select_choices_or_calculations)

    if (length(grad_yr_choices) > 0 && !is.na(grad_yr_choices[1])) {
      choice_pairs <- strsplit(grad_yr_choices[1], "\\|")[[1]]
      grad_yr_map <- list()
      for (pair in choice_pairs) {
        parts <- strsplit(trimws(pair), ",", fixed = TRUE)[[1]]
        if (length(parts) >= 2) {
          code <- trimws(parts[1])
          year <- trimws(paste(parts[-1], collapse = ","))
          grad_yr_map[[code]] <- year
        }
      }
      grad_yr_map <- unlist(grad_yr_map)

      rdm_data$residents <- rdm_data$residents %>%
        mutate(
          grad_yr = if_else(!is.na(grad_yr) & grad_yr %in% names(grad_yr_map),
                           grad_yr_map[grad_yr], grad_yr)
        )
    }
  }

  # Translate period fields from codes to labels
  if (!is.null(rdm_data$data_dict)) {
    # Period field candidates (all forms that have period fields)
    period_field_candidates <- c(
      "s_e_period",           # S Eval
      "coach_period",         # Coach Review
      "second_period",        # Second Review
      "prog_mile_period",     # Milestone Entry
      "prog_mile_period_self",# Milestone Self-Evaluation
      "acgme_mile_period",    # ACGME Miles
      "ccc_session"           # CCC Review
    )

    for (field in period_field_candidates) {
      # Get period choices from data dictionary
      period_choices <- rdm_data$data_dict %>%
        filter(field_name == !!field) %>%
        pull(select_choices_or_calculations)

      if (length(period_choices) > 0 && !is.na(period_choices[1])) {
        # Build translation map from codes to labels
        choice_pairs <- strsplit(period_choices[1], "\\|")[[1]]
        period_map <- list()
        for (pair in choice_pairs) {
          parts <- strsplit(trimws(pair), ",", fixed = TRUE)[[1]]
          if (length(parts) >= 2) {
            code <- trimws(parts[1])
            label <- trimws(paste(parts[-1], collapse = ","))
            period_map[[code]] <- label
          }
        }
        period_map <- unlist(period_map)

        # Translate in all forms that have this field
        for (form_name in names(rdm_data$all_forms)) {
          if (field %in% names(rdm_data$all_forms[[form_name]])) {
            rdm_data$all_forms[[form_name]] <- rdm_data$all_forms[[form_name]] %>%
              mutate(
                !!field := if_else(
                  !is.na(.data[[field]]) & .data[[field]] %in% names(period_map),
                  period_map[.data[[field]]],
                  .data[[field]]
                )
              )
          }
        }
      }
    }
  }

  # Calculate current period for each resident using gmed logic
  current_date <- Sys.Date()

  if ("residents" %in% names(rdm_data) &&
      "type_code" %in% names(rdm_data$residents) &&
      "grad_yr" %in% names(rdm_data$residents)) {

    rdm_data$residents <- rdm_data$residents %>%
      rowwise() %>%
      mutate(
        current_period = {
          tryCatch({
            # Convert grad_yr to numeric
            grad_year_num <- suppressWarnings(as.numeric(grad_yr))
            type_num <- suppressWarnings(as.numeric(type_code))

            if (!is.na(grad_year_num) && !is.na(type_num) && type_num %in% c(1, 2)) {
              # Use gmed function to calculate expected period
              period_calc <- gmed::calculate_pgy_and_period(
                grad_yr = grad_year_num,
                type = type_num,
                current_date = current_date
              )

              if (!is.null(period_calc$period_name) &&
                  !is.na(period_calc$period_name) &&
                  period_calc$is_valid) {
                period_calc$period_name
              } else {
                NA_character_
              }
            } else {
              NA_character_
            }
          }, error = function(e) {
            NA_character_
          })
        },
        current_period_num = get_period_number(current_period),
        full_name = if_else(
          !is.na(first_name) & !is.na(last_name),
          paste(first_name, last_name),
          name
        )
      ) %>%
      ungroup()
  }

  # NOTE: milestone_workflow is intentionally NOT computed here.
  # It is expensive (~5-15 sec) and computed lazily in server.R the first
  # time a resident detail panel is opened (see "Lazy milestone workflow" observer).
  rdm_data$milestone_workflow <- NULL

  return(rdm_data)
}

# ==============================================================================
# TARGETED CCC REVIEW REFRESH
# ==============================================================================

#' Refresh only the ccc_review instrument in an existing app_data list
#'
#' Much faster than load_ccc_data() — fetches only the ccc_review repeating
#' instrument and splices it into the existing data without re-downloading
#' residents, milestones, s_eval, or any other form.
#'
#' @param current_data The existing app_data() reactive value (a list)
#' @param redcap_url REDCap API URL
#' @param rdm_token RDM REDCap token
#' @return The same list with all_forms$ccc_review replaced by fresh data
refresh_ccc_review <- function(
  current_data,
  redcap_url = REDCAP_CONFIG$url,
  rdm_token  = REDCAP_CONFIG$rdm_token
) {
  result <- REDCapR::redcap_read_oneshot(
    redcap_uri   = redcap_url,
    token        = rdm_token,
    forms        = "ccc_review",
    raw_or_label = "raw",
    verbose      = FALSE
  )

  if (!isTRUE(result$success)) {
    stop("REDCap fetch of ccc_review failed: ", result$outcome_message)
  }

  fresh <- result$data

  # When fetching a single form, REDCap omits the redcap_repeat_instrument
  # column (it's implicit). Add it back so downstream filters work.
  if (!"redcap_repeat_instrument" %in% names(fresh))
    fresh$redcap_repeat_instrument <- "ccc_review"

  # Ensure redcap_repeat_instance is present too
  if (!"redcap_repeat_instance" %in% names(fresh))
    fresh$redcap_repeat_instance <- NA_integer_

  # Drop base-record rows (no instance number) — keep only repeating rows
  fresh <- fresh %>%
    filter(!is.na(redcap_repeat_instance))

  # Filter archived residents using the same logic as load_ccc_data
  if (!is.null(current_data$residents) &&
      "res_archive" %in% names(current_data$residents)) {
    archived <- current_data$residents %>%
      filter(!is.na(res_archive) & res_archive == "1") %>%
      pull(record_id)
    if (length(archived) > 0)
      fresh <- fresh %>% filter(!(record_id %in% archived))
  }

  current_data$all_forms$ccc_review <- fresh
  current_data
}

# ==============================================================================
# FORM DATA ACCESS HELPER
# ==============================================================================

#' Get Form Data for Resident and Period
#'
#' Handles different period field names for each form type
#'
#' @param all_forms List of all form data
#' @param form_name Name of the form
#' @param record_id Resident record ID
#' @param period_name Period name (e.g., "Mid PGY3")
#' @return Filtered data frame
#' @export
get_form_data_for_period <- function(all_forms, form_name, record_id, period_name) {

  # Return empty if form doesn't exist
  if (is.null(all_forms[[form_name]])) {
    return(data.frame())
  }

  # Get base data for this resident
  form_data <- all_forms[[form_name]] %>%
    filter(record_id == !!record_id)

  if (nrow(form_data) == 0) {
    return(data.frame())
  }

  # Form-specific period filtering
  filtered_data <- switch(
    form_name,

    # S Eval uses s_e_period
    "s_eval" = {
      if ("s_e_period" %in% names(form_data)) {
        form_data %>%
          filter(redcap_repeat_instrument == "s_eval") %>%
          filter(!is.na(s_e_period), s_e_period == !!period_name)
      } else {
        form_data %>%
          filter(redcap_repeat_instrument == "s_eval")
      }
    },

    # Milestone Entry uses prog_mile_period
    "milestone_entry" = {
      tryCatch({
        if ("prog_mile_period" %in% names(form_data)) {
          form_data %>%
            filter(redcap_repeat_instrument == "milestone_entry") %>%
            filter(!is.na(prog_mile_period),
                   as.character(prog_mile_period) == as.character(period_name))
        } else {
          form_data %>%
            filter(redcap_repeat_instrument == "milestone_entry")
        }
      }, error = function(e) {
        message("[get_form_data_for_period] milestone_entry filter error: ", e$message)
        form_data %>% filter(redcap_repeat_instrument == "milestone_entry")
      })
    },

    # Milestone Self-Evaluation uses prog_mile_period_self
    "milestone_selfevaluation_c33c" = {
      if ("prog_mile_period_self" %in% names(form_data)) {
        form_data %>%
          filter(redcap_repeat_instrument == "milestone_selfevaluation_c33c") %>%
          filter(!is.na(prog_mile_period_self), prog_mile_period_self == !!period_name)
      } else {
        form_data %>%
          filter(redcap_repeat_instrument == "milestone_selfevaluation_c33c")
      }
    },

    # ACGME Miles uses acgme_mile_period
    "acgme_miles" = {
      if ("acgme_mile_period" %in% names(form_data)) {
        form_data %>%
          filter(redcap_repeat_instrument == "acgme_miles") %>%
          filter(!is.na(acgme_mile_period), acgme_mile_period == !!period_name)
      } else {
        form_data %>%
          filter(redcap_repeat_instrument == "acgme_miles")
      }
    },

    # Coach Review uses coach_period
    "coach_rev" = {
      if ("coach_period" %in% names(form_data)) {
        form_data %>%
          filter(redcap_repeat_instrument == "coach_rev") %>%
          filter(!is.na(coach_period), coach_period == !!period_name)
      } else {
        form_data %>%
          filter(redcap_repeat_instrument == "coach_rev")
      }
    },

    # Second Review uses second_period
    "second_review" = {
      if ("second_period" %in% names(form_data)) {
        form_data %>%
          filter(redcap_repeat_instrument == "second_review") %>%
          filter(!is.na(second_period), second_period == !!period_name)
      } else {
        form_data %>%
          filter(redcap_repeat_instrument == "second_review")
      }
    },

    # CCC Review uses ccc_session
    "ccc_review" = {
      # Period name → numeric code lookup
      .ccc_period_codes <- c(
        "Mid Intern" = "1", "End Intern" = "2",
        "Mid PGY2"   = "3", "End PGY2"   = "4",
        "Mid PGY3"   = "5", "Graduating" = "6",
        "Entering Residency" = "7"
      )
      .period_code <- unname(.ccc_period_codes[period_name])
      if (is.null(.period_code)) .period_code <- NA_character_

      .base <- form_data %>% filter(redcap_repeat_instrument == "ccc_review")
      if (nrow(.base) == 0) return(data.frame())

      if (!"ccc_session" %in% names(.base)) {
        # No session column — fall back to instance matching
        if (!is.na(.period_code) && "redcap_repeat_instance" %in% names(.base)) {
          .r <- .base %>%
            filter(suppressWarnings(as.numeric(redcap_repeat_instance)) ==
                   suppressWarnings(as.numeric(.period_code)))
          if (nrow(.r) > 0) return(.r)
        }
        return(.base)
      }

      # Normalise REDCap session labels to the canonical period names used by
      # calculate_pgy_and_period().  REDCap uses "Graduation" (not "Graduating")
      # and "Intern Intro" (not "Entering Residency").
      .label_norm <- c(
        "Graduation"   = "Graduating",
        "Intern Intro" = "Entering Residency",
        "Intern Introduction" = "Entering Residency"
      )
      .sess <- as.character(.base$ccc_session)
      .hits <- .sess %in% names(.label_norm) & !is.na(.sess)
      if (any(.hits)) .sess[.hits] <- .label_norm[.sess[.hits]]
      .base$ccc_session <- .sess

      # Try 1: session matches period_name exactly (after normalisation)
      .r <- .base %>%
        filter(!is.na(ccc_session),
               ccc_session == as.character(period_name))
      if (nrow(.r) > 0) return(.r)

      # Try 2: session still matches raw numeric code (translation never ran)
      if (!is.na(.period_code)) {
        .r <- .base %>%
          filter(!is.na(ccc_session), ccc_session == .period_code)
        if (nrow(.r) > 0) return(.r)
      }

      # Try 3: blank/NA session + instance == period code
      if (!is.na(.period_code) && "redcap_repeat_instance" %in% names(.base)) {
        .r <- .base %>%
          filter(is.na(ccc_session) | !nzchar(trimws(ccc_session))) %>%
          filter(suppressWarnings(as.numeric(redcap_repeat_instance)) ==
                 suppressWarnings(as.numeric(.period_code)))
        if (nrow(.r) > 0) return(.r)
      }

      # Try 4: instance == period_code regardless of session label (last resort)
      # Only matches scheduled reviews (instances 1-7) to avoid ad-hoc conflicts.
      if (!is.na(.period_code) && "redcap_repeat_instance" %in% names(.base)) {
        .r <- .base %>%
          filter(suppressWarnings(as.numeric(redcap_repeat_instance)) ==
                 suppressWarnings(as.numeric(.period_code)),
                 suppressWarnings(as.numeric(redcap_repeat_instance)) <= 7L)
        if (nrow(.r) > 0) return(.r)
      }

      data.frame()
    },

    # Default: no period filtering
    {
      form_data
    }
  )

  return(filtered_data)
}

# ==============================================================================
# PHASE 1 FAST LOADER
# Loads only what is needed to render the CCC review table (~4–6 sec).
# Phase 2 (full data) is triggered in server.R as a background future after
# the user logs in.
# ==============================================================================

# Parse REDCap "1, Label | 2, Label" choice string → named character vector
.parse_choices <- function(choices_str) {
  if (is.na(choices_str) || !nzchar(choices_str)) return(character(0))
  pairs <- strsplit(choices_str, "\\|")[[1]]
  result <- character(0)
  for (pair in pairs) {
    parts <- strsplit(trimws(pair), ",", fixed = TRUE)[[1]]
    if (length(parts) >= 2) {
      code  <- trimws(parts[1])
      label <- trimws(paste(parts[-1], collapse = ","))
      result[code] <- label
    }
  }
  result
}

# Apply a named code→label map to a character column (vectorised, safe)
.translate_codes <- function(x, code_map) {
  x <- as.character(x)
  hits <- !is.na(x) & x %in% names(code_map)
  x[hits] <- code_map[x[hits]]
  x
}

# Apply CCC-specific resident processing:
#   type code → label + type_code preserved
#   grad_yr code → year label
#   current_period + current_period_num calculated
#   full_name assembled
.process_ccc_residents <- function(res_df, data_dict) {
  if (is.null(res_df) || nrow(res_df) == 0) return(res_df)

  # type translation
  type_str <- data_dict %>%
    filter(field_name == "type") %>%
    pull(select_choices_or_calculations)
  if (length(type_str) > 0 && !is.na(type_str[1])) {
    type_map  <- .parse_choices(type_str[1])
    res_df <- res_df %>%
      mutate(type_code = type,
             type      = .translate_codes(type, type_map))
  } else {
    res_df$type_code <- res_df$type
  }

  # grad_yr translation
  gy_str <- data_dict %>%
    filter(field_name == "grad_yr") %>%
    pull(select_choices_or_calculations)
  if (length(gy_str) > 0 && !is.na(gy_str[1])) {
    gy_map <- .parse_choices(gy_str[1])
    res_df <- res_df %>%
      mutate(grad_yr = .translate_codes(grad_yr, gy_map))
  }

  # current_period + full_name
  current_date <- Sys.Date()
  res_df <- res_df %>%
    rowwise() %>%
    mutate(
      current_period = tryCatch({
        gn  <- suppressWarnings(as.numeric(grad_yr))
        tn  <- suppressWarnings(as.numeric(type_code))
        if (!is.na(gn) && !is.na(tn) && tn %in% c(1, 2)) {
          pc <- gmed::calculate_pgy_and_period(grad_yr = gn, type = tn,
                                               current_date = current_date)
          if (isTRUE(pc$is_valid) && !is.na(pc$period_name)) pc$period_name
          else NA_character_
        } else NA_character_
      }, error = function(e) NA_character_),
      current_period_num = get_period_number(current_period),
      full_name = if_else(
        !is.na(first_name) & !is.na(last_name),
        paste(first_name, last_name),
        if_else(!is.na(name), name, paste("Resident", record_id))
      )
    ) %>%
    ungroup()

  res_df
}

# Fetch one repeating form, attach redcap_repeat_instrument, translate its
# period field, and remove non-resident records.
.fetch_ccc_form <- function(form_name, period_field, rdm_token, redcap_url,
                             data_dict, active_ids = character(0),
                             fields = NULL) {
  # fields = NULL pulls the whole form; a vector pulls just those fields
  # (plus record_id), e.g. the few s_eval fields the review table needs.
  result <- tryCatch(
    if (is.null(fields)) {
      REDCapR::redcap_read_oneshot(
        redcap_uri   = redcap_url, token = rdm_token,
        forms        = form_name,  raw_or_label = "raw", verbose = FALSE
      )
    } else {
      REDCapR::redcap_read_oneshot(
        redcap_uri   = redcap_url, token = rdm_token,
        fields       = unique(c("record_id", fields)), raw_or_label = "raw", verbose = FALSE
      )
    },
    error = function(e) { warning(".fetch_ccc_form: ", form_name, " — ", e$message); NULL }
  )
  if (is.null(result) || !isTRUE(result$success)) return(data.frame())

  df <- result$data
  if (!"redcap_repeat_instrument" %in% names(df)) df$redcap_repeat_instrument <- form_name
  if (!"redcap_repeat_instance"   %in% names(df)) df$redcap_repeat_instance   <- NA_integer_

  # Keep only repeating rows; restrict to active resident record IDs
  df <- df[!is.na(df$redcap_repeat_instance), , drop = FALSE]
  # A fields= export also returns other instruments' rows (blank fields)
  if (!is.null(fields))
    df <- df[!is.na(df$redcap_repeat_instrument) & df$redcap_repeat_instrument == form_name, , drop = FALSE]
  if (length(active_ids) > 0 && "record_id" %in% names(df))
    df <- df[df$record_id %in% active_ids, , drop = FALSE]

  # Translate the period field
  if (!is.null(period_field) && period_field %in% names(df)) {
    pf_str <- data_dict %>%
      filter(field_name == !!period_field) %>%
      pull(select_choices_or_calculations)
    if (length(pf_str) > 0 && !is.na(pf_str[1])) {
      pm <- .parse_choices(pf_str[1])
      df[[period_field]] <- .translate_codes(df[[period_field]], pm)
    }
  }

  df
}

#' Fast CCC startup loader (Phase 1)
#'
#' Fetches only what is needed to render the CCC review table:
#' residents, data_dict, ccc_review, coach_rev, second_review, and cached
#' milestone medians.  Returns a partial \code{app_data} list with
#' \code{full_load_complete = FALSE}.  Phase 2 (\code{load_ccc_data()})
#' is triggered as a background future in server.R after login.
load_ccc_phase1 <- function(
  redcap_url = REDCAP_CONFIG$url,
  rdm_token  = REDCAP_CONFIG$rdm_token
) {
  t0 <- Sys.time()
  message("[Phase 1] Starting fast startup load...")

  # 1. Data dictionary
  message("[Phase 1] Data dictionary...")
  data_dict <- tryCatch(
    gmed::get_evaluation_dictionary(token = rdm_token, url = redcap_url),
    error = function(e) { warning("data_dict failed: ", e$message); NULL }
  )

  # 2. Residents (resident_data form only)
  message("[Phase 1] Residents...")
  res_raw <- gmed::load_rdm_residents_only(
    rdm_token    = rdm_token,
    redcap_url   = redcap_url,
    raw_or_label = "raw"
  )
  if (is.null(res_raw) || nrow(res_raw) == 0)
    stop("[Phase 1] load_rdm_residents_only returned nothing")

  active_ids <- as.character(res_raw$record_id)

  # 3. Translate and calculate periods
  message("[Phase 1] Processing residents...")
  residents <- if (!is.null(data_dict)) {
    .process_ccc_residents(res_raw, data_dict)
  } else {
    res_raw$type_code <- res_raw$type
    res_raw
  }

  # 4. Review forms needed for the completion table
  message("[Phase 1] Review forms...")
  ccc_review    <- .fetch_ccc_form("ccc_review",    "ccc_session",  rdm_token, redcap_url, data_dict, active_ids)
  coach_rev     <- .fetch_ccc_form("coach_rev",     "coach_period", rdm_token, redcap_url, data_dict, active_ids)
  second_review <- .fetch_ccc_form("second_review", "second_period",rdm_token, redcap_url, data_dict, active_ids)
  # Self-eval status column + snapshot card: just the fields they read.
  # Phase 2 replaces this with the full s_eval form.
  s_eval        <- .fetch_ccc_form("s_eval", "s_e_period", rdm_token, redcap_url, data_dict, active_ids,
                                   fields = c("s_e_period", "s_e_date", "s_e_snapshot_json",
                                              "s_e_gate_override", "s_e_gate_override_reason",
                                              "s_e_gate_override_by", "s_e_gate_override_date",
                                              "s_e_well", "s_e_plus", "s_e_delta"))

  # 5. Cached milestone medians (~1 sec)
  message("[Phase 1] Cached medians...")
  cached_medians <- tryCatch(
    gmed::load_cached_medians(rdm_token = rdm_token, redcap_url = redcap_url),
    error = function(e) { message("Medians cache miss: ", e$message); NULL }
  )

  elapsed <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)
  message(sprintf("[Phase 1] Done in %.1f sec (%d residents)", elapsed, nrow(residents)))

  list(
    residents          = residents,
    all_forms          = list(
      ccc_review    = ccc_review,
      coach_rev     = coach_rev,
      second_review = second_review,
      s_eval        = s_eval
    ),
    data_dict          = data_dict,
    historical_medians = cached_medians,
    milestone_workflow = NULL,
    full_load_complete = FALSE,
    rdm_token          = rdm_token,
    redcap_url         = redcap_url
  )
}

# ==============================================================================
# NAVIGATION BLOCKS
# ==============================================================================

# Icon names are Font Awesome (verified against the bundled 6.5.2 set via
# the fontawesome R package's icon table, not guessed - a guessed FA name
# renders as an invisible glyph with zero error, a real bug already hit
# once building roundsui itself). Previously Bootstrap Icon names, back
# when this list only fed the hand-rolled home nav grid directly; now also
# consumed by roundsui::roundsui_nav_blocks(), which standardizes on FA.
ccc_nav_blocks <- list(
  list(
    id    = "semiannual",
    label = "Milestone Review (Semi-Annual)",
    icon  = "calendar-check",
    desc  = "Self-eval, coach & second review, milestones, CCC ILP"
  ),
  list(
    id    = "interim",
    label = "Interim Issues",
    icon  = "clipboard-list",
    desc  = "Coach interim notes, ad hoc discussions & follow-up tracking"
  ),
  list(
    id    = "milestones",
    label = "Milestone Overview",
    icon  = "chart-line",
    desc  = "Program trends & individual trajectories"
  )
)

# ==============================================================================
# APPLICATION INITIALIZED
# ==============================================================================
