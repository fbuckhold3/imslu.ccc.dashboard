library(shiny)
library(dplyr)
library(DT)
library(purrr)
library(plotly)
library(REDCapR)
library(bslib)
library(lubridate)
library(shinyjs)
library(future)
library(promises)

# Ensure pipe operator is available
if (!exists("%>%")) {
  `%>%` <- dplyr::`%>%`
}

# Source all R files in correct order
source("R/global.R")             # Global configuration and data loading
source("R/helpers.R")            # Pure helper functions
source("R/wrappers.R")           # Data access wrappers
source("R/redcap_submission.R")  # REDCap write-back functions
source("R/ui.R")                 # UI definition

# Enable async background loading (Phase 2 runs in a separate R process)
future::plan(future::multisession)

# ── Disk cache configuration ───────────────────────────────────────────────────
# Cache lives in the R user cache dir (persists across process restarts on Connect).
# Falls back to tempdir() if the user dir is not writable.
CACHE_DIR <- tryCatch({
  d <- tools::R_user_dir("ccc_dashboard", "cache")
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  if (file.access(d, mode = 2) == 0) d else tempdir()
}, error = function(e) tempdir())

CACHE_PATH          <- file.path(CACHE_DIR, "phase2_cache.rds")
CACHE_MAX_AGE_HOURS <- 4   # serve from cache if < 4 hours old

message("[Cache] Path: ", CACHE_PATH)

source("R/server.R")             # Shared-state helpers + server logic

# ── Startup data ───────────────────────────────────────────────────────────────
# Fresh disk cache: use it and skip REDCap entirely (< 1 sec).
# Otherwise: Phase 1 (just enough for the review table), then the full load in a
# background worker. server_state is shared across all sessions.
cached_data  <- read_ccc_cache(CACHE_PATH, CACHE_MAX_AGE_HOURS)
rdm_data     <- if (!is.null(cached_data)) cached_data else load_ccc_phase1()
server_state <- new_server_state(rdm_data, CACHE_PATH)

if (is.null(cached_data)) {
  message("[Phase 2] No valid cache — starting background REDCap load...")
  local({
    seq <- next_load_seq(server_state)
    load_ccc_data_async() %...>% (function(full_data) {
      publish_full_data(server_state, full_data, seq)
      message("[Phase 2] Full data loaded at ", format(Sys.time(), "%H:%M:%S"))
    }) %...!% (function(err) {
      message("[Phase 2] Background load failed: ", conditionMessage(err))
    })
  })
}

# Create server function with data
server <- create_server(rdm_data, server_state)

# Run the app
shinyApp(ui = ui, server = server)
