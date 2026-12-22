# =============================================================================
# acgme_milestone_prep.R
# ACGME Annual Milestone Submission Checklist
#
# Usage: Run from project root in RStudio
#   source("acgme_milestone_prep.R")
#
# Output: acgme_milestone_checklist.html  (open in any browser)
#
# Priority logic per resident:
#   1. Program milestone (approved by second reviewer)
#   2. Program milestone (entered, not yet approved)
#   3. ACGME fallback milestone from prior mid-year
#   4. Missing — needs data before submission
# =============================================================================

source("R/global.R")

suppressPackageStartupMessages({
  library(REDCapR)
  library(dplyr)
  library(purrr)
})

# =============================================================================
# CONFIGURATION
# =============================================================================

MS_GROUPS <- list(
  PC   = paste0("pc",   1:6),
  MK   = paste0("mk",   1:3),
  SBP  = paste0("sbp",  1:3),
  PBL  = paste0("pbl",  1:2),
  PROF = paste0("prof",  1:4),
  ICS  = paste0("ics",  1:3)
)
ALL_MS       <- unlist(MS_GROUPS)                   # 21 competency sub-items
PROG_FIELDS  <- paste0("rep_",   ALL_MS)            # rep_pc1 … rep_ics3
ACGME_FIELDS <- paste0("acgme_", ALL_MS)            # acgme_pc1 … acgme_ics3

# For each ACGME submission period, which earlier period is the fallback
ACGME_FALLBACK <- c(
  "End Intern" = "Mid Intern",
  "End PGY2"   = "Mid PGY2",
  "Graduating" = "Mid PGY3"
)
TARGET_PERIODS <- names(ACGME_FALLBACK)

# second_period uses "Graduation" not "Graduating" — normalize after translation
PERIOD_NORMALIZE <- c("Graduation" = "Graduating", "Intern Intro" = "Entering Residency")

COACH_MAP <- c(
  "1"="Shieh",    "3"="Pollard",  "4"="Kunnath",   "5"="Mar",
  "6"="Purdy",    "7"="Kamel",    "8"="Freedle",   "9"="Cumming",
  "10"="Reid",    "11"="Can",     "13"="Walentik", "14"="Ferguson",
  "16"="Buckhold","18"="Wheeler", "19"="Morreale", "20"="Bastin",
  "21"="Robin",   "22"="Fernelius","23"="Kent",    "24"="Karches"
)

OUTPUT_FILE <- "acgme_milestone_checklist.html"

# =============================================================================
# PULL DATA
# =============================================================================

pull_form <- function(form, label = form) {
  message(sprintf("  Pulling %s...", label))
  result <- REDCapR::redcap_read_oneshot(
    redcap_uri   = REDCAP_CONFIG$url,
    token        = REDCAP_CONFIG$rdm_token,
    forms        = form,
    fields       = "record_id",   # always include even if on a different form
    raw_or_label = "raw",
    verbose      = FALSE
  )
  if (!isTRUE(result$success)) stop("REDCap pull failed for ", form)
  df <- result$data
  if (!"redcap_repeat_instance"   %in% names(df)) df$redcap_repeat_instance   <- NA_integer_
  if (!"redcap_repeat_instrument" %in% names(df)) df$redcap_repeat_instrument <- form
  df
}

message("=== Pulling REDCap data ===")
data_dict  <- gmed::get_evaluation_dictionary(token = REDCAP_CONFIG$rdm_token, url = REDCAP_CONFIG$url)
res_raw    <- pull_form("resident_data",   "residents")
ms_raw     <- pull_form("milestone_entry", "program milestones")
ccc_raw    <- pull_form("ccc_review",      "CCC review")
acgme_raw  <- pull_form("acgme_miles",     "ACGME milestones")

# =============================================================================
# PROCESS RESIDENTS
# =============================================================================

residents <- .process_ccc_residents(res_raw, data_dict)

active_res <- residents %>%
  filter(
    is.na(res_archive) | res_archive != "1",
    type_code %in% c("1", "2"),
    !is.na(current_period),
    current_period %in% TARGET_PERIODS
  ) %>%
  mutate(
    coach_label = {
      cval <- as.character(coach)
      coalesce(COACH_MAP[cval], cval, "—")
    },
    sort_name = paste0(trimws(last_name), ", ", trimws(first_name))
  ) %>%
  arrange(sort_name)

message(sprintf("  %d active residents in target periods", nrow(active_res)))

# =============================================================================
# PROCESS FORM DATA
# =============================================================================

translate_period <- function(df, field) {
  if (!field %in% names(df)) return(df)
  choices_str <- data_dict %>%
    filter(field_name == !!field) %>%
    pull(select_choices_or_calculations)
  if (length(choices_str) > 0 && !is.na(choices_str[1])) {
    pm <- .parse_choices(choices_str[1])
    vals <- .translate_codes(as.character(df[[field]]), pm)
    # Normalize labels that differ between forms
    hits <- !is.na(vals) & vals %in% names(PERIOD_NORMALIZE)
    vals[hits] <- PERIOD_NORMALIZE[vals[hits]]
    df[[field]] <- vals
  }
  df
}

# Ensure record_id column exists as character (REDCapR sometimes returns it
# under a different position/class depending on form export mode)
ensure_record_id <- function(df) {
  if (!"record_id" %in% names(df)) {
    # Try the first column, which REDCap always uses as the record identifier
    names(df)[1] <- "record_id"
  }
  df$record_id <- as.character(df$record_id)
  df
}

# Filter to repeating rows — but only if REDCap actually exported the column.
# If all values are NA it means we added the column ourselves (form wasn't
# exported as repeating), so keep everything.
drop_base_rows <- function(df) {
  if (all(is.na(df$redcap_repeat_instance))) df
  else df[!is.na(df$redcap_repeat_instance), , drop = FALSE]
}

prep_form_df <- function(df, period_field) {
  df$record_id <- as.character(df$record_id)
  drop_base_rows(df) %>% translate_period(period_field)
}

ms_df    <- prep_form_df(ms_raw,    "prog_mile_period")
ccc_df   <- prep_form_df(ccc_raw,   "ccc_session")
acgme_df <- prep_form_df(acgme_raw, "acgme_mile_period")

# =============================================================================
# MILESTONE EXTRACTION LOGIC
# =============================================================================

extract_vals <- function(row1, fields, strip_prefix) {
  available <- intersect(fields, names(row1))
  vals <- rep(NA_real_, length(ALL_MS))
  names(vals) <- ALL_MS
  for (f in available) {
    key <- sub(paste0("^", strip_prefix), "", f)
    v   <- suppressWarnings(as.numeric(row1[[f]][1]))
    vals[key] <- if (!is.na(v) && v > 0) v else NA_real_   # treat 0 as not entered
  }
  vals
}

# Safe filter: returns 0-row df immediately if any required column is absent
safe_form_filter <- function(df, rid_chr, period_col, period_val) {
  if (nrow(df) == 0 || !all(c("record_id", period_col) %in% names(df)))
    return(df[0L, , drop = FALSE])
  df[df$record_id == rid_chr &
     !is.na(df[[period_col]]) &
     df[[period_col]] == period_val, , drop = FALSE]
}

get_ms_data <- function(rec_id, target_period) {
  fallback <- ACGME_FALLBACK[target_period]
  rid_chr  <- as.character(rec_id)

  prog_rows <- safe_form_filter(ms_df,    rid_chr, "prog_mile_period",  target_period)
  if (nrow(prog_rows) > 1)
    prog_rows <- prog_rows[order(-prog_rows$redcap_repeat_instance), ]

  ccc_rows <- safe_form_filter(ccc_df, rid_chr, "ccc_session", target_period)
  approved <- nrow(ccc_rows) > 0 &&
    "ccc_review_complete" %in% names(ccc_rows) &&
    any(as.character(ccc_rows$ccc_review_complete) == "2", na.rm = TRUE)

  acgme_rows <- safe_form_filter(acgme_df, rid_chr, "acgme_mile_period", fallback)
  if (nrow(acgme_rows) > 1)
    acgme_rows <- acgme_rows[order(-acgme_rows$redcap_repeat_instance), ]

  if (nrow(prog_rows) > 0) {
    src  <- if (approved) "approved" else "entered"
    vals <- extract_vals(prog_rows[1, ], PROG_FIELDS,  "rep_")
  } else if (nrow(acgme_rows) > 0) {
    src  <- "acgme"
    vals <- extract_vals(acgme_rows[1, ], ACGME_FIELDS, "acgme_")
  } else {
    src  <- "missing"
    vals <- setNames(rep(NA_real_, length(ALL_MS)), ALL_MS)
  }

  list(source = src, values = vals, fallback_period = fallback)
}

message("=== Diagnostics ===")
message("ms_df rows: ", nrow(ms_df), " | ccc_df rows: ", nrow(ccc_df))
if ("ccc_session" %in% names(ccc_df))
  message("unique ccc_session: ", paste(sort(unique(ccc_df$ccc_session)), collapse=" | "))
message("target periods: ", paste(TARGET_PERIODS, collapse=" | "))
# Show row counts by session for target periods
if ("ccc_session" %in% names(ccc_df)) {
  tgt_ccc <- ccc_df[!is.na(ccc_df$ccc_session) & ccc_df$ccc_session %in% TARGET_PERIODS, ]
  message("CCC rows in target periods: ", nrow(tgt_ccc))
  for (p in TARGET_PERIODS) {
    rows_p <- tgt_ccc[tgt_ccc$ccc_session == p, ]
    n_mile1 <- if ("ccc_mile" %in% names(rows_p)) sum(as.character(rows_p$ccc_mile) == "1", na.rm=TRUE) else NA
    n_sched <- if ("ccc_rev_type" %in% names(rows_p)) sum(as.character(rows_p$ccc_rev_type) == "1", na.rm=TRUE) else NA
    message(sprintf("  %s: %d rows | ccc_mile==1: %d | ccc_rev_type==1 (scheduled): %d",
                    p, nrow(rows_p), n_mile1, n_sched))
  }
  message("ccc_mile unique: ", paste(sort(unique(as.character(tgt_ccc$ccc_mile))), collapse=" | "))
  message("ccc_rev_type unique: ", paste(sort(unique(as.character(tgt_ccc$ccc_rev_type))), collapse=" | "))
}

message("=== Computing milestone data ===")
ms_list <- lapply(seq_len(nrow(active_res)), function(i) {
  get_ms_data(as.character(active_res$record_id[i]), active_res$current_period[i])
})


# =============================================================================
# HTML GENERATION
# =============================================================================

esc <- function(x) {
  x <- as.character(x); x[is.na(x)] <- ""
  gsub("&","&amp;", gsub("<","&lt;", gsub(">","&gt;", gsub('"',"&quot;", x))))
}

fmt_val <- function(v) {
  if (is.null(v) || is.na(v)) return('<span class="ms-empty">&mdash;</span>')
  num <- suppressWarnings(as.numeric(v))
  if (is.na(num)) return(paste0('<span class="ms-empty">', esc(v), '</span>'))
  as.character(if (num == floor(num)) as.integer(num) else round(num, 1))
}

badge_html <- function(src) {
  switch(src,
    "approved" = '<span class="badge badge-approved">&#10003; CCC Approved</span>',
    "entered"  = '<span class="badge badge-entered">Entered</span>',
    "acgme"    = '<span class="badge badge-acgme">ACGME Prior</span>',
    "missing"  = '<span class="badge badge-missing">&#9888; Missing</span>'
  )
}

n_total    <- nrow(active_res)
n_approved <- sum(sapply(ms_list, function(m) m$source == "approved"))
n_entered  <- sum(sapply(ms_list, function(m) m$source == "entered"))
n_acgme    <- sum(sapply(ms_list, function(m) m$source == "acgme"))
n_missing  <- sum(sapply(ms_list, function(m) m$source == "missing"))

group_headers <- paste(sapply(names(MS_GROUPS), function(g) {
  sprintf('<th colspan="%d" class="group-header group-%s">%s</th>',
          length(MS_GROUPS[[g]]), tolower(g), g)
}), collapse = "")

sub_headers <- paste(sapply(names(MS_GROUPS), function(g) {
  paste(sapply(seq_along(MS_GROUPS[[g]]), function(i)
    sprintf('<th class="sub-header group-%s">%d</th>', tolower(g), i)
  ), collapse = "")
}), collapse = "")

rows_html <- paste(mapply(function(i, ms) {
  res  <- active_res[i, ]
  src  <- ms$source
  vals <- ms$values
  rid  <- esc(res$record_id)
  coach_lbl <- if (is.na(res$coach_label) || res$coach_label == "") "&mdash;" else esc(res$coach_label)

  ms_cells <- paste(sapply(ALL_MS, function(m) {
    grp <- sub("[0-9]+$", "", m)
    paste0('<td class="ms-cell group-', tolower(grp), '">', fmt_val(vals[m]), '</td>')
  }), collapse = "")

  paste0(
    '<tr class="res-row row-', src, '" data-id="', rid, '" data-src="', src, '">',
    '<td class="check-cell"><input type="checkbox" class="done-check" id="chk_', rid,
      '" onchange="toggleDone(this,\'', rid, '\')" aria-label="Mark done"></td>',
    '<td class="name-cell"><label for="chk_', rid, '">', esc(res$sort_name), '</label></td>',
    '<td class="coach-cell">', coach_lbl, '</td>',
    '<td class="period-cell">', esc(res$current_period), '</td>',
    '<td class="source-cell">', badge_html(src), '</td>',
    ms_cells,
    '</tr>'
  )
}, seq_len(n_total), ms_list, SIMPLIFY = TRUE), collapse = "\n")

generated_at <- format(Sys.time(), "%B %d, %Y %I:%M %p")
storage_key  <- paste0("acgme_checklist_done_", format(Sys.Date(), "%Y%m%d"))

# CSS stored separately so no % escaping issues
css <- '
<style>
  :root {
    --approved-bg:#d4edda;--approved-text:#155724;--approved-border:#c3e6cb;
    --entered-bg:#fff3cd;--entered-text:#856404;--entered-border:#ffeaa7;
    --acgme-bg:#fde8c8;--acgme-text:#7d4600;--acgme-border:#f5c98a;
    --missing-bg:#f8d7da;--missing-text:#721c24;--missing-border:#f5c6cb;
    --done-opacity:0.35;
  }
  *{box-sizing:border-box;margin:0;padding:0;}
  body{font-family:-apple-system,BlinkMacSystemFont,"Segoe UI",Arial,sans-serif;font-size:13px;background:#f4f6f9;color:#1a1a2e;padding:16px;}
  h1{font-size:20px;font-weight:700;color:#1b2a4a;margin-bottom:4px;}
  .meta{color:#666;font-size:12px;margin-bottom:12px;}
  .summary-bar{display:flex;gap:10px;flex-wrap:wrap;margin-bottom:14px;align-items:center;}
  .summary-item{padding:5px 12px;border-radius:20px;font-size:12px;font-weight:600;border:1px solid transparent;}
  .s-total{background:#e8eaf6;color:#1a237e;border-color:#c5cae9;}
  .s-done{background:#e8f5e9;color:#1b5e20;border-color:#a5d6a7;}
  .s-approved{background:var(--approved-bg);color:var(--approved-text);border-color:var(--approved-border);}
  .s-entered{background:var(--entered-bg);color:var(--entered-text);border-color:var(--entered-border);}
  .s-acgme{background:var(--acgme-bg);color:var(--acgme-text);border-color:var(--acgme-border);}
  .s-missing{background:var(--missing-bg);color:var(--missing-text);border-color:var(--missing-border);}
  .legend{display:flex;gap:8px;flex-wrap:wrap;margin-bottom:14px;font-size:11px;align-items:center;}
  .legend-item{display:flex;align-items:center;gap:5px;}
  .legend-swatch{width:14px;height:14px;border-radius:3px;border:1px solid rgba(0,0,0,0.1);}
  .controls{display:flex;gap:8px;margin-bottom:12px;flex-wrap:wrap;align-items:center;}
  .controls button{padding:5px 12px;font-size:12px;border:1px solid #ccc;border-radius:4px;background:white;cursor:pointer;color:#333;}
  .controls button:hover{background:#f0f0f0;}
  .controls input[type=text]{padding:5px 10px;font-size:12px;border:1px solid #ccc;border-radius:4px;width:200px;}
  .controls label{font-size:12px;color:#555;display:flex;align-items:center;gap:4px;}
  .src-btn{opacity:0.38;border-style:dashed!important;}
  .src-btn.active{opacity:1;border-style:solid!important;font-weight:600;}
  .src-btn[data-src=approved].active{border-color:#50c878;background:#f0faf2;}
  .src-btn[data-src=entered].active{border-color:#d4b800;background:#fffdf0;}
  .src-btn[data-src=acgme].active{border-color:#e08030;background:#fff8f0;}
  .src-btn[data-src=missing].active{border-color:#d9534f;background:#fff5f5;}
  .table-wrap{overflow-x:auto;border-radius:6px;box-shadow:0 1px 4px rgba(0,0,0,0.12);}
  table{border-collapse:collapse;background:white;min-width:100%;width:max-content;}
  thead tr:first-child th{position:sticky;top:0;z-index:10;background:#1b2a4a;color:white;font-size:11px;font-weight:700;padding:6px 4px;text-align:center;white-space:nowrap;}
  thead tr:nth-child(2) th{position:sticky;top:28px;z-index:9;background:#2c3e6b;color:#cdd5e0;font-size:10px;font-weight:600;padding:3px 4px;text-align:center;}
  .group-pc{border-bottom:3px solid #4a90d9;}.group-mk{border-bottom:3px solid #e74c3c;}
  .group-sbp{border-bottom:3px solid #50c878;}.group-pbl{border-bottom:3px solid #ffa500;}
  .group-prof{border-bottom:3px solid #7b68ee;}.group-ics{border-bottom:3px solid #20b2aa;}
  .th-check,.th-name,.th-coach,.th-period,.th-source{text-align:left!important;}
  .th-name{min-width:160px;}.th-coach{min-width:80px;}.th-period{min-width:90px;}
  tbody tr{border-bottom:1px solid #eef0f3;transition:opacity 0.4s;}
  tbody tr:hover{background:rgba(0,0,0,0.025);}
  .row-approved{background:#f0faf2;}.row-entered{background:#fffdf0;}
  .row-acgme{background:#fff8f0;}.row-missing{background:#fff5f5;}
  .row-fading{opacity:0;transition:opacity 0.4s;}
  td{padding:5px 6px;vertical-align:middle;}
  .check-cell{text-align:center;width:32px;}
  .name-cell{font-weight:600;white-space:nowrap;min-width:160px;}
  .name-cell label{cursor:pointer;}
  .coach-cell{white-space:nowrap;color:#555;min-width:80px;}
  .period-cell{white-space:nowrap;color:#444;font-size:11px;min-width:90px;}
  .source-cell{white-space:nowrap;min-width:120px;}
  .ms-cell{text-align:center;font-size:13px;font-weight:700;width:28px;min-width:28px;padding:5px 2px;color:#1b2a4a;}
  .ms-empty{color:#bbb;font-weight:400;}
  td.group-pc  {background:#ddeeff;}
  td.group-mk  {background:#fde0de;}
  td.group-sbp {background:#d6f5e3;}
  td.group-pbl {background:#fff0cc;}
  td.group-prof{background:#ede8ff;}
  td.group-ics {background:#d0f5f2;}
  /* left border at start of each group */
  td.group-pc:first-of-type,
  th.group-pc,th.group-mk,th.group-sbp,th.group-pbl,th.group-prof,th.group-ics{border-left:2px solid #c0c8d8;}
  td.group-mk:nth-child(7),td.group-sbp:nth-child(10),
  td.group-pbl:nth-child(13),td.group-prof:nth-child(15),td.group-ics:nth-child(19){border-left:2px solid #c0c8d8;}
  .badge{display:inline-block;padding:2px 7px;border-radius:10px;font-size:10px;font-weight:700;white-space:nowrap;border:1px solid transparent;}
  .badge-approved{background:var(--approved-bg);color:var(--approved-text);border-color:var(--approved-border);}
  .badge-entered{background:var(--entered-bg);color:var(--entered-text);border-color:var(--entered-border);}
  .badge-acgme{background:var(--acgme-bg);color:var(--acgme-text);border-color:var(--acgme-border);}
  .badge-missing{background:var(--missing-bg);color:var(--missing-text);border-color:var(--missing-border);}
  .hidden-row{display:none;}
  @media print{
    body{background:white;padding:8px;font-size:11px;}
    .controls,.legend{display:none;}
    .row-done{opacity:1;}.row-done .name-cell label{text-decoration:none;}
    thead tr:first-child th,thead tr:nth-child(2) th{position:static;}
  }
</style>'

js <- paste0(
'<script>
const SK="', storage_key, '";
function gsd(){try{return JSON.parse(localStorage.getItem(SK)||"{}");}catch(e){return{};}}
function ssd(m){try{localStorage.setItem(SK,JSON.stringify(m));}catch(e){}}
function udc(){document.getElementById("done-count").textContent="Done: "+document.querySelectorAll(".done-check:checked").length;}
function toggleDone(cb,rid){
  var row=cb.closest("tr");
  var m=gsd();m[rid]=cb.checked;ssd(m);udc();
  if(cb.checked){
    row.classList.add("row-fading");
    setTimeout(function(){row.classList.add("hidden-row");row.classList.remove("row-fading");},420);
  } else {
    row.classList.remove("hidden-row","row-fading");
  }
}
function clearAll(){
  document.querySelectorAll(".done-check").forEach(function(cb){
    cb.checked=false;
    cb.closest("tr").classList.remove("row-done","hidden-row","row-fading");
  });
  ssd({});udc();
}
function activeSrcs(){
  var srcs=[];
  document.querySelectorAll(".src-btn.active").forEach(function(b){srcs.push(b.dataset.src);});
  return srcs;
}
function toggleSrc(btn){
  btn.classList.toggle("active");
  filterRows();
}
function filterRows(){
  var q=document.getElementById("search-box").value.toLowerCase();
  var srcs=activeSrcs();
  document.querySelectorAll("#ms-table tbody tr").forEach(function(r){
    var cb=r.querySelector(".done-check");
    if(cb&&cb.checked){r.classList.add("hidden-row");return;}
    var hide=false;
    var src=r.dataset.src||"";
    if(srcs.length>0&&!srcs.includes(src))hide=true;
    if(q&&!r.textContent.toLowerCase().includes(q))hide=true;
    r.classList.toggle("hidden-row",hide);
  });
}
(function(){
  var m=gsd();
  Object.entries(m).forEach(function(e){
    var cb=document.getElementById("chk_"+e[0]);
    if(cb&&e[1]){cb.checked=true;cb.closest("tr").classList.add("hidden-row");}
  });
  udc();
})();
</script>')

con <- file(OUTPUT_FILE, "w", encoding = "UTF-8")
writeLines(c(
  '<!DOCTYPE html><html lang="en"><head>',
  '<meta charset="UTF-8">',
  '<meta name="viewport" content="width=device-width, initial-scale=1.0">',
  '<title>ACGME Milestone Submission Checklist</title>',
  css,
  '</head><body>',
  '<h1>ACGME Milestone Submission Checklist</h1>',
  paste0('<p class="meta">Generated ', generated_at, ' &nbsp;&middot;&nbsp; ', n_total, ' residents</p>'),
  '<div class="summary-bar">',
  paste0('  <span class="summary-item s-total">Total: ', n_total, '</span>'),
  '  <span class="summary-item s-done" id="done-count">Done: 0</span>',
  paste0('  <span class="summary-item s-approved">&#10003; CCC Approved: ', n_approved, '</span>'),
  paste0('  <span class="summary-item s-entered">Entered: ', n_entered, '</span>'),
  paste0('  <span class="summary-item s-acgme">ACGME Prior: ', n_acgme, '</span>'),
  paste0('  <span class="summary-item s-missing">&#9888; Missing: ', n_missing, '</span>'),
  '</div>',
  '<div class="legend">',
  '  <strong style="font-size:11px;color:#555;">Row color:</strong>',
  '  <span class="legend-item"><span class="legend-swatch" style="background:#f0faf2;border-color:#c3e6cb;"></span>CCC Approved</span>',
  '  <span class="legend-item"><span class="legend-swatch" style="background:#fffdf0;border-color:#ffeaa7;"></span>Entered (pending)</span>',
  '  <span class="legend-item"><span class="legend-swatch" style="background:#fff8f0;border-color:#f5c98a;"></span>ACGME prior period</span>',
  '  <span class="legend-item"><span class="legend-swatch" style="background:#fff5f5;border-color:#f5c6cb;"></span>Missing &mdash; needs data</span>',
  '</div>',
  '<div class="controls">',
  '  <button onclick="clearAll()">&#9744; Uncheck All</button>',
  '  <button onclick="window.print()">&#128438; Print</button>',
  '  <span style="font-size:11px;color:#666;margin-left:4px;">Show:</span>',
  '  <button class="src-btn active" data-src="approved" onclick="toggleSrc(this)">&#10003; CCC Approved</button>',
  '  <button class="src-btn active" data-src="entered"  onclick="toggleSrc(this)">Entered</button>',
  '  <button class="src-btn active" data-src="acgme"    onclick="toggleSrc(this)">ACGME Prior</button>',
  '  <button class="src-btn active" data-src="missing"  onclick="toggleSrc(this)">&#9888; Missing</button>',
  '  <input type="text" id="search-box" placeholder="Filter by name or coach..." oninput="filterRows()">',
  '</div>',
  '<div class="table-wrap"><table id="ms-table"><thead>',
  paste0('<tr><th class="th-check" rowspan="2">&#10003;</th>',
         '<th class="th-name" rowspan="2">Resident</th>',
         '<th class="th-coach" rowspan="2">Coach</th>',
         '<th class="th-period" rowspan="2">Period</th>',
         '<th class="th-source" rowspan="2">Source</th>',
         group_headers, '</tr>'),
  paste0('<tr>', sub_headers, '</tr>'),
  '</thead><tbody>',
  rows_html,
  '</tbody></table></div>',
  js,
  '</body></html>'
), con = con)
close(con)

message(sprintf("=== Done! Wrote %s ===", OUTPUT_FILE))
message(sprintf("  %d approved | %d entered | %d ACGME fallback | %d missing",
                n_approved, n_entered, n_acgme, n_missing))
