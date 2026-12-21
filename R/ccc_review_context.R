# =============================================================================
# ccc_review_context.R — what the coach entered, for the CCC
#
# The CCC reviews the ILP and milestones after the coach and second reviewer.
# ccc_coach_review_ui() lays out the coach's review for the period. It fills the
# left column of the ILP section, beside the CCC ILP box:
#   1. One card per ILP goal: the resident's goal and plan, then the coach's
#      note on it (coach_goal_*; older reviews: the single coach_mile_goal
#      comment, shown once under the cards).
#   2. The Finalized ILP (coach_ilp_final).
#   3. Last period's goals and whether the resident met them (collapsed).
#   4. The coach's notes from the Evaluation & ILP form and the Touch-base
#      (including the ILP check-in and its date).
# =============================================================================

.CCC_GOAL_FIELDS <- c(pcmk = "coach_goal_pcmk", sbppbl = "coach_goal_sbppbl", profics = "coach_goal_profics")
.CCC_GOAL_TAGS   <- c(pcmk = "PC/MK", sbppbl = "SBP/PBLI", profics = "PROF/ICS")

.ccc_txt <- function(row, f) {
  if (is.null(row) || !is.data.frame(row) || nrow(row) == 0 || !f %in% names(row)) return("")
  v <- row[[f]][1]
  if (is.null(v) || is.na(v)) "" else trimws(as.character(v))
}

# One period's ilp row. get_form_data_for_period() has no ilp case, so filter
# on year_resident here (label, or raw code as a fallback).
ccc_ilp_row <- function(all_forms, rid, period_name) {
  d <- all_forms$ilp
  if (is.null(d) || nrow(d) == 0 || is.na(period_name)) return(NULL)
  d <- d[as.character(d$record_id) == as.character(rid), , drop = FALSE]
  if ("redcap_repeat_instrument" %in% names(d))
    d <- d[!is.na(d$redcap_repeat_instrument) & d$redcap_repeat_instrument == "ilp", , drop = FALSE]
  if (nrow(d) == 0 || !"year_resident" %in% names(d)) return(NULL)
  codes <- c("Mid Intern" = "1", "End Intern" = "2", "Mid PGY2" = "3", "End PGY2" = "4",
             "Mid PGY3" = "5", "Graduating" = "6", "Entering Residency" = "7")
  yr <- as.character(d$year_resident)
  hit <- !is.na(yr) & (yr == period_name | yr == unname(codes[period_name]))
  if (!any(hit)) return(NULL)
  d[hit, , drop = FALSE][1, , drop = FALSE]
}

.CCC_GOAL_NAMES  <- c(pcmk    = "Patient Care / Medical Knowledge",
                      sbppbl  = "Systems-Based / Practice-Based Learning",
                      profics = "Professionalism / Interpersonal Communication")

# One domain's goal from an ilp row, or NULL when none was set. Uses gmed's own
# (unexported) field map and labels so the wording matches the coach app.
.ccc_goal <- function(ilp_row, dom, dd = NULL) {
  f    <- gmed:::.ilp_domain_fields(dom)
  code <- .ccc_txt(ilp_row, f$goal)
  if (!nzchar(code)) return(NULL)
  list(label = gmed:::.ilp_subcomp_label(dom, code),
       level = gmed:::.ilp_level_text(dom, code, .ccc_txt(ilp_row, f$level), dd,
                                      .ccc_txt(ilp_row, f$row)),
       how   = .ccc_txt(ilp_row, f$how))
}

ccc_coach_review_ui <- function(coach_row, cur_ilp, prev_ilp, data_dict = NULL) {
  dd <- if (is.data.frame(data_dict)) data_dict else NULL
  has_review <- is.data.frame(coach_row) && nrow(coach_row) > 0
  muted <- "font-size:0.78rem; font-weight:700; text-transform:uppercase; letter-spacing:.04em; color:var(--roundsui-ink-muted);"

  block <- function(label, txt) {
    if (!nzchar(txt)) return(NULL)
    div(class = "mb-2",
        div(style = muted, label),
        div(style = "font-size:0.92rem; white-space:pre-wrap; line-height:1.45;", txt))
  }

  # ---- 1. Goals + per-goal coach notes ----
  have_new <- any(vapply(.CCC_GOAL_FIELDS, function(f) nzchar(.ccc_txt(coach_row, f)), logical(1)))
  old_goal <- if (!have_new) .ccc_txt(coach_row, "coach_mile_goal") else ""
  goals <- if (is.data.frame(cur_ilp) && nrow(cur_ilp) > 0) {
    lapply(names(.CCC_GOAL_FIELDS), function(dom) {
      g    <- .ccc_goal(cur_ilp, dom, dd)
      note <- .ccc_txt(coach_row, .CCC_GOAL_FIELDS[[dom]])
      div(
        class = "mb-3",
        style = "border:1px solid var(--roundsui-border); border-radius:8px; overflow:hidden; background:var(--roundsui-surface);",
        div(class = "px-3 py-2",
            style = "background:var(--roundsui-accent-tint, #EAEFFC); font-weight:700;",
            .CCC_GOAL_NAMES[[dom]]),
        div(
          class = "p-3",
          if (is.null(g)) tags$em(class = "text-muted", "No goal set for this period.")
          else tagList(
            div(style = "font-size:1.05rem; font-weight:600;", g$label),
            div(class = "mb-2", style = "font-size:0.92rem;", tags$strong("Target: "), g$level),
            block("Resident's plan", g$how))
        ),
        if (have_new) div(
          class = "px-3 py-2",
          style = "border-top:1px solid var(--roundsui-border); border-left:4px solid var(--roundsui-accent); background:var(--roundsui-surface-2);",
          div(style = muted, "Coach's plan"),
          if (nzchar(note)) div(style = "white-space:pre-wrap; font-size:0.95rem;", note)
          else tags$em(class = "text-muted", "None written."))
      )
    })
  } else {
    div(class = "text-muted fst-italic mb-3", "No ILP goals on file for this period.")
  }

  # ---- Last period's goals and whether they were met (collapsed) ----
  prev_goals <- Filter(Negate(is.null), lapply(names(.CCC_GOAL_FIELDS), function(dom) {
    g <- .ccc_goal(prev_ilp, dom, dd)
    if (is.null(g)) return(NULL)
    f   <- gmed:::.ilp_domain_fields(dom)
    ans <- tolower(.ccc_txt(cur_ilp, f$prior))
    met <- ans %in% c("1", "yes")
    why <- .ccc_txt(cur_ilp, if (met) f$review_yes else f$review_no)
    div(class = "mb-3",
        div(style = muted, .CCC_GOAL_TAGS[[dom]]),
        div(style = "font-weight:600;", g$label),
        div(style = "font-size:0.92rem;", tags$strong("Target: "), g$level),
        div(style = "font-size:0.92rem;", tags$strong("Met? "),
            if (ans %in% c("", "na")) "Resident has not answered yet" else if (met) "Yes" else "No"),
        block("Resident's reflection", why))
  }))

  # ---- Finalized ILP, then the coach's other notes ----
  touch_date <- .ccc_txt(coach_row, "coach_touch_date")
  eval_notes <- list(
    block("Assessments", .ccc_txt(coach_row, "coach_evaluations")),
    block("Plus / delta reflections", .ccc_txt(coach_row, "coach_p_d_comments")),
    block("Learning topics & styles", .ccc_txt(coach_row, "coach_ls_and_topic")),
    block("Boards & ITE", .ccc_txt(coach_row, "coach_step_board"))
  )
  touch_notes <- list(
    block(paste0("ILP check-in", if (nzchar(touch_date)) paste0(" (", touch_date, ")")),
          .ccc_txt(coach_row, "coach_ilp_checkin")),
    block("Wellness", .ccc_txt(coach_row, "coach_wellness")),
    block("Scholarship", .ccc_txt(coach_row, "coach_scholarship")),
    block("Career", .ccc_txt(coach_row, "coach_career"))
  )
  eval_notes  <- Filter(Negate(is.null), eval_notes)
  touch_notes <- Filter(Negate(is.null), touch_notes)
  ilp_final <- .ccc_txt(coach_row, "coach_ilp_final")

  tagList(
    h5("ILP Goals and Coach's Plan", style = "margin-top:4px;"),
    goals,
    if (nzchar(old_goal))
      div(class = "mb-3 p-3",
          style = "border:1px solid var(--roundsui-border); border-left:4px solid var(--roundsui-accent); border-radius:6px;",
          block("Coach's plan for the goals", old_goal)),
    if (!has_review)
      div(class = "text-muted fst-italic mb-2", icon("info-circle"), " No coach review saved for this period yet.")
    else tagList(
      div(class = "mb-3 p-3",
          style = "background:var(--roundsui-surface-2); border-left:4px solid var(--roundsui-accent); border-radius:6px;",
          div(style = muted, "Coach's Finalized ILP"),
          if (nzchar(ilp_final)) div(style = "white-space:pre-wrap; font-size:0.95rem; margin-top:4px;", ilp_final)
          else tags$em(class = "text-muted", "Not written yet."))
    ),
    if (length(prev_goals)) tags$details(
      class = "mb-3",
      tags$summary(style = "cursor:pointer; font-weight:600; margin-bottom:6px;",
                   "Last period's goals"),
      prev_goals),
    if (has_review) tagList(
      tags$details(
        open = NA,
        tags$summary(style = "cursor:pointer; font-weight:600; margin-bottom:6px;",
                     "Coach's notes from the review"),
        div(class = "row g-3",
            div(class = "col-md-6",
                div(style = paste(muted, "margin-bottom:4px;"), "Evaluation & ILP"),
                if (length(eval_notes)) eval_notes else tags$em(class = "text-muted", "No notes.")),
            div(class = "col-md-6",
                div(style = paste(muted, "margin-bottom:4px;"), "Touch-base"),
                if (length(touch_notes)) touch_notes else tags$em(class = "text-muted", "No touch-base yet.")))
      )
    )
  )
}
