# =============================================================================
# ccc_review_context.R — what the coach entered, for the CCC
#
# The CCC reviews the ILP and milestones after the coach and second reviewer.
# ccc_coach_review_ui() lays out the coach's review for the period:
#   1. The three ILP goals (last period | this period, gmed cards), each with
#      the coach's note on that goal (coach_goal_*; older reviews: the single
#      coach_mile_goal comment).
#   2. The Finalized ILP (coach_ilp_final).
#   3. The coach's notes from the Evaluation & ILP form and the Touch-base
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
      note <- .ccc_txt(coach_row, .CCC_GOAL_FIELDS[[dom]])
      div(
        class = "mb-4",
        gmed::ilp_compare_row_ui(dom, prev_ilp = prev_ilp, cur_ilp = cur_ilp, data_dict = dd),
        if (have_new) div(
          style = paste("margin-top:-1.5rem; padding:10px 14px;",
                        "border:1px solid var(--roundsui-border); border-top:none;",
                        "border-left:4px solid var(--roundsui-accent);",
                        "border-radius:0 0 8px 8px; background:var(--roundsui-surface);"),
          tags$strong(paste0("Coach note on the ", .CCC_GOAL_TAGS[[dom]], " goal: ")),
          if (nzchar(note)) div(style = "white-space:pre-wrap;", note)
          else tags$em(class = "text-muted", "none written"))
      )
    })
  } else {
    div(class = "text-muted fst-italic mb-3", "No ILP goals on file for this period.")
  }

  # ---- 2-3. Finalized ILP, then the coach's other notes ----
  touch_date <- .ccc_txt(coach_row, "coach_touch_date")
  eval_notes <- list(
    block("Assessments", .ccc_txt(coach_row, "coach_evaluations")),
    block("Plus / delta reflections", .ccc_txt(coach_row, "coach_p_d_comments")),
    block("Learning topics & styles", .ccc_txt(coach_row, "coach_ls_and_topic")),
    block("Boards & ITE", .ccc_txt(coach_row, "coach_step_board")),
    block("Comments on goals (earlier review format)", old_goal)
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
    h5("Coach Review: ILP Goals", style = "margin-top:4px;"),
    goals,
    if (!has_review)
      div(class = "text-muted fst-italic mb-2", icon("info-circle"), " No coach review saved for this period yet.")
    else tagList(
      div(class = "mb-3 p-3",
          style = "background:var(--roundsui-surface-2); border-left:4px solid var(--roundsui-accent); border-radius:6px;",
          div(style = muted, "Coach's Finalized ILP"),
          if (nzchar(ilp_final)) div(style = "white-space:pre-wrap; font-size:0.95rem; margin-top:4px;", ilp_final)
          else tags$em(class = "text-muted", "Not written yet.")),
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
