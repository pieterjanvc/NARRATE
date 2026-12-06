# ─── Review assignment status codes ──────────────────────────────────────────
# Single source of truth for review_assignment.statusCode. Positive = success /
# progress, negative = issue, 0 = new. Ranges:
#   -100 .. 100     general (human and AI)
#   +/- 200 .. 299  human review
#   +/- 300 .. 399  AI review: tens digit = step (1 extraction, 2 conflict
#                   resolution, 3 scoring, 4 re-anchor), last digit = outcome
#                   (0 batch submitted, 1 done / failed, 2 truncated,
#                   3 conflict, 4 batch expired / failed - results not
#                   processed yet, 9 gave up - needs a human)
# The status_codes table holds the same codes with descriptions (seeded by
# inst/narrate.sql, or dbMigrateReviewStatus() for an older database).

#' Review assignment status codes
#'
#' Named integer vector of all review_assignment.statusCode values; use these
#' names instead of hard-coded numbers. See status_codes(conn,
#' "review_assignment") for descriptions.
#'
#' @export
ra_status <- c(
  new = 0L,
  completed = 1L,
  flagged = -1L,
  in_progress = 201L,
  extract_submitted = 310L,
  extracted = 311L,
  extract_failed = -311L,
  extract_truncated = -312L,
  extract_conflict = -313L,
  extract_expired = -314L,
  extract_gave_up = -319L,
  resolve_submitted = 320L,
  resolve_expired = -324L,
  resolve_gave_up = -329L,
  score_submitted = 330L,
  score_failed = -331L,
  score_truncated = -332L,
  score_expired = -334L,
  score_gave_up = -339L,
  reanchor_submitted = 340L,
  reanchor_expired = -344L
)

# AI issues llm_review_fix() handles (block llm_batch_review(action = "run")),
# including reviews of a batch that expired or failed (saved / reset)
ra_fixable <- ra_status[c(
  "extract_failed", "extract_truncated", "extract_conflict", "extract_expired",
  "resolve_expired", "score_failed", "score_truncated", "score_expired",
  "reanchor_expired"
)]

# AI issues that ran out of attempts: need a human, never block a run
ra_gave_up <- ra_status[c("extract_gave_up", "resolve_gave_up", "score_gave_up")]

# Status while a review is held by an open batch, per step
ra_submitted <- c(
  extract = ra_status[["extract_submitted"]],
  resolve = ra_status[["resolve_submitted"]],
  score = ra_status[["score_submitted"]],
  reanchor = ra_status[["reanchor_submitted"]]
)

# Status of a review held by a batch that expired or failed, per step.
# llm_review_fix() saves the results that came back and resets the rest to
# where their step started (ra_presubmit)
ra_expired <- c(
  extract = ra_status[["extract_expired"]],
  resolve = ra_status[["resolve_expired"]],
  score = ra_status[["score_expired"]],
  reanchor = ra_status[["reanchor_expired"]]
)

# Status a step is submitted from: where a review returns to when its batch
# is dropped (failed, expired or discarded)
ra_presubmit <- c(
  extract = ra_status[["new"]],
  resolve = ra_status[["extract_conflict"]],
  score = ra_status[["extracted"]],
  reanchor = ra_status[["completed"]]
)

#' Default number of tries per AI step
#'
#' Counts every try of a step (batch or live, the first one included) for a
#' review; once reached, a review that still fails goes to the step's "gave
#' up" status (-319, -329, -339) for a human to look at.
#'
#' @export
llm_max_attempts <- 3L

# Rows for the status_codes table (review_assignment)
ra_status_table <- data.frame(
  code = unname(ra_status),
  description = c(
    "New",
    "Completed",
    "Completed with flag",
    "In progress",
    "Extraction submitted",
    "Extracted",
    "Extraction failed",
    "Extraction truncated",
    "Extraction conflict",
    "Extraction batch expired",
    "Extraction gave up",
    "Conflict resolution submitted",
    "Conflict resolution batch expired",
    "Conflict resolution gave up",
    "Scoring submitted",
    "Scoring failed",
    "Scoring truncated",
    "Scoring batch expired",
    "Scoring gave up",
    "Re-anchor submitted",
    "Re-anchor batch expired"
  ),
  note = c(
    "Assigned, not started",
    "Human review submitted, or AI review scored",
    "Human review submitted with a flag",
    "Human reviewer started",
    "AI: extraction batch open",
    "AI: extraction done without rule-2 conflicts, ready to score",
    "AI: extraction call or parse failed; fix with llm_review_fix()",
    "AI: extraction output hit max_output_tokens; fix with llm_review_fix()",
    "AI: rule-2 (one competency per quote) conflict found; fix with llm_review_fix()",
    "AI: extraction batch expired or failed; llm_review_fix() saves the result if one came back, else resets the step",
    "AI: extraction failed llm_max_attempts times; needs a human",
    "AI: conflict resolution batch open",
    "AI: conflict resolution batch expired or failed; llm_review_fix() saves the result if one came back, else resets the step",
    "AI: conflicts left after llm_max_attempts resolution tries; needs a human",
    "AI: scoring batch open",
    "AI: scoring call or parse failed; fix with llm_review_fix()",
    "AI: scoring output hit max_output_tokens; fix with llm_review_fix()",
    "AI: scoring batch expired or failed; llm_review_fix() saves the result if one came back, else resets the step",
    "AI: scoring failed llm_max_attempts times; needs a human",
    "AI: re-anchor batch open (afterwards: completed, extracted or conflict)",
    "AI: re-anchor batch expired or failed; llm_review_fix() saves the result if one came back, else resets the step"
  ),
  stringsAsFactors = FALSE
)

#' Migrate a database to the current review status codes
#'
#' One-off upgrade of a database created before the status code scheme in
#' ra_status (database user_version < 2). In one transaction, after a backup:
#'   - batch gets `mode` ('batch' / 'live') and `step` (extract / resolve /
#'     score / reanchor); the step of open batches is derived from their
#'     reviews, that of processed ones is left NA
#'   - batch_review gets the per-review outcome: `statusCode`, `tokens_in`,
#'     `tokens_out` (NA for history)
#'   - review_assignment.statusCode is renumbered: human 1 -> 201, 2 -> 1;
#'     AI 1 -> 310, 2 / 5 -> 1, 3 -> 311, 4 -> 330, 6 -> -313, 7 -> 320,
#'     8 -> 340, -2 -> -311, -3 -> -331, -4 -> -329, -5 -> -312, -6 -> -332
#'   - the review_assignment rows of status_codes are replaced
#' Batch status codes are unchanged, so batches running during the migration
#' (and their PushOver monitors) carry on and are processed by the new code.
#' Does nothing if the database is already migrated.
#'
#' @param db_path Path to the SQLite database
#' @param backup_dir Directory for the backup. Default = "backup" next to the
#'   database
#'
#' @returns Invisibly, TRUE if migrated, FALSE if already up to date
#' @export
dbMigrateReviewStatus <- function(
  db_path,
  backup_dir = file.path(dirname(db_path), "backup")
) {
  con <- DBI::dbConnect(RSQLite::SQLite(), db_path)
  on.exit(DBI::dbDisconnect(con))

  if (DBI::dbGetQuery(con, "PRAGMA user_version")[[1]] >= 2) {
    message("Already migrated: ", db_path)
    return(invisible(FALSE))
  }

  db_backup_once(db_path, backup_dir, "status_migration")()


  ai <- "reviewer_id IN (SELECT id FROM reviewer WHERE human = 0)"
  human <- "reviewer_id IN (SELECT id FROM reviewer WHERE human = 1)"
  sql <- c(
    "ALTER TABLE batch ADD COLUMN mode TEXT NOT NULL DEFAULT 'batch'",
    "ALTER TABLE batch ADD COLUMN step TEXT",
    "ALTER TABLE batch_review ADD COLUMN statusCode INTEGER",
    "ALTER TABLE batch_review ADD COLUMN tokens_in INTEGER",
    "ALTER TABLE batch_review ADD COLUMN tokens_out INTEGER",
    # Open batches: step from the (old) submitted status of their reviews
    "UPDATE batch SET step = (
       SELECT CASE ra.statusCode WHEN 1 THEN 'extract' WHEN 4 THEN 'score'
         WHEN 7 THEN 'resolve' WHEN 8 THEN 'reanchor' END
       FROM batch_review br JOIN review_assignment ra
         ON ra.id = br.review_assignment_id
       WHERE br.batch_id = batch.id AND ra.statusCode IN (1, 4, 7, 8)
       LIMIT 1)
     WHERE statusCode IN (1, 2, 3)",
    paste(
      "UPDATE review_assignment SET statusCode = CASE statusCode",
      "WHEN 1 THEN 310 WHEN 2 THEN 1 WHEN 3 THEN 311 WHEN 4 THEN 330",
      "WHEN 5 THEN 1 WHEN 6 THEN -313 WHEN 7 THEN 320 WHEN 8 THEN 340",
      "WHEN -2 THEN -311 WHEN -3 THEN -331 WHEN -4 THEN -329",
      "WHEN -5 THEN -312 WHEN -6 THEN -332 ELSE statusCode END WHERE", ai
    ),
    paste(
      "UPDATE review_assignment SET statusCode = CASE statusCode",
      "WHEN 1 THEN 201 WHEN 2 THEN 1 ELSE statusCode END WHERE", human
    ),
    "DELETE FROM status_codes WHERE \"table\" = 'review_assignment'"
  )

  DBI::dbWithTransaction(con, {
    for (s in sql) DBI::dbExecute(con, s)
    DBI::dbAppendTable(
      con, "status_codes",
      cbind(table = "review_assignment", ra_status_table)
    )
    DBI::dbExecute(con, "PRAGMA user_version = 2")
  })
  message("Migrated to the current review status codes: ", db_path)
  invisible(TRUE)
}

#' Summarise review progress per rubric and model
#'
#' Counts reviews by outcome, however they were run (batch or live), grouped
#' by rubric_id and model:
#'   - new: not started (0)
#'   - in_progress: started, not finished (201, and the AI steps 310, 311,
#'     320, 330, 340)
#'   - completed: completed, with or without a flag (1, -1)
#'   - failed: any other negative status: errors, expired batches and gave up
#'     (see llm_review_fix())
#'
#' @param db_path Path to the SQLite database
#' @param rubric_id Limit to these rubrics. Default = NULL (all)
#' @param model Limit to the AI reviewers of these models. Default = NULL (all)
#' @param human Also include human reviews (model = "human"). Default = FALSE
#'
#' @import dplyr
#' @returns Data frame with rubric_id, model, total, new, in_progress,
#'   completed, failed and pct_completed
#' @export
review_status <- function(db_path, rubric_id = NULL, model = NULL, human = FALSE) {
  conn <- dbGetConn(db_path)
  on.exit(dbFinish(conn))
  # Arguments share their names with columns: copy them first
  models <- if (!is.null(model)) c(model, if (human) "human")
  rubrics <- rubric_id
  with_human <- human

  reviewers <- tbl(conn, "reviewer") |>
    select(reviewer_id = id, human, model) |>
    collect() |>
    mutate(model = if_else(human == 1, "human", model))
  if (!with_human) reviewers <- filter(reviewers, human == 0)
  if (!is.null(models)) reviewers <- filter(reviewers, model %in% models)

  reviews <- tbl(conn, "review_assignment") |>
    filter(reviewer_id %in% local(reviewers$reviewer_id))
  if (!is.null(rubrics)) reviews <- filter(reviews, rubric_id %in% local(rubrics))

  done <- unname(ra_status[c("completed", "flagged")])
  reviews |>
    select(reviewer_id, rubric_id, statusCode) |>
    collect() |>
    inner_join(select(reviewers, reviewer_id, model), by = "reviewer_id") |>
    group_by(rubric_id, model) |>
    summarise(
      total = n(),
      new = sum(statusCode == ra_status[["new"]]),
      in_progress = sum(statusCode > 0 & !statusCode %in% done),
      completed = sum(statusCode %in% done),
      failed = sum(statusCode < 0 & !statusCode %in% done),
      .groups = "drop"
    ) |>
    mutate(pct_completed = round(100 * completed / total, 1)) |>
    arrange(rubric_id, model)
}
