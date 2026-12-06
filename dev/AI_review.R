# AI review of evaluations: database -> reviewer -> assignments -> batch
# review -> fixes -> summary. Run it block by block in an interactive session;
# nothing is ever started over, so any block can be rerun safely.
#
# See ?llm_batch_review, ?llm_review_fix and ?llm_batch_discard for details.

suppressMessages(pkgload::load_all(here::here(), quiet = TRUE))

# ARGUMENTS
# *********
db_path <- "local/narrate.db" # e.g. a copy in local/ for testing
rubric_id <- 5L
model <- "gpt-6-luna"

# The API key is read from the HUIT_API_NARRATE env var or keyring entry,
# PushOver notifications need a PUSHOVER_API keyring entry (see
# ?batch_status_notify)

# 1. DATABASE
# ***********
# New database or new raw data: run dev/import_data.R first (creates the
# database from inst/narrate.sql if needed and imports the evaluations).
# The rubric and its prompts must exist (see R/rubric.R, e.g.
# rubric_link_prompts()).

conn <- dbGetConn(db_path)

# 2. AI REVIEWER
# **************
# One AI reviewer per model, created once
reviewer_id <- tbl(conn, "reviewer") |>
  filter(model == local(model), human == 0) |>
  pull(id)
if (length(reviewer_id) == 0) {
  reviewer_id <- dbReviewerAI(conn, model = model)$id
}

# 3. ASSIGNMENTS
# **************
# Assign every formative evaluation (summary_flg = 0) not yet assigned to this
# reviewer under this rubric. Change the filter to review a different set.
eval_ids <- tbl(conn, "evaluation") |>
  filter(summary_flg == 0) |>
  pull(id)
assigned <- tbl(conn, "review_assignment") |>
  filter(reviewer_id == local(reviewer_id), rubric_id == local(rubric_id)) |>
  pull(evaluation_id)
new_evals <- setdiff(eval_ids, assigned)
length(new_evals)

if (length(new_evals) > 0) {
  dbReviewAssignment(
    conn,
    reviewer_id = reviewer_id,
    evaluation_id = new_evals,
    rubric_id = rubric_id,
    redacted = TRUE,
    include_questions = TRUE
  )
}

dbFinish(conn) # the functions below open their own connection

# 4. BATCH REVIEW
# ***************
# Rounds: extraction batch -> fixes -> scoring batch -> fixes. Each "run"
# processes finished batches and, once none are open, submits the next step
# (a PushOver notification arrives when a batch settles: run it again then).
# It stops when reviews need a fix first (section 5); "force" submits anyway.
# A batch that expired or failed (e.g. ran past the 24h window) marks its
# reviews -3x4 (e.g. -334); section 5 saves the results that came back.
# Outside R: Rscript dev/ai_dev/run_rubric5_batch.R run

llm_batch_review(db_path, "status", rubric_id = rubric_id, model = model)
llm_batch_review(db_path, "run", rubric_id = rubric_id, model = model)
# llm_batch_run_live(db_path, 39)
# llm_batch_review(db_path, "force", rubric_id = rubric_id, model = model)

# 5. FIXES
# ********
# Failed (-311 / -331), truncated (-312 / -332) or conflicted (-313) reviews.
# "live" takes each all the way to scored (best for a handful); "batch" submits
# the next step as a batch, processed by the next llm_batch_review("run").
# Reviews in an expired / failed batch (-314 / -324 / -334 / -344): "live" or
# "batch" first saves the results that came back (failures get an error code:
# run the fix again for those) and resets the ones that did not run to where
# their step started (e.g. 311), for the next llm_batch_review("run").
# Reviews at a "gave up" status (-319 / -329 / -339) need a human.

llm_review_fix(db_path, "list", rubric_id = rubric_id, model = model)
llm_review_fix(db_path, "live", rubric_id = rubric_id, model = model)
# llm_review_fix(db_path, "batch", rubric_id = rubric_id, model = model)
# Only some statuses, e.g. the conflicts:
# llm_review_fix(db_path, "live", rubric_id = rubric_id, model = model, status = 6)

# Drop an open batch (e.g. to handle a few of its reviews live instead); its
# reviews go back to where they were submitted from
# llm_batch_discard(db_path, batch_id = <batch table id>)

# Run a (small) batch live instead: its reviews without a result go from
# where the batch's step started to scored. Refuses while the batch is running
# unless cancel_running = TRUE; saves the results of an expired batch first
# llm_batch_run_live(db_path, batch_id = <batch table id>)
# llm_batch_run_live(db_path, batch_id = <batch table id>, cancel_running = TRUE)

# 6. SUMMARY
# **********
# Progress per rubric and model (new / in progress / completed / failed)
review_status(db_path, rubric_id = rubric_id, model = model)

# Uses review_scores() (R/analysis.R), matching the ANALYSIS tab's quality
# score
conn <- dbGetConn(db_path)

review_ids_complete <- tbl(conn, "review_assignment") |>
  inner_join(
    tbl(conn, "reviewer") |>
      filter(model == local(model)) |>
      select(reviewer_id = id),
    by = "reviewer_id"
  ) |>
  filter(
    rubric_id == local(rubric_id),
    statusCode == local(ra_status[["completed"]])
  ) |>
  pull(id)

eval_length <- tbl(conn, "review_assignment") |>
  filter(id %in% local(review_ids_complete)) |>
  select(review_id = id, evaluation_id) |>
  left_join(
    tbl(conn, "answer") |>
      group_by(evaluation_id) |>
      summarise(nchar = sum(nchar(answer_txt_redacted))),
    by = "evaluation_id"
  ) |>
  collect()

review_scores(conn, review_ids_complete) |>
  mutate(score = coverage + avg_specificity + utility) |>
  left_join(eval_length, by = "review_id") |>
  arrange(desc(score))

dbFinish(conn)
