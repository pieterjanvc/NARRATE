# Advance the AI batch review of rubric 5 (gpt-6-luna). See ?llm_batch_review
# and ?llm_review_fix for the steps.
#
# Usage:  Rscript dev/ai_dev/run_rubric5_batch.R [status|run|force]
#
# Review assignments must exist already (dbReviewAssignment()). Every "run"
# does whatever is possible right now and quits, so rerun it (e.g. after a
# PushOver notification) to advance the pipeline. It stops when reviews need a
# fix; handle those with llm_review_fix() (see the message), then run again.

suppressMessages(pkgload::load_all(here::here(), quiet = TRUE))

args <- commandArgs(trailingOnly = TRUE)
action <- if (length(args) > 0) args[1] else "status"

llm_batch_review(
  db_path = "local/narrate.db",
  action = action,
  rubric_id = 5L,
  model = "gpt-6-luna",
  chunk_size = 700L
)

# Reviews that need a decision (failed / truncated / conflicted):
# llm_review_fix("local/narrate.db", "list", rubric_id = 5L, model = "gpt-6-luna")
# llm_review_fix("local/narrate.db", "live", rubric_id = 5L, model = "gpt-6-luna")
#
# Drop an open batch (e.g. to handle its reviews live instead):
# llm_batch_discard("local/narrate.db", batch_id = <id>)
