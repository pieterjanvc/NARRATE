# ─── Main review pipeline functions ──────────────────────────────────────────
# Primary functions for running the extraction and scoring pipeline.
# Each step has a real-time (synchronous) variant and a batch variant.
#
# Status codes: see ra_status (R/status.R). After a successful extraction
# write, dbCompExtractionCheckConflicts() checks for rule-2 ("one competency
# per quote") violations. If any are found, the review is left at
# extract_conflict (-313) instead of extracted (311), which also keeps it out
# of scoring. The resolve step (llm_comp_resolve_run() live, or
# llm_comp_resolve_batch_submit() + batch_resolve_process() batch) asks the
# LLM to pick a single winning competency per conflict and re-checks.
#
# Every try of a step is recorded in batch / batch_review (mode 'batch' or
# 'live', with its outcome), so tries are counted the same way for both
# (db_step_attempts()); db_apply_attempt_limit() moves reviews that keep
# failing to a "gave up" status (-319 / -329 / -339) for a human.
#
# The usual entry points are llm_batch_review() and llm_review_fix()
# (R/pipeline.R); the functions below are the individual steps.
#
# Batch:      llm_comp_extract_batch_submit() / _resolve_ / _score_ /
#             _reanchor_, then batch_process() once completed
# Real-time:  llm_comp_extract_run(), llm_comp_resolve_run(),
#             llm_comp_score_run(), llm_comp_reanchor_run()

# ─── Real-time ────────────────────────────────────────────────────────────────

#' Run synchronous competency extraction for a set of review assignments
#'
#' Fetches evaluation text and prompts from the database, calls llm_comp_extract()
#' for each review assignment, and writes results back immediately.
#'
#' @param conn DB connection
#' @param review_ids Integer vector of review_assignment IDs to process
#' @param model OpenAI model name. Default = llm_default_model
#' @param endpoint Gateway base URL. Default = llm_default_endpoint
#' @param max_output_tokens Output token cap, reasoning tokens included.
#'   Default = 2500. Raise it to rerun truncated reviews (-312), together
#'   with force = TRUE.
#' @param verbose Print progress messages. Default = FALSE
#' @param force Reprocess even if not new (statusCode 0). Default = FALSE
#'
#' @import dplyr
#' @importFrom sqlife tbl_update
#' @returns Data frame summarising results per review_id
#'   (review_id, statusCode, tokens_in, tokens_out): 311 extracted, -313
#'   extracted with a rule-2 conflict, -312 output hit max_output_tokens, -311
#'   failed (see ra_status)
#' @export
llm_comp_extract_run <- function(
  conn,
  review_ids,
  model = llm_default_model,
  endpoint = llm_default_endpoint,
  max_output_tokens = 2500L,
  verbose = FALSE,
  force = FALSE
) {
  review_info <- db_fetch_review_extract(conn, review_ids, force)
  if (is.null(review_info)) return(invisible(NULL))

  results <- lapply(seq_len(nrow(review_info)), function(i) {
    rid <- review_info$review_id[i]
    if (verbose) message("Processing review ", rid, "...")

    result <- llm_comp_extract(
      evaluation_text = review_info$evaluation[i],
      prompt = review_info$prompt[i],
      model = model,
      endpoint = endpoint,
      max_output_tokens = max_output_tokens
    )

    new_status <- switch(as.character(result$statusCode),
      "2" = ra_status[["extracted"]],
      "3" = ra_status[["extract_truncated"]], # hit max_output_tokens
      ra_status[["extract_failed"]]
    )

    if (result$statusCode == 2 && length(result$data) > 0) {
      write_result <- dbCompExtraction(conn, rid, result$data, commit = FALSE)
      if (!isTRUE(write_result$success)) {
        new_status <- ra_status[["extract_failed"]]
      } else if (isTRUE(dbCompExtractionCheckConflicts(conn, rid)$has_conflicts)) {
        new_status <- ra_status[["extract_conflict"]]
      }
    }

    tbl_update(
      data.frame(
        id = rid,
        statusCode = new_status,
        tokens_in = result$tokens_in,
        tokens_out = result$tokens_out,
        modified = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
      ),
      conn, "review_assignment", returnData = FALSE, commit = TRUE
    )

    data.frame(
      review_id = rid, statusCode = new_status,
      tokens_in = result$tokens_in, tokens_out = result$tokens_out
    )
  })

  results <- bind_rows(results)
  db_record_live(conn, "extract", results)
  results
}

#' Resolve rule-2 conflicts for a set of review assignments (real-time)
#'
#' For each review at extract_conflict (-313), builds a resolve prompt from its
#' conflicting quotes (build_resolve_conflicts()), asks the LLM to pick one
#' winning competency per conflict (or discard), applies the answer via
#' dbCompConflictResolve(), and re-checks. Tries again while conflicts remain,
#' until the review has had max_attempts resolution tries in total (earlier
#' batch or live tries included, see db_step_attempts()); it is then left at
#' resolve_gave_up (-329) for human review. Every try is recorded as a live
#' run (db_record_live()). Reviews not at -313 are skipped.
#'
#' @param conn DB connection
#' @param review_ids Integer vector of review_assignment IDs to process
#' @param model OpenAI model name. Default = llm_default_model
#' @param endpoint Gateway base URL. Default = llm_default_endpoint
#' @param max_attempts Resolution tries per review, in total. Default =
#'   llm_max_attempts
#' @param verbose Print progress messages. Default = FALSE
#'
#' @import dplyr
#' @importFrom sqlife tbl_update
#' @returns Data frame summarising results per review_id (review_id,
#'   statusCode, attempts, tokens_in, tokens_out), or NULL if none of the
#'   given IDs are at -313
#' @export
llm_comp_resolve_run <- function(
  conn,
  review_ids,
  model = llm_default_model,
  endpoint = llm_default_endpoint,
  max_attempts = llm_max_attempts,
  verbose = FALSE
) {
  review_info <- tbl(conn, "review_assignment") |>
    filter(
      id %in% local(review_ids),
      statusCode == local(ra_status[["extract_conflict"]])
    ) |>
    select(review_id = id, rubric_id) |>
    collect()

  if (nrow(review_info) == 0) {
    warning(
      "No review assignments at statusCode -313 (Extraction conflict) ",
      "among the given IDs."
    )
    return(invisible(NULL))
  }
  prior <- db_step_attempts(conn, review_info$review_id, "resolve")

  tries <- list() # one row per try, recorded as a live run
  results <- lapply(seq_len(nrow(review_info)), function(i) {
    rid <- review_info$review_id[i]
    rubric_id <- review_info$rubric_id[i]
    if (verbose) message("Resolving review ", rid, "...")

    prompt <- prompt_generate_resolve(conn, rubric_id)
    tokens_in_total <- 0
    tokens_out_total <- 0
    attempt <- prior[i]
    new_status <- ra_status[["extract_conflict"]]

    repeat {
      check <- dbCompExtractionCheckConflicts(conn, rid)
      if (!isTRUE(check$has_conflicts)) {
        new_status <- ra_status[["extracted"]]
        break
      }
      if (attempt >= max_attempts) {
        new_status <- ra_status[["resolve_gave_up"]]
        break
      }
      attempt <- attempt + 1L

      comp <- prompt_build_competencies(conn, rubric_id)
      built <- build_resolve_conflicts(check$conflicts, comp$comp_data, conn)

      result <- llm_comp_resolve(built$text, prompt, model = model, endpoint = endpoint)
      if (!is.na(result$tokens_in)) tokens_in_total <- tokens_in_total + result$tokens_in
      if (!is.na(result$tokens_out)) tokens_out_total <- tokens_out_total + result$tokens_out

      # An API / parse failure counts as a spent try
      if (result$statusCode == 2) {
        dbCompConflictResolve(conn, built$clusters, result$data, commit = FALSE)
      }
      remaining <- isTRUE(dbCompExtractionCheckConflicts(conn, rid)$has_conflicts)
      tries[[length(tries) + 1]] <<- data.frame(
        review_id = rid,
        statusCode = if (remaining) ra_status[["extract_conflict"]] else ra_status[["extracted"]],
        tokens_in = result$tokens_in, tokens_out = result$tokens_out
      )
    }

    tbl_update(
      data.frame(
        id = rid,
        statusCode = new_status,
        tokens_in = tokens_in_total,
        tokens_out = tokens_out_total,
        modified = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
      ),
      conn, "review_assignment", returnData = FALSE, commit = TRUE
    )

    data.frame(
      review_id = rid, statusCode = new_status, attempts = attempt,
      tokens_in = tokens_in_total, tokens_out = tokens_out_total
    )
  })

  db_record_live(conn, "resolve", bind_rows(tries))
  bind_rows(results)
}

#' Re-anchor paraphrased competency evidence for a set of reviews (real-time)
#'
#' Phase 2 of the paraphrased-quote fix (dev/paraphrase_fix_plan.md). For each
#' review at statusCode 1 (Completed) that still has
#' `competency_text` rows with no located position, builds one re-anchor
#' request (build_reanchor_items()) from the evaluation text and the unplaced
#' quotes, asks the LLM for the verbatim span each quote refers to
#' (llm_comp_reanchor()), and applies the answer via dbCompReanchorApply().
#'
#' Per review, the resulting statusCode is:
#'   - 311  if any row was re-anchored (text_match changed) and no rule-2
#'          conflict resulted - ready for re-scoring
#'   - -313 if a re-anchor introduced a rule-2 conflict - needs resolve first
#'   - 1    unchanged (nothing re-anchored, or the API call failed) - any rows
#'          the model couldn't anchor are now marked locate_status =
#'          'unlocated' for human review
#'
#' Batch equivalent: llm_comp_reanchor_batch_submit().
#'
#' @param conn DB connection
#' @param review_ids Integer vector of review_assignment IDs to process
#' @param model OpenAI model name. Default = llm_default_model
#' @param endpoint Gateway base URL. Default = llm_default_endpoint
#' @param verbose Print progress messages. Default = FALSE
#' @param force Process even if not completed (statusCode 1). Default = FALSE
#'
#' @import dplyr
#' @importFrom sqlife tbl_update
#' @returns Data frame summarising results per review (review_id, statusCode,
#'   n_items, n_reanchored, n_flagged, call_status, tokens_in, tokens_out), or
#'   NULL if none of the given IDs have anything to re-anchor
#' @export
llm_comp_reanchor_run <- function(
  conn,
  review_ids,
  model = llm_default_model,
  endpoint = llm_default_endpoint,
  verbose = FALSE,
  force = FALSE
) {
  review_info <- db_fetch_review_reanchor(conn, review_ids, force)
  if (is.null(review_info)) return(invisible(NULL))

  prompt <- paste(
    readLines(prompt_template_path("prompt_comp_reanchor.md"), warn = FALSE),
    collapse = "\n"
  )

  results <- lapply(seq_len(nrow(review_info)), function(i) {
    rid <- review_info$review_id[i]
    items <- review_info$items[[i]]
    if (verbose) {
      message("Re-anchoring review ", rid, " (", nrow(items), " items)...")
    }

    body_text <- build_reanchor_items(review_info$evaluation[i], items)
    result <- llm_comp_reanchor(body_text, prompt, model = model, endpoint = endpoint)

    applied <- NULL
    new_status <- ra_status[["completed"]]
    if (result$statusCode == 2) {
      applied <- dbCompReanchorApply(conn, rid, items, result$data, commit = TRUE)
      if (applied$summary[["n_reanchored"]] > 0) {
        new_status <- if (
          isTRUE(dbCompExtractionCheckConflicts(conn, rid)$has_conflicts)
        ) {
          ra_status[["extract_conflict"]]
        } else {
          ra_status[["extracted"]]
        }
      }
    }

    tbl_update(
      data.frame(
        id = rid,
        statusCode = new_status,
        tokens_in = result$tokens_in,
        tokens_out = result$tokens_out,
        modified = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
      ),
      conn, "review_assignment", returnData = FALSE, commit = TRUE
    )

    data.frame(
      review_id = rid,
      statusCode = new_status,
      n_items = nrow(items),
      n_reanchored = if (is.null(applied)) NA_integer_ else applied$summary[["n_reanchored"]],
      n_flagged = if (is.null(applied)) NA_integer_ else applied$summary[["n_flagged"]],
      call_status = result$statusCode,
      tokens_in = result$tokens_in,
      tokens_out = result$tokens_out
    )
  })

  results <- bind_rows(results)
  db_record_live(conn, "reanchor", results)
  results
}

#' Run synchronous competency scoring for a set of review assignments
#'
#' Fetches extracted competency texts from the database, calls llm_comp_score()
#' for each review assignment, and writes results back immediately.
#'
#' @param conn DB connection
#' @param review_ids Integer vector of review_assignment IDs to process
#' @param model OpenAI model name. Default = llm_default_model
#' @param endpoint Gateway base URL. Default = llm_default_endpoint
#' @param max_output_tokens Output token cap, reasoning tokens included.
#'   Default = 4000. Raise it to rerun truncated reviews (-332), together
#'   with force = TRUE.
#' @param verbose Print progress messages. Default = FALSE
#' @param force Reprocess even if not extracted (statusCode 311). Default = FALSE
#'
#' @import dplyr
#' @importFrom sqlife tbl_update
#' @returns Data frame summarising results per review_id
#'   (review_id, statusCode, tokens_in, tokens_out)
#' @export
llm_comp_score_run <- function(
  conn,
  review_ids,
  model = llm_default_model,
  endpoint = llm_default_endpoint,
  max_output_tokens = 4000L,
  verbose = FALSE,
  force = FALSE
) {
  review_info <- db_fetch_review_score(conn, review_ids, force)
  if (is.null(review_info)) return(invisible(NULL))

  extractions <- db_fetch_extractions(conn, review_info$review_id)
  score_maps  <- db_fetch_score_maps(conn, unique(review_info$rubric_id))

  results <- lapply(seq_len(nrow(review_info)), function(i) {
    rid      <- review_info$review_id[i]
    maps     <- score_maps[[as.character(review_info$rubric_id[i])]]
    if (verbose) message("Scoring review ", rid, "...")

    rows <- extractions[extractions$review_assignment_id == rid, ]
    extr <- lapply(
      split(rows, rows$competency_id),
      function(g) list(cIndex = g$comp_order[[1]], text = as.list(g$text_match))
    )

    result <- llm_comp_score(
      extractions = unname(extr),
      prompt = review_info$prompt[i],
      model = model,
      endpoint = endpoint,
      max_output_tokens = max_output_tokens
    )

    new_status <- switch(as.character(result$statusCode),
      "2" = ra_status[["completed"]],
      "3" = ra_status[["score_truncated"]], # hit max_output_tokens
      ra_status[["score_failed"]]
    )

    if (result$statusCode == 2) {
      db_write_score_specificity(conn, rid, result$data$competencies, commit = FALSE)
    }

    util_val <- if (result$statusCode == 2) result$data$utility else NA_integer_
    sent_val <- if (result$statusCode == 2) result$data$sentiment else NA_integer_

    tbl_update(
      data.frame(
        id = rid,
        statusCode = new_status,
        tokens_in = result$tokens_in,
        tokens_out = result$tokens_out,
        utility_score_value = util_val,
        utility_score_id = if (is.na(util_val)) NA_integer_ else
          maps$util$utility_id[maps$util$value == as.character(util_val)],
        sentiment_score_value = sent_val,
        sentiment_score_id = if (is.na(sent_val)) NA_integer_ else
          maps$sent$sentiment_id[maps$sent$value == as.character(sent_val)],
        modified = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
      ),
      conn, "review_assignment", returnData = FALSE, commit = TRUE
    )

    data.frame(
      review_id = rid, statusCode = new_status,
      tokens_in = result$tokens_in, tokens_out = result$tokens_out
    )
  })

  results <- bind_rows(results)
  db_record_live(conn, "score", results)
  results
}

#' Take reviews through the rest of the pipeline live
#'
#' Finishes each review synchronously from whatever status it is at:
#'   - new / extraction failed / truncated (0, -311, -312) are (re-)extracted
#'   - extraction conflicts (-313), incl. those the extraction just produced,
#'     get conflict resolution (llm_comp_resolve_run(), up to max_attempts
#'     tries in total)
#'   - extracted / scoring failed / truncated (311, -331, -332), incl. those
#'     the steps above just produced, are (re-)scored
#' Reviews at any other status are ignored. Used by llm_review_fix().
#'
#' @param conn DB connection
#' @param review_ids Integer vector of review_assignment IDs
#' @param model OpenAI model name. Default = llm_default_model
#' @param max_output_tokens Output token cap for extraction and scoring.
#'   Default = 8000
#' @param max_attempts Conflict resolution tries per review, in total.
#'   Default = llm_max_attempts
#' @param verbose Print progress messages. Default = TRUE
#'
#' @import dplyr
#' @returns Data frame (review_id, statusCode) with the new status of every
#'   processed review, or NULL if none were at a status it handles
#' @export
llm_comp_live_finish <- function(
  conn,
  review_ids,
  model = llm_default_model,
  max_output_tokens = 8000L,
  max_attempts = llm_max_attempts,
  verbose = TRUE
) {
  st <- ra_status
  ids_at <- function(codes) {
    tbl(conn, "review_assignment") |>
      filter(id %in% local(review_ids), statusCode %in% local(unname(codes))) |>
      pull(id)
  }

  touched <- ids_at(st[c(
    "new", "extract_failed", "extract_truncated", "extract_conflict",
    "extracted", "score_failed", "score_truncated"
  )])
  if (length(touched) == 0) return(invisible(NULL))

  to_extract <- ids_at(st[c("new", "extract_failed", "extract_truncated")])
  if (length(to_extract) > 0) {
    if (verbose) message("Live extraction: ", length(to_extract), " reviews")
    llm_comp_extract_run(
      conn, to_extract,
      model = model, max_output_tokens = max_output_tokens,
      verbose = verbose, force = TRUE
    )
  }

  to_resolve <- ids_at(st["extract_conflict"])
  if (length(to_resolve) > 0) {
    if (verbose) message("Live conflict resolution: ", length(to_resolve), " reviews")
    llm_comp_resolve_run(
      conn, to_resolve,
      model = model, max_attempts = max_attempts, verbose = verbose
    )
  }

  to_score <- ids_at(st[c("extracted", "score_failed", "score_truncated")])
  if (length(to_score) > 0) {
    if (verbose) message("Live scoring: ", length(to_score), " reviews")
    llm_comp_score_run(
      conn, to_score,
      model = model, max_output_tokens = max_output_tokens,
      verbose = verbose, force = TRUE
    )
  }

  tbl(conn, "review_assignment") |>
    filter(id %in% local(touched)) |>
    select(review_id = id, statusCode) |>
    collect()
}

# ─── Batch submit ─────────────────────────────────────────────────────────────

#' Submit a pipeline step as batches of limited size
#'
#' Splits review_ids into chunks of at most chunk_size and submits each as a
#' separate batch via llm_comp_extract_batch_submit(),
#' llm_comp_resolve_batch_submit() or llm_comp_score_batch_submit(). The
#' batches run in parallel, so a large step is not held up by one huge batch
#' and a failed / expired batch only affects its own chunk.
#'
#' @param conn DB connection
#' @param step "extract", "resolve" or "score"
#' @param review_ids Integer vector of review_assignment IDs to submit
#' @param chunk_size Max reviews per batch. Default = 700
#' @param model OpenAI model name. Default = llm_default_model
#' @param force Passed on to the submit function. Default = FALSE
#' @param notify Launch a batch_status_notify() PushOver monitor per batch.
#'   Default = FALSE
#' @param notify_max_wait Seconds after which a monitor gives up.
#'   Default = 26 hours (batches have a 24h completion window)
#' @param verbose Print progress messages. Default = TRUE
#' @param ... Passed on to the submit function (e.g. max_output_tokens for
#'   extract / score)
#'
#' @import dplyr
#' @returns Inserted batch records, one row per submitted batch (zero rows if
#'   nothing was submitted)
#' @export
llm_comp_batch_submit_chunks <- function(
  conn,
  step = c("extract", "resolve", "score"),
  review_ids,
  chunk_size = 700L,
  model = llm_default_model,
  force = FALSE,
  notify = FALSE,
  notify_max_wait = 26 * 3600,
  verbose = TRUE,
  ...
) {
  step <- match.arg(step)
  submit_fun <- switch(step,
    extract = llm_comp_extract_batch_submit,
    resolve = llm_comp_resolve_batch_submit,
    score = llm_comp_score_batch_submit
  )

  chunks <- split(sort(review_ids), ceiling(seq_along(review_ids) / chunk_size))
  batches <- lapply(chunks, function(chunk) {
    b <- submit_fun(conn, chunk, model = model, verbose = verbose, force = force, ...)
    if (is.null(b)) return(NULL)
    if (notify) batch_status_notify(b$id, conn@dbname, max_wait = notify_max_wait)
    if (verbose) {
      message(sprintf("%s batch %d submitted (%d reviews)", step, b$id, length(chunk)))
    }
    b
  })

  bind_rows(batches)
}

#' Submit a batch competency extraction job
#'
#' Builds and uploads a batch of extraction requests for a set of review
#' assignments, creates the batch job, and records it in the database.
#'
#' @param conn DB connection
#' @param review_ids Integer vector of review_assignment IDs to process
#' @param model OpenAI model name. Default = llm_default_model
#' @param endpoint Gateway base URL. Default = llm_default_endpoint
#' @param api_key API key. Default = HUIT_API_NARRATE env var
#' @param max_output_tokens Output token cap, reasoning tokens included.
#'   Default = 2500. Truncated reviews end up at statusCode -5.
#' @param verbose Print progress messages. Default = FALSE
#' @param force Resubmit even if already in-progress or completed. Default = FALSE
#'
#' @returns Inserted batch record data frame
#' @export
llm_comp_extract_batch_submit <- function(
  conn,
  review_ids,
  model = llm_default_model,
  endpoint = llm_default_endpoint,
  api_key = Sys.getenv("HUIT_API_NARRATE"),
  max_output_tokens = 2500L,
  verbose = FALSE,
  force = FALSE
) {
  review_info <- db_fetch_review_extract(conn, review_ids, force)
  if (is.null(review_info)) return(invisible(NULL))

  requests <- setNames(
    lapply(seq_len(nrow(review_info)), function(i) {
      llm_build_extract_body(
        review_info$evaluation[i], review_info$prompt[i], max_output_tokens
      )
    }),
    paste0("review-", review_info$review_id)
  )

  if (verbose) message("Uploading ", length(requests), " requests...")
  file_input_id <- llm_batch_upload(
    llm_batch_build_jsonl(requests, model), endpoint, api_key
  )

  if (verbose) message("Creating batch job...")
  batch_id <- llm_batch_create(file_input_id, endpoint, api_key)

  db_record_batch(conn, file_input_id, batch_id, review_info$review_id, step = "extract")
}

#' Submit a batch competency scoring job
#'
#' Fetches extracted competency texts from the database, builds and uploads a
#' batch of scoring requests, creates the batch job, and records it.
#'
#' @param conn DB connection
#' @param review_ids Integer vector of review_assignment IDs to process
#' @param model OpenAI model name. Default = llm_default_model
#' @param endpoint Gateway base URL. Default = llm_default_endpoint
#' @param api_key API key. Default = HUIT_API_NARRATE env var
#' @param max_output_tokens Output token cap, reasoning tokens included.
#'   Default = 4000. Truncated reviews end up at statusCode -6.
#' @param verbose Print progress messages. Default = FALSE
#' @param force Resubmit even if already scored. Default = FALSE
#'
#' @returns Inserted batch record data frame
#' @export
llm_comp_score_batch_submit <- function(
  conn,
  review_ids,
  model = llm_default_model,
  endpoint = llm_default_endpoint,
  api_key = Sys.getenv("HUIT_API_NARRATE"),
  max_output_tokens = 4000L,
  verbose = FALSE,
  force = FALSE
) {
  review_info <- db_fetch_review_score(conn, review_ids, force)
  if (is.null(review_info)) return(invisible(NULL))

  extractions <- db_fetch_extractions(conn, review_info$review_id)

  requests <- setNames(
    lapply(review_info$review_id, function(rid) {
      rows <- extractions[extractions$review_assignment_id == rid, ]
      extr <- lapply(
        split(rows, rows$competency_id),
        function(g) list(cIndex = g$comp_order[[1]], text = as.list(g$text_match))
      )
      llm_build_score_body(
        unname(extr),
        review_info$prompt[review_info$review_id == rid],
        max_output_tokens
      )
    }),
    paste0("review-", review_info$review_id)
  )

  if (verbose) message("Uploading ", length(requests), " requests...")
  file_input_id <- llm_batch_upload(
    llm_batch_build_jsonl(requests, model), endpoint, api_key
  )

  if (verbose) message("Creating batch job...")
  batch_id <- llm_batch_create(file_input_id, endpoint, api_key)

  db_record_batch(conn, file_input_id, batch_id, review_info$review_id, step = "score")
}

#' Submit a batch rule-2 conflict-resolution job
#'
#' Batch equivalent of llm_comp_resolve_run(), for when conflict volume is too
#' high to resolve one-by-one in real time. For each review currently at
#' statusCode -313 (Extraction conflict), builds a resolve request from
#' its current conflicts (dbCompExtractionCheckConflicts() +
#' build_resolve_conflicts()) and the per-rubric resolve prompt
#' (prompt_generate_resolve()), uploads them as one batch, and records it.
#' Submitted reviews move to statusCode 320 (Conflict resolution submitted);
#' batch_resolve_process() applies the results.
#'
#' @param conn DB connection
#' @param review_ids Integer vector of review_assignment IDs to process
#' @param model OpenAI model name. Default = llm_default_model
#' @param endpoint Gateway base URL. Default = llm_default_endpoint
#' @param api_key API key. Default = HUIT_API_NARRATE env var
#' @param verbose Print progress messages. Default = FALSE
#' @param force Resubmit even if not at statusCode -313. Default = FALSE
#'
#' @returns Inserted batch record data frame
#' @export
llm_comp_resolve_batch_submit <- function(
  conn,
  review_ids,
  model = llm_default_model,
  endpoint = llm_default_endpoint,
  api_key = Sys.getenv("HUIT_API_NARRATE"),
  verbose = FALSE,
  force = FALSE
) {
  review_info <- db_fetch_review_resolve(conn, review_ids, force)
  if (is.null(review_info)) return(invisible(NULL))

  # Per-rubric resolve prompt and competency data are the same for every
  # review sharing a rubric, so build them once per rubric_id.
  prompt_cache <- list()
  comp_cache <- list()

  requests <- setNames(
    lapply(seq_len(nrow(review_info)), function(i) {
      rubric_id <- review_info$rubric_id[i]
      rubric_key <- as.character(rubric_id)
      if (is.null(prompt_cache[[rubric_key]])) {
        prompt_cache[[rubric_key]] <<- prompt_generate_resolve(conn, rubric_id)
        comp_cache[[rubric_key]] <<- prompt_build_competencies(conn, rubric_id)$comp_data
      }

      built <- build_resolve_conflicts(
        review_info$conflicts[[i]], comp_cache[[rubric_key]], conn
      )
      llm_build_resolve_body(built$text, prompt_cache[[rubric_key]])
    }),
    paste0("review-", review_info$review_id)
  )

  if (verbose) message("Uploading ", length(requests), " requests...")
  file_input_id <- llm_batch_upload(
    llm_batch_build_jsonl(requests, model), endpoint, api_key
  )

  if (verbose) message("Creating batch job...")
  batch_id <- llm_batch_create(file_input_id, endpoint, api_key)

  db_record_batch(conn, file_input_id, batch_id, review_info$review_id, step = "resolve")
}

#' Submit a batch competency-evidence re-anchor job
#'
#' Batch equivalent of llm_comp_reanchor_run() (Phase 2 of the paraphrased-quote
#' fix). For each review at statusCode 1 with unplaced competency_text rows,
#' builds one re-anchor request (build_reanchor_items() + the shared
#' inst/prompt_comp_reanchor.md), uploads them as one batch, and records it.
#' Submitted reviews move to statusCode 340 (Re-anchor submitted);
#' batch_reanchor_process() applies the results.
#'
#' @param conn DB connection
#' @param review_ids Integer vector of review_assignment IDs to process
#' @param model OpenAI model name. Default = llm_default_model
#' @param endpoint Gateway base URL. Default = llm_default_endpoint
#' @param api_key API key. Default = HUIT_API_NARRATE env var
#' @param verbose Print progress messages. Default = FALSE
#' @param force Submit even if not at statusCode 1. Default = FALSE
#'
#' @returns Inserted batch record data frame
#' @export
llm_comp_reanchor_batch_submit <- function(
  conn,
  review_ids,
  model = llm_default_model,
  endpoint = llm_default_endpoint,
  api_key = Sys.getenv("HUIT_API_NARRATE"),
  verbose = FALSE,
  force = FALSE
) {
  review_info <- db_fetch_review_reanchor(conn, review_ids, force)
  if (is.null(review_info)) return(invisible(NULL))

  prompt <- paste(
    readLines(prompt_template_path("prompt_comp_reanchor.md"), warn = FALSE),
    collapse = "\n"
  )

  requests <- setNames(
    lapply(seq_len(nrow(review_info)), function(i) {
      body_text <- build_reanchor_items(
        review_info$evaluation[i], review_info$items[[i]]
      )
      llm_build_reanchor_body(body_text, prompt)
    }),
    paste0("review-", review_info$review_id)
  )

  if (verbose) message("Uploading ", length(requests), " requests...")
  file_input_id <- llm_batch_upload(
    llm_batch_build_jsonl(requests, model), endpoint, api_key
  )

  if (verbose) message("Creating batch job...")
  batch_id <- llm_batch_create(file_input_id, endpoint, api_key)

  db_record_batch(
    conn, file_input_id, batch_id, review_info$review_id, step = "reanchor"
  )
}

# ─── Batch process ────────────────────────────────────────────────────────────

#' Process completed batch extraction results
#'
#' Fetches and parses the batch output, writes competency extraction data to
#' the database via dbCompExtraction(), and updates review_assignment status codes.
#' Reviews with a rule-2 conflict (see dbCompExtractionCheckConflicts()) are
#' left at statusCode -313 (Extraction conflict) instead of 311, which
#' also keeps them out of scoring.
#'
#' @param batch_id Internal batch ID (row id in the batch table)
#' @param conn DB connection
#'
#' @import dplyr
#' @importFrom sqlife tbl_update
#' @returns Updated batch info data frame
#' @export
batch_extract_process <- function(batch_id, conn) {
  batch_info <- llm_batch_status(batch_id, conn)

  if (!batch_has_results(batch_info)) {
    message("No results to process")
    return(batch_info)
  }

  results <- batch_results_preprocess(batch_info$file_output_id)

  # Write competency data first so a failed write (e.g. the LLM emitted a
  # duplicate cIndex) can downgrade that review's status to -2 below, instead
  # of leaving it marked as complete or aborting the whole batch.
  write_status <- sapply(results, function(r) {
    if (r$statusCode == -3) return(ra_status[["extract_truncated"]])
    if (r$statusCode != 2) return(ra_status[["extract_failed"]])

    extractions <- r$data$extractions
    if (length(extractions) == 0) return(ra_status[["extracted"]])

    # fromJSON with simplifyVector=FALSE returns text as a list; dbCompExtraction
    # needs character vectors so data.frame() doesn't treat values as column names
    for (i in seq_along(extractions)) {
      extractions[[i]]$text <- unlist(extractions[[i]]$text)
    }
    result <- dbCompExtraction(conn, r$review_id, extractions, commit = FALSE)
    if (!isTRUE(result$success)) return(ra_status[["extract_failed"]])

    if (isTRUE(dbCompExtractionCheckConflicts(conn, r$review_id)$has_conflicts)) {
      ra_status[["extract_conflict"]]
    } else {
      ra_status[["extracted"]]
    }
  })

  to_update <- lapply(results, "[", c("review_id", "tokens_in", "tokens_out")) |>
    bind_rows() |>
    mutate(
      statusCode = write_status,
      modified = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    ) |>
    rename(id = review_id)

  tbl_update(to_update, conn, "review_assignment", returnData = FALSE, commit = FALSE)
  db_batch_outcome(conn, batch_id, to_update)

  tbl_update(
    data.frame(
      id = batch_id, statusCode = 4L,
      tokens_in = sum(to_update$tokens_in, na.rm = TRUE),
      tokens_out = sum(to_update$tokens_out, na.rm = TRUE)
    ),
    conn, "batch"
  )
}

#' Process completed batch conflict-resolution results
#'
#' Batch equivalent of one try of llm_comp_resolve_run(). Fetches and parses
#' the batch output, and for each review re-derives its current conflict
#' clusters (dbCompExtractionCheckConflicts() + build_resolve_conflicts(),
#' deterministic for the same conflicts), applies the model's decisions via
#' dbCompConflictResolve(), and re-checks.
#'
#' Per review, the resulting statusCode is 311 (extracted) if no conflicts
#' remain, or -313 (extraction conflict) otherwise. A failed or unparseable
#' result counts as a spent try. Reviews that used up their tries are moved to
#' -329 by db_apply_attempt_limit() (llm_batch_review() does this).
#'
#' @param batch_id Internal batch ID (row id in the batch table)
#' @param conn DB connection
#'
#' @import dplyr
#' @importFrom sqlife tbl_update
#' @returns Updated batch info data frame
#' @export
batch_resolve_process <- function(batch_id, conn) {
  batch_info <- llm_batch_status(batch_id, conn)

  if (!batch_has_results(batch_info)) {
    message("No results to process")
    return(batch_info)
  }

  results <- batch_results_preprocess(batch_info$file_output_id)
  review_ids <- sapply(results, "[[", "review_id")

  meta <- tbl(conn, "review_assignment") |>
    filter(id %in% local(review_ids)) |>
    select(review_id = id, rubric_id) |>
    collect()

  # comp_data is the same for every review sharing a rubric - build once each
  comp_cache <- list()
  comp_data_for <- function(rubric_id) {
    key <- as.character(rubric_id)
    if (is.null(comp_cache[[key]])) {
      comp_cache[[key]] <<- prompt_build_competencies(conn, rubric_id)$comp_data
    }
    comp_cache[[key]]
  }

  to_update <- lapply(results, function(r) {
    rid <- r$review_id
    row <- meta[meta$review_id == rid, ]

    if (r$statusCode == 2) {
      check <- dbCompExtractionCheckConflicts(conn, rid)
      if (isTRUE(check$has_conflicts)) {
        built <- build_resolve_conflicts(
          check$conflicts, comp_data_for(row$rubric_id), conn
        )
        # r$data is the full parsed object; resolutions is NULL if the model
        # omitted the key, which dbCompConflictResolve() treats as "none
        # answered" - a spent try, same as a parse failure
        dbCompConflictResolve(conn, built$clusters, r$data$resolutions, commit = FALSE)
      }
    }

    remaining <- isTRUE(dbCompExtractionCheckConflicts(conn, rid)$has_conflicts)

    data.frame(
      id = rid,
      statusCode = if (remaining) ra_status[["extract_conflict"]] else ra_status[["extracted"]],
      tokens_in = r$tokens_in,
      tokens_out = r$tokens_out,
      modified = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      stringsAsFactors = FALSE
    )
  }) |>
    bind_rows()

  tbl_update(to_update, conn, "review_assignment", returnData = FALSE, commit = FALSE)
  db_batch_outcome(conn, batch_id, to_update)

  tbl_update(
    data.frame(
      id = batch_id, statusCode = 4L,
      tokens_in = sum(to_update$tokens_in, na.rm = TRUE),
      tokens_out = sum(to_update$tokens_out, na.rm = TRUE)
    ),
    conn, "batch"
  )
}

#' Process completed batch re-anchor results
#'
#' Batch equivalent of llm_comp_reanchor_run(). Fetches and parses the batch
#' output and, per review, re-derives the itemId -> competency_text_id mapping
#' from its current unplaced rows (deterministic - nothing touches a review
#' between submit at statusCode 340 and here), applies the model's spans via
#' dbCompReanchorApply(), and re-checks for rule-2 conflicts.
#'
#' Per review, the resulting statusCode is:
#'   - 311  if >= 1 row was re-anchored and no rule-2 conflict resulted
#'   - -313 if a re-anchor created a rule-2 conflict (goes to the resolve step)
#'   - 1    unchanged (nothing re-anchored, a parse failure, or the current
#'          unplaced-row count no longer matches the request) - any rows the
#'          model couldn't anchor are marked locate_status = 'unlocated'
#'
#' A parse failure or count mismatch leaves the review at 1 for another
#' llm_comp_reanchor_batch_submit() round.
#'
#' @param batch_id Internal batch ID (row id in the batch table)
#' @param conn DB connection
#'
#' @import dplyr
#' @importFrom sqlife tbl_update
#' @returns Updated batch info data frame
#' @export
batch_reanchor_process <- function(batch_id, conn) {
  batch_info <- llm_batch_status(batch_id, conn)

  if (!batch_has_results(batch_info)) {
    message("No results to process")
    return(batch_info)
  }

  results <- batch_results_preprocess(batch_info$file_output_id)
  review_ids <- vapply(results, "[[", integer(1), "review_id")

  # itemId -> competency_text_id mapping, rebuilt from each review's current
  # unplaced rows (force = TRUE: reviews are at statusCode 340, not 1)
  info <- db_fetch_review_reanchor(conn, review_ids, force = TRUE)

  to_update <- lapply(results, function(r) {
    rid <- r$review_id
    row <- if (is.null(info)) NULL else info[info$review_id == rid, ]

    new_status <- ra_status[["completed"]]
    if (r$statusCode == 2 && !is.null(row) && nrow(row) == 1) {
      items <- row$items[[1]]
      anchors <- r$data$anchors
      # only apply if the response covers exactly the current item set
      n_ans <- if (is.null(anchors)) 0L else length(anchors)
      if (n_ans == nrow(items)) {
        applied <- dbCompReanchorApply(conn, rid, items, anchors, commit = FALSE)
        if (applied$summary[["n_reanchored"]] > 0) {
          new_status <- if (
            isTRUE(dbCompExtractionCheckConflicts(conn, rid)$has_conflicts)
          ) {
            ra_status[["extract_conflict"]]
          } else {
            ra_status[["extracted"]]
          }
        }
      }
    }

    data.frame(
      id = rid,
      statusCode = new_status,
      tokens_in = r$tokens_in,
      tokens_out = r$tokens_out,
      modified = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      stringsAsFactors = FALSE
    )
  }) |>
    bind_rows()

  tbl_update(to_update, conn, "review_assignment", returnData = FALSE, commit = FALSE)
  db_batch_outcome(conn, batch_id, to_update)

  tbl_update(
    data.frame(
      id = batch_id, statusCode = 4L,
      tokens_in = sum(to_update$tokens_in, na.rm = TRUE),
      tokens_out = sum(to_update$tokens_out, na.rm = TRUE)
    ),
    conn, "batch"
  )
}

#' Process completed batch scoring results
#'
#' Fetches and parses the batch output, updates competency specificity scores
#' via db_write_score_specificity(), and writes utility and sentiment to
#' review_assignment.
#'
#' @param batch_id Internal batch ID (row id in the batch table)
#' @param conn DB connection
#'
#' @import dplyr
#' @importFrom sqlife tbl_update
#' @returns Updated batch info data frame
#' @export
batch_score_process <- function(batch_id, conn) {
  batch_info <- llm_batch_status(batch_id, conn)

  if (!batch_has_results(batch_info)) {
    message("No results to process")
    return(batch_info)
  }

  results <- batch_results_preprocess(batch_info$file_output_id)
  success <- sapply(results, "[[", "statusCode") == 2

  # Fetch rubric_id for each review so we can look up the correct score IDs
  all_review_ids <- sapply(results, "[[", "review_id")
  rubric_map <- tbl(conn, "review_assignment") |>
    filter(id %in% local(all_review_ids)) |>
    select(review_id = id, rubric_id) |>
    collect()
  score_maps <- db_fetch_score_maps(conn, unique(rubric_map$rubric_id))

  to_update <- lapply(results, function(r) {
    rid      <- r$review_id
    maps     <- score_maps[[as.character(rubric_map$rubric_id[rubric_map$review_id == rid])]]
    util_val <- if (r$statusCode == 2) r$data$utility else NA_integer_
    sent_val <- if (r$statusCode == 2) r$data$sentiment else NA_integer_
    data.frame(
      id = rid,
      statusCode = if (r$statusCode == 2) {
        ra_status[["completed"]]
      } else if (r$statusCode == -3) {
        ra_status[["score_truncated"]] # hit max_output_tokens
      } else {
        ra_status[["score_failed"]]
      },
      tokens_in = r$tokens_in,
      tokens_out = r$tokens_out,
      utility_score_value = util_val,
      utility_score_id = if (is.na(util_val)) NA_integer_ else
        maps$util$utility_id[maps$util$value == as.character(util_val)],
      sentiment_score_value = sent_val,
      sentiment_score_id = if (is.na(sent_val)) NA_integer_ else
        maps$sent$sentiment_id[maps$sent$value == as.character(sent_val)],
      modified = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      stringsAsFactors = FALSE
    )
  }) |>
    bind_rows()

  tbl_update(to_update, conn, "review_assignment", returnData = FALSE, commit = FALSE)
  db_batch_outcome(conn, batch_id, to_update)

  for (r in results[success]) {
    db_write_score_specificity(conn, r$review_id, r$data$competencies, commit = FALSE)
  }

  tbl_update(
    data.frame(
      id = batch_id, statusCode = 4L,
      tokens_in = sum(to_update$tokens_in, na.rm = TRUE),
      tokens_out = sum(to_update$tokens_out, na.rm = TRUE)
    ),
    conn, "batch"
  )
}

#' Process a completed batch, whatever its pipeline step
#'
#' Works out the batch's step with db_batch_step() and hands it to
#' batch_extract_process(), batch_resolve_process(), batch_score_process() or
#' batch_reanchor_process().
#'
#' @param batch_id Internal batch ID (row id in the batch table)
#' @param conn DB connection
#'
#' @returns The step ("extract", "resolve", "score" or "reanchor") invisibly after
#'   processing, or NA if the step can't be determined (nothing processed)
#' @export
batch_process <- function(batch_id, conn) {
  step <- db_batch_step(conn, batch_id)
  if (is.na(step)) return(invisible(NA_character_))

  switch(step,
    extract = batch_extract_process(batch_id, conn),
    resolve = batch_resolve_process(batch_id, conn),
    score = batch_score_process(batch_id, conn),
    reanchor = batch_reanchor_process(batch_id, conn)
  )
  invisible(step)
}
