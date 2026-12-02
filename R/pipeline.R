# ─── AI batch review workflow ─────────────────────────────────────────────────
# Three user-facing functions, all working on existing AI review assignments
# (create those with dbReviewAssignment()) and deriving progress from the
# database only, so nothing is ever started over:
#
#   llm_batch_review()   routine batch steps: process finished batches and
#                        submit extraction (status 0) / scoring (status 3)
#   llm_review_fix()     reviews that need a decision: failed, truncated or
#                        conflicted - list them, or fix them live / in batch
#   llm_batch_discard()  drop an open batch so its reviews can be handled
#                        another way
#
# Typical cycle:
#   llm_batch_review(db, "run", rubric_id = 5)   # submit extraction
#   llm_batch_review(db, "run", rubric_id = 5)   # process; stops on fixables
#   llm_review_fix(db, "live", rubric_id = 5)    # fix them (through scoring)
#   llm_batch_review(db, "run", rubric_id = 5)   # submit scoring
#   llm_batch_review(db, "run", rubric_id = 5)   # process; report

# Status codes: see ra_status (R/status.R). Reviews at a fixable status
# (ra_fixable) need an llm_review_fix() decision; those that gave up
# (ra_gave_up, after max_attempts tries) need a human and are only reported.

#' Run (or check) the routine AI batch review steps
#'
#' Works on the AI review assignments in scope (all of them if no filter is
#' given). Steps run in rounds: a new step is only submitted once no batch in
#' scope is still open, and (for `action = "run"`) once no review needs a fix.
#'
#' Actions:
#'   - "status" (default): refreshes the state of open batches from the API
#'     and reports review counts, open batches and reviews needing a fix.
#'     Processes and submits nothing.
#'   - "run": processes completed batches, then, if no batch is still open,
#'     submits extraction for new reviews (statusCode 0) and scoring for
#'     extracted ones (311). Stops with an error instead if any review in
#'     scope needs a fix (-311, -312, -313, -331, -332; see llm_review_fix())
#'     - fix those first so they join the next batch rather than lag a whole
#'     round behind.
#'   - "force": like "run", but submits regardless of reviews needing a fix
#'     (they stay where they are and can be fixed later).
#'
#' A batch that failed, expired or was cancelled / discarded sends its
#' reviews back to the status they were submitted from (e.g. 310 -> 0), so
#' the next "run" submits them again. Failed reviews are never resubmitted
#' automatically. Reviews whose step failed `max_attempts` times are moved to
#' a "gave up" status (-319, -329, -339) for a human; they never block a run.
#'
#' The model of each review comes from its reviewer (reviewer.model); reviews
#' of different models are submitted as separate batches. With `notify =
#' TRUE`, every submitted batch gets a background PushOver monitor
#' (batch_status_notify()) that fires when it settles, i.e. when it is time to
#' "run" again; "run" also relaunches monitors that died (e.g. after a reboot).
#'
#' The API key is taken from the HUIT_API_NARRATE environment variable or, if
#' that is not set, the keyring entry of the same name.
#'
#' @param db_path Path to the SQLite database
#' @param action "status", "run" or "force", see above. Default = "status"
#' @param review_ids Limit to these review_assignment IDs. Default = NULL (no
#'   limit)
#' @param rubric_id Limit to reviews under these rubrics. Default = NULL
#' @param model Limit to reviews by the AI reviewers of these models.
#'   Default = NULL
#' @param chunk_size Max reviews per batch; chunks are submitted in parallel.
#'   Default = 700
#' @param max_attempts Tries per step (batch or live, the first included)
#'   before a review gives up. Default = llm_max_attempts
#' @param notify Launch PushOver monitors for submitted batches. Default = TRUE
#' @param notify_max_wait Seconds after which a batch monitor gives up.
#'   Default = 26 hours (batches have a 24h completion window)
#' @param backup_dir Directory for the database backup made once per call,
#'   right before its first write. Default = "backup" next to the database
#'
#' @import dplyr
#' @returns Invisibly, a list with:
#'   - progress: review count per rubric, model and statusCode
#'   - open_batches: batches still open (statusCode 1-3)
#'   - fixable: reviews needing a fix (see llm_review_fix())
#'   - gave_up: reviews that ran out of tries and need a human
#'   - submitted: batches submitted by this call
#' @export
llm_batch_review <- function(
  db_path,
  action = c("status", "run", "force"),
  review_ids = NULL,
  rubric_id = NULL,
  model = NULL,
  chunk_size = 700L,
  max_attempts = llm_max_attempts,
  notify = TRUE,
  notify_max_wait = 26 * 3600,
  backup_dir = file.path(dirname(db_path), "backup")
) {
  action <- match.arg(action)
  llm_api_key_init()

  res <- with_narrate_db(db_path, "llm_batch_review()", function(conn) {
    backup <- db_backup_once(db_path, backup_dir, "batch_review")
    scope <- db_ai_review_scope(conn, review_ids, rubric_id, model)
    rids <- scope$id
    n_processed <- 0L

    # ── 1. Open batches: refresh, process completed, drop failed ─────────────
    for (bid in db_review_batches(conn, rids, open_only = TRUE)$id) {
      st <- llm_batch_status(bid, conn)$statusCode
      step <- db_batch_step(conn, bid)

      if (action == "status") next

      if (st == 3 && !is.na(step)) {
        pipeline_log(sprintf("Batch %d (%s) completed - processing results", bid, step))
        backup()
        batch_process(bid, conn)
        n_processed <- n_processed + 1L
      } else if (st == 3) {
        # Nothing left at a submitted status (e.g. handled live meanwhile)
        pipeline_log(sprintf("Batch %d completed, nothing to process - closed", bid))
        backup()
        db_batch_close(conn, bid, statusCode = 4L, note = "nothing to process")
      } else if (st > 0 && notify && !batch_monitor_running(bid)) {
        batch_status_notify(bid, db_path, max_wait = notify_max_wait)
        pipeline_log(sprintf("Batch %d (%s) still running - PushOver monitor relaunched", bid, step))
      } else if (st > 0) {
        pipeline_log(sprintf("Batch %d (%s) still running", bid, step))
      }
    }

    # Reviews held at a submitted status by a batch that is no longer open
    # (failed / expired / discarded) go back to where they were submitted from
    if (action != "status") {
      n_requeued <- db_requeue_stranded(conn, rids, before_write = backup)
      if (n_requeued > 0) {
        pipeline_log(n_requeued, "reviews left without a batch result (failed, discarded or missing from the output) - requeued")
      }
      n_gave_up <- db_apply_attempt_limit(conn, rids, max_attempts, before_write = backup)
      if (n_gave_up > 0) {
        pipeline_log(n_gave_up, "reviews gave up after", max_attempts, "tries - need a human")
      }
    }

    # ── 2. Report ────────────────────────────────────────────────────────────
    scope <- db_ai_review_scope(conn, review_ids, rubric_id, model)
    rids <- scope$id
    progress <- pipeline_report(conn, scope)
    open_batches <- db_review_batches(conn, rids, open_only = TRUE)
    fixable <- filter(scope, statusCode %in% ra_fixable)
    gave_up <- filter(scope, statusCode %in% ra_gave_up)
    out <- list(
      progress = progress, open_batches = open_batches,
      fixable = fixable, gave_up = gave_up, submitted = NULL
    )

    if (nrow(gave_up) > 0) {
      cat("\n")
      pipeline_log(nrow(gave_up), "reviews gave up and need a human (statusCode -319 / -329 / -339)")
    }
    if (nrow(fixable) > 0) {
      cat("\n")
      pipeline_log(
        nrow(fixable), "reviews need a fix - see them with",
        pipeline_fix_call(review_ids, rubric_id, model, "list")
      )
    }
    if (action == "status") return(out)

    if (nrow(open_batches) > 0) {
      pipeline_log("Batches still open - run again once they have finished")
      return(out)
    }

    # ── 3. Submit the next step ──────────────────────────────────────────────
    ready <- filter(scope, statusCode %in% ra_presubmit[c("extract", "score")])
    if (nrow(ready) == 0) {
      msg <- sprintf(
        "Batch review round complete: %d / %d reviews scored, %d need a fix",
        sum(scope$statusCode == ra_status[["completed"]]), nrow(scope), nrow(fixable)
      )
      pipeline_log(msg)
      if (notify && n_processed > 0) pushover_send(msg)
      return(out)
    }

    if (action == "run" && nrow(fixable) > 0) {
      # Raised after the connection is closed, so processed results are kept
      out$blocked <- paste0(
        nrow(ready), " reviews are ready for the next batch, but ",
        nrow(fixable), " need a fix first. Fix them with ",
        pipeline_fix_call(review_ids, rubric_id, model, "live"), " (or \"batch\"), ",
        "or submit without them using action = \"force\""
      )
      return(out)
    }

    submitted <- list()
    for (m in unique(ready$model)) {
      for (step in c("extract", "score")) {
        ids <- ready$id[ready$model == m &
          ready$statusCode == ra_presubmit[[step]]]
        if (length(ids) == 0) next
        pipeline_log(sprintf("%s (%s): submitting %d reviews", step, m, length(ids)))
        backup()
        submitted[[length(submitted) + 1]] <- llm_comp_batch_submit_chunks(
          conn, step, ids,
          chunk_size = chunk_size, model = m,
          notify = notify, notify_max_wait = notify_max_wait
        )
      }
    }
    out$submitted <- bind_rows(submitted)
    pipeline_log("Run again when the batches have finished")
    out
  })

  if (!is.null(res$blocked)) stop(res$blocked, call. = FALSE)
  invisible(res)
}

#' List or fix AI reviews that need a decision
#'
#' Handles the AI reviews in scope (all of them if no filter is given) at
#' the statuses llm_batch_review() won't advance on its own:
#'   - -311 extraction failed, -312 extraction truncated
#'   - -313 extraction conflict
#'   - -331 scoring failed, -332 scoring truncated
#' Every try counts (batch or live, the first included); a review whose step
#' has been tried `max_attempts` times goes to that step's "gave up" status
#' (-319, -329, -339) and is left for a human.
#'
#' Modes:
#'   - "list" (default): reports them grouped by status, rubric, model and
#'     the batch they came from. Changes nothing.
#'   - "live": takes each through the rest of the pipeline synchronously,
#'     all the way to scored (llm_comp_live_finish()). Best for a handful.
#'   - "batch": submits the next step for each as a batch (re-extraction,
#'     conflict resolution or re-scoring); llm_batch_review(action = "run")
#'     processes the results like any other batch.
#'
#' @param db_path Path to the SQLite database
#' @param mode "list", "live" or "batch", see above. Default = "list"
#' @param review_ids Limit to these review_assignment IDs. Default = NULL
#' @param rubric_id Limit to reviews under these rubrics. Default = NULL
#' @param model Limit to reviews by the AI reviewers of these models.
#'   Default = NULL
#' @param status Statuses to handle, a subset of -311, -312, -313, -331,
#'   -332. Default = all of them
#' @param max_attempts Tries per step before a review gives up. Default =
#'   llm_max_attempts
#' @param max_output_tokens Output token cap for (re-)extraction and
#'   (re-)scoring, high enough for most truncated reviews. Default = 8000
#' @param chunk_size Max reviews per batch ("batch" mode). Default = 700
#' @param notify Launch PushOver monitors for submitted batches ("batch"
#'   mode). Default = TRUE
#' @param notify_max_wait Seconds after which a batch monitor gives up.
#'   Default = 26 hours
#' @param backup_dir Directory for the database backup made before the first
#'   write. Default = "backup" next to the database
#'
#' @import dplyr
#' @returns Invisibly, the reviews in scope at the given statuses (id,
#'   rubric_id, model, statusCode, batch_id) before any fix; for "live" with
#'   an extra column new_statusCode
#' @export
llm_review_fix <- function(
  db_path,
  mode = c("list", "live", "batch"),
  review_ids = NULL,
  rubric_id = NULL,
  model = NULL,
  status = ra_fixable,
  max_attempts = llm_max_attempts,
  max_output_tokens = 8000L,
  chunk_size = 700L,
  notify = TRUE,
  notify_max_wait = 26 * 3600,
  backup_dir = file.path(dirname(db_path), "backup")
) {
  mode <- match.arg(mode)
  bad <- setdiff(status, ra_fixable)
  if (length(bad) > 0) {
    stop(
      "status can only contain ", paste(ra_fixable, collapse = ", "),
      " (not ", paste(bad, collapse = ", "), ")"
    )
  }
  if (mode != "list") llm_api_key_init()

  with_narrate_db(db_path, "llm_review_fix()", function(conn) {
    backup <- db_backup_once(db_path, backup_dir, "review_fix")
    scope_ids <- db_ai_review_scope(conn, review_ids, rubric_id, model)$id

    # Reviews that already used up their tries are not tried again
    if (mode != "list") {
      n_gave_up <- db_apply_attempt_limit(conn, scope_ids, max_attempts, before_write = backup)
      if (n_gave_up > 0) {
        pipeline_log(n_gave_up, "reviews gave up after", max_attempts, "tries - need a human")
      }
    }

    todo <- db_ai_review_scope(conn, scope_ids) |>
      filter(statusCode %in% local(as.integer(status)))
    todo$batch_id <- db_last_batch(conn, todo$id)

    if (nrow(todo) == 0) {
      pipeline_log("No reviews in scope need a fix")
      return(invisible(todo))
    }

    codes <- status_codes(conn, "review_assignment") |>
      select(statusCode = code, description)
    cat("\nReviews needing a fix:\n")
    todo |>
      count(statusCode, rubric_id, model, batch_id) |>
      left_join(codes, by = "statusCode") |>
      arrange(statusCode, rubric_id, model, batch_id) |>
      as.data.frame() |>
      print(row.names = FALSE)

    if (mode == "list") return(invisible(todo))
    backup()

    if (mode == "live") {
      res <- lapply(unique(todo$model), function(m) {
        llm_comp_live_finish(
          conn, todo$id[todo$model == m],
          model = m, max_output_tokens = max_output_tokens,
          max_attempts = max_attempts
        )
      }) |>
        bind_rows()
      db_apply_attempt_limit(conn, todo$id, max_attempts)
      now <- db_ai_review_scope(conn, todo$id)
      todo$new_statusCode <- now$statusCode[match(todo$id, now$id)]
      cat("\nAfter live fix:\n")
      todo |>
        count(statusCode, new_statusCode) |>
        as.data.frame() |>
        print(row.names = FALSE)
      return(invisible(todo))
    }

    # batch: the step that gets each status moving again
    step_of <- setNames(
      c("extract", "extract", "resolve", "score", "score"),
      ra_status[c(
        "extract_failed", "extract_truncated", "extract_conflict",
        "score_failed", "score_truncated"
      )]
    )
    todo$step <- unname(step_of[as.character(todo$statusCode)])
    for (m in unique(todo$model)) {
      for (step in c("extract", "resolve", "score")) {
        ids <- todo$id[todo$model == m & todo$step == step]
        if (length(ids) == 0) next
        pipeline_log(sprintf("%s fix (%s): submitting %d reviews", step, m, length(ids)))
        extra <- if (step == "resolve") list() else list(max_output_tokens = max_output_tokens)
        do.call(llm_comp_batch_submit_chunks, c(
          list(
            conn, step, ids,
            chunk_size = chunk_size, model = m, force = step != "resolve",
            notify = notify, notify_max_wait = notify_max_wait
          ),
          extra
        ))
      }
    }
    pipeline_log("Process the results with llm_batch_review(action = \"run\") once they finish")
    invisible(todo)
  })
}

#' Discard an open batch
#'
#' Cancels the batch on the API (if it is still running), marks it cancelled
#' (-3) locally with a note, stops its PushOver monitor and sends its reviews
#' back to the status they were submitted from (e.g. 7 -> 6), so they can be
#' handled another way, e.g. live with llm_review_fix(). Results of a batch
#' that already completed but was not processed yet are ignored.
#'
#' @param db_path Path to the SQLite database
#' @param batch_id Internal batch ID (row id in the batch table)
#' @param backup_dir Directory for the database backup made before writing.
#'   Default = "backup" next to the database
#'
#' @import dplyr
#' @returns Invisibly, the number of reviews sent back
#' @export
llm_batch_discard <- function(
  db_path,
  batch_id,
  backup_dir = file.path(dirname(db_path), "backup")
) {
  llm_api_key_init()

  with_narrate_db(db_path, "llm_batch_discard()", function(conn) {
    bid <- batch_id
    if (tbl(conn, "batch") |> filter(id == local(bid)) |> count() |> pull(n) != 1) {
      stop("Batch ", bid, " not found")
    }
    info <- llm_batch_status(bid, conn)
    if (!info$statusCode %in% c(1, 2, 3)) {
      stop("Batch ", bid, " is not open (statusCode ", info$statusCode, ")")
    }

    if (info$statusCode %in% c(1, 2)) {
      ok <- llm_batch_cancel(info$batch_id)
      pipeline_log(sprintf(
        "Batch %d: %s", bid,
        if (ok) "cancelled on the API" else "API cancel failed - discarding locally anyway"
      ))
    }

    db_backup_once(db_path, backup_dir, "batch_discard")()
    db_batch_close(conn, bid, statusCode = -3L, note = "discarded")
    if (batch_monitor_stop(bid)) pipeline_log(sprintf("Batch %d: PushOver monitor stopped", bid))

    batch_rids <- tbl(conn, "batch_review") |>
      filter(batch_id == local(bid)) |>
      pull(review_assignment_id)
    n <- db_requeue_stranded(conn, batch_rids)
    pipeline_log(sprintf("Batch %d discarded, %d reviews sent back", bid, n))
    invisible(n)
  })
}

# ─── Internal helpers ─────────────────────────────────────────────────────────

#' Make sure the HUIT API key is set
#'
#' Takes it from the HUIT_API_NARRATE environment variable or, if that is not
#' set, the keyring entry of the same name (and sets the variable).
#'
#' @returns Nothing, errors if no key is found
llm_api_key_init <- function() {
  if (nzchar(Sys.getenv("HUIT_API_NARRATE"))) return(invisible())
  key <- tryCatch(keyring::key_get("HUIT_API_NARRATE"), error = function(e) "")
  if (!nzchar(key)) {
    stop(
      "Set the HUIT_API_NARRATE environment variable (or keyring entry) ",
      "to the API key first"
    )
  }
  Sys.setenv(HUIT_API_NARRATE = key)
  invisible()
}

#' Run a function on a database connection, closing it cleanly
#'
#' Opens the connection with dbGetConn(), runs `fun(conn)` and closes it with
#' dbFinish(): committing on success, rolling back on error, then re-raising
#' the real error (instead of sqlife's generic missing-dbFinish() one).
#'
#' @param db_path Path to the SQLite database
#' @param label Caller name used in the error message
#' @param fun Function taking the connection
#'
#' @returns What `fun` returns
with_narrate_db <- function(db_path, label, fun) {
  conn <- dbGetConn(db_path)
  result <- tryCatch(fun(conn), error = function(e) e)
  failed <- inherits(result, "error")
  dbFinish(conn, commit = !failed)
  if (failed) stop(label, " failed: ", conditionMessage(result), call. = FALSE)
  result
}

#' Backup function that copies the database at most once
#'
#' @param db_path Path to the SQLite database
#' @param backup_dir Directory to write the backup to
#' @param label Short label for the backup file name
#'
#' @returns A function without arguments that writes the backup the first
#'   time it is called and does nothing afterwards
db_backup_once <- function(db_path, backup_dir, label) {
  done <- FALSE
  function() {
    if (done) return(invisible())
    path <- file.path(backup_dir, sprintf(
      "%s_pre_%s_%s.db",
      tools::file_path_sans_ext(basename(db_path)), label,
      format(Sys.time(), "%Y%m%d_%H%M%S")
    ))
    dir.create(backup_dir, showWarnings = FALSE, recursive = TRUE)
    stopifnot(file.copy(db_path, path))
    pipeline_log("Backup written to", path)
    done <<- TRUE
    invisible()
  }
}

#' AI review assignments in scope
#'
#' @param conn DB connection
#' @param review_ids,rubric_id,model Optional filters (NULL = no limit)
#'
#' @import dplyr
#' @returns Data frame (id, rubric_id, model, statusCode), one row per AI
#'   review assignment; errors if the filters match none
db_ai_review_scope <- function(conn, review_ids = NULL, rubric_id = NULL, model = NULL) {
  ai <- tbl(conn, "reviewer") |>
    filter(human == 0) |>
    select(reviewer_id = id, model)
  if (!is.null(model)) ai <- filter(ai, model %in% local(model))

  scope <- tbl(conn, "review_assignment") |>
    inner_join(ai, by = "reviewer_id")
  if (!is.null(review_ids)) scope <- filter(scope, id %in% local(review_ids))
  if (!is.null(rubric_id)) scope <- filter(scope, rubric_id %in% local(rubric_id))

  scope <- scope |>
    select(id, rubric_id, model, statusCode) |>
    collect() |>
    arrange(id)
  if (nrow(scope) == 0) {
    stop(
      "No AI review assignments match the given filters ",
      "(create them with dbReviewAssignment())"
    )
  }
  scope
}

#' Latest batch each review was part of
#'
#' @param conn DB connection
#' @param review_ids Integer vector of review_assignment IDs
#'
#' @import dplyr
#' @returns Integer vector of batch IDs (NA if never batched), in the order
#'   of review_ids
db_last_batch <- function(conn, review_ids) {
  last <- tbl(conn, "batch_review") |>
    filter(review_assignment_id %in% local(review_ids)) |>
    group_by(review_assignment_id) |>
    summarise(batch_id = max(batch_id, na.rm = TRUE)) |>
    collect()
  as.integer(last$batch_id[match(review_ids, last$review_assignment_id)])
}

#' Close a batch locally
#'
#' @param conn DB connection
#' @param batch_id Internal batch ID
#' @param statusCode New batch statusCode
#' @param note Note to store with it
#'
#' @importFrom sqlife tbl_update
#' @returns Nothing
db_batch_close <- function(conn, batch_id, statusCode, note) {
  tbl_update(
    data.frame(id = batch_id, statusCode = statusCode, note = note),
    conn, "batch", returnData = FALSE, commit = TRUE
  )
  invisible()
}

#' Send reviews stranded by a closed batch back to their pre-submit status
#'
#' A review at a submitted status (ra_submitted: 310, 320, 330, 340) that is
#' not part of any open batch (failed, expired, cancelled or discarded) goes
#' back to the status that step was submitted from (ra_presubmit: 0, -313,
#' 311, 1).
#'
#' @param conn DB connection
#' @param review_ids Integer vector of review_assignment IDs to check
#' @param before_write Function called once before writing (e.g. a backup)
#'
#' @import dplyr
#' @importFrom sqlife tbl_update
#' @returns Number of reviews sent back
db_requeue_stranded <- function(conn, review_ids, before_write = function() NULL) {
  open_rids <- tbl(conn, "batch_review") |>
    inner_join(
      tbl(conn, "batch") |> filter(statusCode %in% c(1, 2, 3)) |> select(id),
      by = c("batch_id" = "id")
    ) |>
    pull(review_assignment_id)

  stranded <- tbl(conn, "review_assignment") |>
    filter(
      id %in% local(review_ids),
      statusCode %in% local(unname(ra_submitted))
    ) |>
    select(id, statusCode) |>
    collect() |>
    filter(!id %in% open_rids)
  if (nrow(stranded) == 0) return(0L)

  before_write()
  step <- names(ra_submitted)[match(stranded$statusCode, ra_submitted)]
  tbl_update(
    data.frame(
      id = stranded$id,
      statusCode = unname(ra_presubmit[step]),
      modified = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    ),
    conn, "review_assignment", returnData = FALSE, commit = TRUE
  )
  nrow(stranded)
}

#' Print the review status overview
#'
#' @param conn DB connection
#' @param scope Output of db_ai_review_scope()
#'
#' @import dplyr
#' @returns Review count per rubric, model and statusCode, with description
pipeline_report <- function(conn, scope) {
  codes <- status_codes(conn, "review_assignment") |>
    select(statusCode = code, description)
  progress <- scope |>
    count(rubric_id, model, statusCode) |>
    left_join(codes, by = "statusCode") |>
    arrange(rubric_id, model, statusCode)

  cat("\nReview status (", nrow(scope), " AI reviews):\n", sep = "")
  print(as.data.frame(progress), row.names = FALSE)

  open_batches <- db_review_batches(conn, scope$id, open_only = TRUE)
  if (nrow(open_batches) > 0) {
    cat("\nOpen batches (1 = submitted, 2 = in progress, 3 = completed):\n")
    print(as.data.frame(open_batches), row.names = FALSE)
  }
  progress
}

#' The llm_review_fix() call matching a scope, as text
#'
#' @param review_ids,rubric_id,model Scope filters
#' @param mode llm_review_fix() mode
#'
#' @returns Character string
pipeline_fix_call <- function(review_ids, rubric_id, model, mode) {
  fmt <- function(x) deparse(if (is.numeric(x)) as.numeric(x) else x)
  args <- c(
    "db_path", sprintf('"%s"', mode),
    if (!is.null(review_ids)) "review_ids = ...",
    if (!is.null(rubric_id)) paste0("rubric_id = ", fmt(rubric_id)),
    if (!is.null(model)) paste0("model = ", fmt(model))
  )
  sprintf("llm_review_fix(%s)", paste(args, collapse = ", "))
}

#' Timestamped log message
#'
#' @param ... Pasted together
#'
#' @returns Nothing
pipeline_log <- function(...) {
  message(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " | ", paste(...))
}
