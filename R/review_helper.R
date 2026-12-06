# ─── Intermediate helpers for the review pipeline ────────────────────────────
# Internal functions shared between batch and real-time review workflows.
# Most of these are not exported — use the functions in review.R instead.

# ─── Request body builders ────────────────────────────────────────────────────

#' Build a responses API request body for competency extraction
#'
#' @param evaluation_text Evaluation text string
#' @param prompt System prompt (extraction instructions)
#' @param max_output_tokens Output token cap, reasoning tokens included.
#'   Default = 2500. Real extraction output tops out around 1.2k tokens (p99
#'   over ~750 reviews), so 2500 leaves 2x headroom while failing a runaway
#'   repetition loop fast. A reasoning model occasionally needs more; such
#'   reviews end up at statusCode -5 to be rerun with a higher cap.
#' @returns Named list for use as a responses API body (model field excluded)
llm_build_extract_body <- function(evaluation_text, prompt, max_output_tokens = 2500L) {
  list(
    instructions = prompt,
    input = paste0(evaluation_text, "\n\nRespond with JSON as instructed."),
    text = list(format = list(type = "json_object")),
    max_output_tokens = as.integer(max_output_tokens)
  )
}

#' Build a responses API request body for conflict resolution
#'
#' @param conflicts_text Formatted prompt body from build_resolve_conflicts()$text
#'   (already includes its own section headers)
#' @param prompt System prompt (resolve instructions, from prompt_generate_resolve())
#' @returns Named list for use as a responses API body (model field excluded)
llm_build_resolve_body <- function(conflicts_text, prompt) {
  list(
    instructions = prompt,
    input = paste0(
      conflicts_text,
      "\n\nRespond with JSON as instructed."
    ),
    text = list(format = list(type = "json_object")),
    max_output_tokens = 2000L
  )
}

#' Build a responses API request body for competency-evidence re-anchoring
#'
#' @param reanchor_text Formatted input body from build_reanchor_items()$text
#'   (the evaluation text followed by the numbered item list)
#' @param prompt System prompt (re-anchor instructions, i.e. the contents of
#'   inst/prompt_comp_reanchor.md)
#' @returns Named list for use as a responses API body (model field excluded)
llm_build_reanchor_body <- function(reanchor_text, prompt) {
  list(
    instructions = prompt,
    input = paste0(reanchor_text, "\n\nRespond with JSON as instructed."),
    text = list(format = list(type = "json_object")),
    max_output_tokens = 3000L
  )
}

#' Build a responses API request body for competency scoring
#'
#' @param extractions List of extraction items; each has cIndex (integer order
#'   position within the rubric) and text (character vector)
#' @param prompt System prompt (scoring instructions)
#' @param max_output_tokens Output token cap, reasoning tokens included.
#'   Default = 4000. Truncated reviews end up at statusCode -6.
#' @returns Named list for use as a responses API body (model field excluded)
llm_build_score_body <- function(extractions, prompt, max_output_tokens = 4000L) {
  user_msg <- jsonlite::toJSON(
    list(extractions = lapply(extractions, function(item) {
      list(cIndex = item$cIndex, text = as.list(item$text))
    })),
    auto_unbox = TRUE
  )
  list(
    instructions = prompt,
    input = paste0(user_msg, "\n\nRespond with JSON as instructed."),
    text = list(format = list(type = "json_object")),
    max_output_tokens = as.integer(max_output_tokens)
  )
}

# ─── LLM call wrappers ───────────────────────────────────────────────────────

#' Extract competencies and verbatim text from a clerkship evaluation
#'
#' Calls the OpenAI responses API and parses the JSON output into a structured
#' extraction list. Shared by llm_comp_extract_run() and used as the real-time
#' counterpart of the batch extraction workflow.
#'
#' @param evaluation_text Character string with the evaluation text
#' @param prompt System prompt (extraction instructions)
#' @param model OpenAI model name. Default = llm_default_model
#' @param endpoint Gateway base URL. Default = llm_default_endpoint
#' @param max_output_tokens Output token cap, see llm_build_extract_body().
#'   Default = 2500
#' @param debug Return raw model output text as well. Default = FALSE
#'
#' @import httr2
#' @importFrom jsonlite fromJSON
#' @returns List with:
#'   - statusCode: run status_codes(conn, "llm_comp_extract") for code details
#'   - data: list of extraction items on success (each has cIndex and text), NULL otherwise
#'   - tokens_in, tokens_out: integer token counts
#'   - raw: raw response text if debug = TRUE, otherwise NULL
#' @export
llm_comp_extract <- function(
  evaluation_text,
  prompt,
  model = llm_default_model,
  endpoint = llm_default_endpoint,
  max_output_tokens = 2500L,
  debug = FALSE
) {
  body <- llm_build_extract_body(evaluation_text, prompt, max_output_tokens)
  body$model <- model

  req <- llm_request("/responses", endpoint) |>
    req_headers("Content-Type" = "application/json") |>
    req_body_json(body) |>
    req_error(is_error = ~FALSE) |>
    req_perform()

  if (resp_status(req) != 200) {
    return(list(
      statusCode = 0, data = NULL, tokens_in = NA, tokens_out = NA,
      raw = if (debug) resp_body_string(req) else NULL
    ))
  }

  resp <- resp_body_json(req)
  raw_text <- llm_output_text(resp)
  tokens_in <- resp$usage$input_tokens
  tokens_out <- resp$usage$output_tokens

  if (llm_output_truncated(resp)) {
    return(list(
      statusCode = 3, data = NULL,
      tokens_in = tokens_in, tokens_out = tokens_out,
      raw = if (debug) raw_text else NULL
    ))
  }

  parsed <- tryCatch(
    fromJSON(raw_text, simplifyVector = FALSE),
    error = function(e) NULL
  )

  if (is.null(parsed) || !("extractions" %in% names(parsed))) {
    return(list(
      statusCode = 1, data = NULL,
      tokens_in = tokens_in, tokens_out = tokens_out,
      raw = if (debug) raw_text else NULL
    ))
  }

  data <- parsed$extractions
  for (i in seq_along(data)) data[[i]]$text <- unlist(data[[i]]$text)

  list(
    statusCode = 2, data = data,
    tokens_in = tokens_in, tokens_out = tokens_out,
    raw = if (debug) raw_text else NULL
  )
}

#' Score extracted competencies from a clerkship evaluation
#'
#' Takes the extracted competency texts and asks the LLM to assign a
#' specificity score to each, plus overall utility and sentiment ratings.
#' Shared by llm_comp_score_run() and used as the real-time counterpart of
#' the batch scoring workflow.
#'
#' @param extractions List of extraction items from llm_comp_extract()$data;
#'   each element has cIndex (integer order position within the rubric) and text (character vector)
#' @param prompt System prompt (scoring instructions)
#' @param model OpenAI model name. Default = llm_default_model
#' @param endpoint Gateway base URL. Default = llm_default_endpoint
#' @param max_output_tokens Output token cap, see llm_build_score_body().
#'   Default = 4000
#' @param debug Return raw model output text as well. Default = FALSE
#'
#' @import httr2
#' @importFrom jsonlite fromJSON toJSON
#' @returns List with:
#'   - statusCode: run status_codes(conn, "llm_comp_score") for code details
#'   - data: list with competencies, utility and sentiment on success, NULL otherwise
#'   - tokens_in, tokens_out: integer token counts
#'   - raw: raw response text if debug = TRUE, otherwise NULL
#' @export
llm_comp_score <- function(
  extractions,
  prompt,
  model = llm_default_model,
  endpoint = llm_default_endpoint,
  max_output_tokens = 4000L,
  debug = FALSE
) {
  body <- llm_build_score_body(extractions, prompt, max_output_tokens)
  body$model <- model

  req <- llm_request("/responses", endpoint) |>
    req_headers("Content-Type" = "application/json") |>
    req_body_json(body) |>
    req_error(is_error = ~FALSE) |>
    req_perform()

  if (resp_status(req) != 200) {
    return(list(
      statusCode = 0, data = NULL, tokens_in = NA, tokens_out = NA,
      raw = if (debug) resp_body_string(req) else NULL
    ))
  }

  resp <- resp_body_json(req)
  raw_text <- llm_output_text(resp)
  tokens_in <- resp$usage$input_tokens
  tokens_out <- resp$usage$output_tokens

  if (llm_output_truncated(resp)) {
    return(list(
      statusCode = 3, data = NULL,
      tokens_in = tokens_in, tokens_out = tokens_out,
      raw = if (debug) raw_text else NULL
    ))
  }

  parsed <- tryCatch(
    fromJSON(raw_text, simplifyVector = FALSE),
    error = function(e) NULL
  )

  if (
    is.null(parsed) ||
      !all(c("competencies", "utility", "sentiment") %in% names(parsed))
  ) {
    return(list(
      statusCode = 1, data = NULL,
      tokens_in = tokens_in, tokens_out = tokens_out,
      raw = if (debug) raw_text else NULL
    ))
  }

  list(
    statusCode = 2, data = parsed,
    tokens_in = tokens_in, tokens_out = tokens_out,
    raw = if (debug) raw_text else NULL
  )
}

#' Resolve rule-2 conflicts flagged by dbCompExtractionCheckConflicts()
#'
#' Calls the OpenAI responses API and parses the JSON output into a
#' resolutions list. Shared by the live and (future) batch resolve
#' workflows, mirroring llm_comp_extract()'s structure.
#'
#' @param conflicts_text Formatted CONFLICTS section text (build_resolve_conflicts()$text)
#' @param prompt System prompt (resolve instructions, from prompt_generate_resolve())
#' @param model OpenAI model name. Default = llm_default_model
#' @param endpoint Gateway base URL. Default = llm_default_endpoint
#' @param debug Return raw model output text as well. Default = FALSE
#'
#' @import httr2
#' @importFrom jsonlite fromJSON
#' @returns List with:
#'   - statusCode: run status_codes(conn, "llm_comp_extract") for code details (shared codes)
#'   - data: list with resolutions (each has conflictId and cIndex) on success, NULL otherwise
#'   - tokens_in, tokens_out: integer token counts
#'   - raw: raw response text if debug = TRUE, otherwise NULL
#' @export
llm_comp_resolve <- function(
  conflicts_text,
  prompt,
  model = llm_default_model,
  endpoint = llm_default_endpoint,
  debug = FALSE
) {
  body <- llm_build_resolve_body(conflicts_text, prompt)
  body$model <- model

  req <- llm_request("/responses", endpoint) |>
    req_headers("Content-Type" = "application/json") |>
    req_body_json(body) |>
    req_error(is_error = ~FALSE) |>
    req_perform()

  if (resp_status(req) != 200) {
    return(list(
      statusCode = 0, data = NULL, tokens_in = NA, tokens_out = NA,
      raw = if (debug) resp_body_string(req) else NULL
    ))
  }

  resp <- resp_body_json(req)
  raw_text <- llm_output_text(resp)
  tokens_in <- resp$usage$input_tokens
  tokens_out <- resp$usage$output_tokens

  parsed <- tryCatch(
    fromJSON(raw_text, simplifyVector = FALSE),
    error = function(e) NULL
  )

  if (is.null(parsed) || !("resolutions" %in% names(parsed))) {
    return(list(
      statusCode = 1, data = NULL,
      tokens_in = tokens_in, tokens_out = tokens_out,
      raw = if (debug) raw_text else NULL
    ))
  }

  data <- parsed$resolutions

  list(
    statusCode = 2, data = data,
    tokens_in = tokens_in, tokens_out = tokens_out,
    raw = if (debug) raw_text else NULL
  )
}

#' Re-anchor paraphrased competency evidence to a verbatim span
#'
#' Calls the OpenAI responses API asking, for each non-verbatim quote, for the
#' exact span of the evaluation it refers to (or `null`). Parses the JSON
#' output into an anchors list. Shared by the live and batch re-anchor
#' workflows, mirroring llm_comp_resolve()'s structure.
#'
#' @param reanchor_text Formatted input body (build_reanchor_items()$text)
#' @param prompt System prompt (inst/prompt_comp_reanchor.md contents)
#' @param model OpenAI model name. Default = llm_default_model
#' @param endpoint Gateway base URL. Default = llm_default_endpoint
#' @param debug Return raw model output text as well. Default = FALSE
#'
#' @import httr2
#' @importFrom jsonlite fromJSON
#' @returns List with:
#'   - statusCode: 0 API error, 1 parse error, 2 success (shared with
#'     llm_comp_extract())
#'   - data: list of anchor items on success (each has itemId and anchor,
#'     anchor being a string or NULL), NULL otherwise
#'   - tokens_in, tokens_out: integer token counts
#'   - raw: raw response text if debug = TRUE, otherwise NULL
#' @export
llm_comp_reanchor <- function(
  reanchor_text,
  prompt,
  model = llm_default_model,
  endpoint = llm_default_endpoint,
  debug = FALSE
) {
  body <- llm_build_reanchor_body(reanchor_text, prompt)
  body$model <- model

  req <- llm_request("/responses", endpoint) |>
    req_headers("Content-Type" = "application/json") |>
    req_body_json(body) |>
    req_error(is_error = ~FALSE) |>
    req_perform()

  if (resp_status(req) != 200) {
    return(list(
      statusCode = 0, data = NULL, tokens_in = NA, tokens_out = NA,
      raw = if (debug) resp_body_string(req) else NULL
    ))
  }

  resp <- resp_body_json(req)
  raw_text <- llm_output_text(resp)
  tokens_in <- resp$usage$input_tokens
  tokens_out <- resp$usage$output_tokens

  parsed <- tryCatch(
    fromJSON(raw_text, simplifyVector = FALSE),
    error = function(e) NULL
  )

  if (is.null(parsed) || !("anchors" %in% names(parsed))) {
    return(list(
      statusCode = 1, data = NULL,
      tokens_in = tokens_in, tokens_out = tokens_out,
      raw = if (debug) raw_text else NULL
    ))
  }

  list(
    statusCode = 2, data = parsed$anchors,
    tokens_in = tokens_in, tokens_out = tokens_out,
    raw = if (debug) raw_text else NULL
  )
}

# ─── DB fetch helpers ─────────────────────────────────────────────────────────

#' Blank out verbatim-repeated paragraphs within a single evaluation's text
#'
#' Some evaluations (e.g. a "Clerkship Director's Summative Comments" answer)
#' legitimately quote earlier free-text answers of the same evaluation
#' verbatim as supporting evidence - a normal, expected authoring pattern in
#' this dataset, not a data error (confirmed against the raw source
#' spreadsheet for a real flagged case). Left as-is, the AI extraction prompt
#' sees the same content twice and can end up assigning each physical copy to
#' a different competency, which violates rule 2 ("one competency per quote")
#' even though every individual quote it returns is technically real text.
#'
#' This collapses exact repeats before the text reaches the LLM: splits the
#' text into paragraphs (blank-line separated), normalizes each one (case,
#' whitespace, surrounding quote marks), and blanks out every occurrence
#' after the first of any paragraph at least min_chars long that repeats
#' elsewhere in the same text. Only the LLM's input copy is affected -
#' dbCompExtraction() re-fetches the untouched original text separately via
#' dbGetEvals() to locate/highlight whatever the model ends up quoting, so
#' the surviving (first) occurrence's real position is unaffected.
#'
#' This is a purely mechanical, exact-match pass - it does not catch
#' paraphrased restatements of the same content (different wording, same
#' underlying observation). That gap is deliberately out of scope for now;
#' dbCompExtractionCheckConflicts() remains the post-hoc safety net for
#' whatever still slips through.
#'
#' @param text Evaluation text (plain, as returned by dbGetEvals(html = FALSE))
#' @param min_chars Minimum normalized paragraph length (characters) to
#'   consider for deduplication (default 40) - shorter paragraphs are left
#'   alone even if repeated, since brief generic phrases aren't a real
#'   conflict risk and dropping them could remove real signal
#'
#' @returns The input text with second-and-later occurrences of any
#'   sufficiently long repeated paragraph removed (paragraph breaks
#'   otherwise preserved)
#' @export
dedupe_repeated_paragraphs <- function(text, min_chars = 40) {
  if (is.na(text) || !nzchar(text)) {
    return(text)
  }

  paragraphs <- strsplit(text, "\n\\s*\n")[[1]]
  if (length(paragraphs) <= 1) {
    return(text)
  }

  # dbGetEvals() glues each question's "---question text\n" header onto the
  # first paragraph of its answer (only paragraph breaks within the answer's
  # own free text get a full blank line) - strip that header before
  # comparing, purely for the comparison key, so a later bare re-quote of
  # that first paragraph elsewhere still matches it
  no_header <- sub("^---[^\n]*\n", "", paragraphs)

  norm <- tolower(trimws(gsub(
    "\\s+", " ",
    gsub("[\"'‘’“”]", "", no_header)
  )))

  seen <- character(0)
  keep <- rep(TRUE, length(paragraphs))
  for (i in seq_along(paragraphs)) {
    if (nchar(norm[i]) < min_chars) next
    if (norm[i] %in% seen) {
      keep[i] <- FALSE
    } else {
      seen <- c(seen, norm[i])
    }
  }

  paste(paragraphs[keep], collapse = "\n\n")
}

#' Fetch review info and evaluation text for the extraction step
#'
#' Joins review_assignment with the extraction prompt and full evaluation text.
#' Filters to statusCode == 0 unless force = TRUE.
#' Used by both llm_comp_extract_run() and llm_comp_extract_batch_submit().
#'
#' @param conn DB connection
#' @param review_ids Integer vector of review_assignment IDs
#' @param force Skip statusCode filter. Default = FALSE
#'
#' @import dplyr
#' @returns Data frame with columns review_id, evaluation_id, evaluation, prompt,
#'   or NULL if there is nothing to process. evaluation has verbatim-repeated
#'   paragraphs collapsed via dedupe_repeated_paragraphs() before being sent
#'   to the LLM (see its docs) - this is the prompt input only, not what's
#'   stored/displayed elsewhere.
db_fetch_review_extract <- function(conn, review_ids, force = FALSE) {
  review_info <- tbl(conn, "review_assignment") |>
    filter(id %in% local(review_ids)) |>
    select(review_id = id, statusCode, evaluation_id, rubric_id) |>
    left_join(
      tbl(conn, "rubric") |> select(rubric_id = id, prompt_extract_id),
      by = "rubric_id"
    ) |>
    left_join(
      tbl(conn, "prompt") |> select(prompt_extract_id = id, prompt),
      by = "prompt_extract_id"
    ) |>
    collect()

  if (!force) {
    if (nrow(filter(review_info, statusCode == ra_status[["new"]])) == 0) {
      warning(
        "No new review assignments to process (statusCode 0). ",
        "Use force = TRUE to reprocess."
      )
      return(NULL)
    }
    not_new <- review_info$review_id[review_info$statusCode != ra_status[["new"]]]
    if (length(not_new) > 0) {
      warning(
        length(not_new), " review_assignment(s) skipped (not new): ",
        paste(not_new, collapse = ", ")
      )
      review_info <- filter(review_info, statusCode == ra_status[["new"]])
    }
  }

  review_info <- select(review_info, -statusCode)

  dbGetEvals(review_info$evaluation_id, conn) |>
    select(evaluation_id, evaluation) |>
    mutate(evaluation = vapply(evaluation, dedupe_repeated_paragraphs, character(1))) |>
    left_join(review_info, by = "evaluation_id")
}

#' Fetch review info for the scoring step
#'
#' Joins review_assignment with the scoring prompt. Filters to statusCode 311
#' (extraction complete) unless force = TRUE.
#' Used by both llm_comp_score_run() and llm_comp_score_batch_submit().
#'
#' @param conn DB connection
#' @param review_ids Integer vector of review_assignment IDs
#' @param force Skip statusCode filter. Default = FALSE
#'
#' @import dplyr
#' @returns Data frame with columns review_id, prompt, or NULL if nothing to process
db_fetch_review_score <- function(conn, review_ids, force = FALSE) {
  review_info <- tbl(conn, "review_assignment") |>
    filter(id %in% local(review_ids)) |>
    select(review_id = id, statusCode, rubric_id) |>
    left_join(
      tbl(conn, "rubric") |> select(rubric_id = id, prompt_score_id),
      by = "rubric_id"
    ) |>
    left_join(
      tbl(conn, "prompt") |> select(prompt_score_id = id, prompt),
      by = "prompt_score_id"
    ) |>
    collect()

  if (!force) {
    if (nrow(filter(review_info, statusCode == ra_status[["extracted"]])) == 0) {
      warning(
        "No review assignments ready to score (statusCode 311). ",
        "Run extraction first, or use force = TRUE."
      )
      return(NULL)
    }
    not_ready <- review_info$review_id[review_info$statusCode != ra_status[["extracted"]]]
    if (length(not_ready) > 0) {
      warning(
        length(not_ready), " review_assignment(s) skipped (not extracted): ",
        paste(not_ready, collapse = ", ")
      )
      review_info <- filter(review_info, statusCode == ra_status[["extracted"]])
    }
  }

  select(review_info, -statusCode)
}

#' Fetch review info and current conflicts for the resolve step
#'
#' Joins review_assignment with rubric_id and, for each review, re-runs
#' dbCompExtractionCheckConflicts() to get its current rule-2 conflicts.
#' Filters to statusCode -313 (Extraction conflict) unless force = TRUE.
#' Used by llm_comp_resolve_batch_submit() (the live path keeps this logic
#' inline in llm_comp_resolve_run()).
#'
#' The conflict check is a per-review DB read (no LLM call), so a plain
#' lapply() over review_ids is fine here rather than a single set-based query.
#'
#' @param conn DB connection
#' @param review_ids Integer vector of review_assignment IDs
#' @param force Skip statusCode filter. Default = FALSE
#'
#' @import dplyr
#' @returns Data frame with one row per review: review_id, rubric_id, and a
#'   list-column `conflicts` (the data frame from
#'   dbCompExtractionCheckConflicts()$conflicts). Reviews with no current
#'   conflicts are dropped. NULL if there is nothing to process.
db_fetch_review_resolve <- function(conn, review_ids, force = FALSE) {
  review_info <- tbl(conn, "review_assignment") |>
    filter(id %in% local(review_ids)) |>
    select(review_id = id, statusCode, rubric_id) |>
    collect()

  if (!force) {
    if (nrow(filter(review_info, statusCode == ra_status[["extract_conflict"]])) == 0) {
      warning(
        "No review assignments with a pending extraction conflict ",
        "(statusCode -313). Use force = TRUE to reprocess."
      )
      return(NULL)
    }
    not_pending <- review_info$review_id[review_info$statusCode != ra_status[["extract_conflict"]]]
    if (length(not_pending) > 0) {
      warning(
        length(not_pending), " review_assignment(s) skipped (no pending conflict): ",
        paste(not_pending, collapse = ", ")
      )
      review_info <- filter(review_info, statusCode == ra_status[["extract_conflict"]])
    }
  }

  review_info <- select(review_info, -statusCode)

  review_info$conflicts <- lapply(
    review_info$review_id,
    function(rid) dbCompExtractionCheckConflicts(conn, rid)$conflicts
  )

  has_conflicts <- vapply(review_info$conflicts, function(x) nrow(x) > 0, logical(1))
  if (any(!has_conflicts)) {
    warning(
      sum(!has_conflicts), " review_assignment(s) skipped (no current conflicts): ",
      paste(review_info$review_id[!has_conflicts], collapse = ", ")
    )
    review_info <- review_info[has_conflicts, , drop = FALSE]
  }

  if (nrow(review_info) == 0) return(NULL)

  review_info
}

#' Fetch review info and unplaced competency evidence for the re-anchor step
#'
#' For each review, collects every `competency_text` row that has no located
#' position (`start IS NULL`) - the paraphrased / unlocatable AI quotes - plus
#' the evaluation text rendered the same way the extraction step saw it
#' (`dbGetEvals(html = FALSE)` then `dedupe_repeated_paragraphs()`). Filters to
#' statusCode 1 (Completed) unless `force = TRUE`.
#'
#' Rows already flagged `locate_status = 'unlocated'` are still returned so a
#' later run can retry them; `dbCompReanchorApply()` clears or re-sets the
#' flag based on the new answer.
#'
#' @param conn DB connection
#' @param review_ids Integer vector of review_assignment IDs
#' @param force Skip the statusCode filter. Default = FALSE
#'
#' @import dplyr
#' @returns Data frame with one row per review: `review_id`, `rubric_id`,
#'   `evaluation` (character), and a list-column `items` (data frame:
#'   `itemId`, `competency_text_id`, `competency_name`, `text`). Reviews with
#'   no unplaced rows are dropped. NULL if there is nothing to process.
db_fetch_review_reanchor <- function(conn, review_ids, force = FALSE) {
  review_info <- tbl(conn, "review_assignment") |>
    filter(id %in% local(review_ids)) |>
    select(review_id = id, statusCode, rubric_id) |>
    collect()

  if (!force) {
    if (nrow(filter(review_info, statusCode == ra_status[["completed"]])) == 0) {
      warning(
        "No review assignments at statusCode 1 (Completed) ",
        "among the given IDs. Use force = TRUE to reprocess."
      )
      return(NULL)
    }
    not_ready <- review_info$review_id[review_info$statusCode != ra_status[["completed"]]]
    if (length(not_ready) > 0) {
      warning(
        length(not_ready), " review_assignment(s) skipped (not completed): ",
        paste(not_ready, collapse = ", ")
      )
      review_info <- filter(review_info, statusCode == ra_status[["completed"]])
    }
  }

  review_info <- select(review_info, -statusCode)

  na_rows <- tbl(conn, "competency_score") |>
    filter(review_assignment_id %in% local(review_info$review_id)) |>
    select(competency_score_id = id, review_id = review_assignment_id, competency_id) |>
    inner_join(
      tbl(conn, "competency_text") |>
        filter(is.na(start)) |>
        select(competency_text_id = id, competency_score_id, text_match),
      by = "competency_score_id"
    ) |>
    inner_join(
      tbl(conn, "competency") |> select(competency_id = id, competency_name = name),
      by = "competency_id"
    ) |>
    select(review_id, competency_text_id, competency_name, text = text_match) |>
    collect() |>
    arrange(review_id, competency_text_id)

  if (nrow(na_rows) == 0) {
    warning("No unplaced competency_text rows among the given reviews.")
    return(NULL)
  }

  review_info <- review_info[review_info$review_id %in% na_rows$review_id, , drop = FALSE]

  # Evaluation text as the extraction step saw it (readable rendering, deduped)
  ra_eval <- tbl(conn, "review_assignment") |>
    filter(id %in% local(review_info$review_id)) |>
    select(review_id = id, evaluation_id) |>
    collect()

  evals <- dbGetEvals(unique(ra_eval$evaluation_id), conn) |>
    transmute(
      evaluation_id,
      evaluation = vapply(evaluation, dedupe_repeated_paragraphs, character(1))
    )

  review_info <- review_info |>
    left_join(ra_eval, by = "review_id") |>
    left_join(evals, by = "evaluation_id") |>
    select(-evaluation_id)

  review_info$items <- lapply(review_info$review_id, function(rid) {
    rows <- na_rows[na_rows$review_id == rid, ]
    data.frame(
      itemId = seq_len(nrow(rows)),
      competency_text_id = rows$competency_text_id,
      competency_name = rows$competency_name,
      text = rows$text,
      stringsAsFactors = FALSE
    )
  })

  review_info
}

#' Format the re-anchor request body for one review
#'
#' @param evaluation_text The evaluation text (readable rendering)
#' @param items Data frame with `itemId`, `competency_name`, `text` (the
#'   `items` list-column entry from db_fetch_review_reanchor())
#' @returns Single character string: the evaluation text followed by the
#'   numbered item list, ready to pass as llm_comp_reanchor()'s `reanchor_text`
build_reanchor_items <- function(evaluation_text, items) {
  item_lines <- sprintf(
    "%d. [%s] %s",
    items$itemId, items$competency_name, items$text
  )
  paste0(
    "# EVALUATION TEXT\n\n", evaluation_text,
    "\n\n# ITEMS TO RE-ANCHOR\n\n", paste(item_lines, collapse = "\n\n")
  )
}

#' Fetch extracted competency texts for a set of review assignments
#'
#' Also joins rubric_competency to include comp_order (the cIndex position used
#' when sending extractions to the scoring LLM).
#'
#' Used by both llm_comp_score_run() and llm_comp_score_batch_submit().
#'
#' @param conn DB connection
#' @param review_ids Integer vector of review_assignment IDs
#'
#' @import dplyr
#' @returns Data frame with columns review_assignment_id, competency_id,
#'   comp_order, competency_score_id, text_match
db_fetch_extractions <- function(conn, review_ids) {
  tbl(conn, "competency_score") |>
    filter(review_assignment_id %in% local(review_ids)) |>
    select(review_assignment_id, competency_id, competency_score_id = id) |>
    left_join(
      tbl(conn, "review_assignment") |> select(review_assignment_id = id, rubric_id),
      by = "review_assignment_id"
    ) |>
    left_join(
      tbl(conn, "rubric_competency") |> select(rubric_id, competency_id, comp_order = order),
      by = c("rubric_id", "competency_id")
    ) |>
    left_join(
      tbl(conn, "competency_text") |> select(competency_score_id, text_match),
      by = "competency_score_id"
    ) |>
    collect()
}

#' Fetch utility and sentiment ID lookup maps for a set of rubric IDs
#'
#' Returns a named list (keyed by rubric_id as character). Each element has
#' \code{util} (columns: utility_id, value) and \code{sent}
#' (columns: sentiment_id, value). Used by the scoring pipeline to translate
#' the integer scores returned by the LLM into FK IDs for review_assignment.
#'
#' @param conn DB connection
#' @param rubric_ids Integer vector of rubric IDs
#'
#' @import dplyr
db_fetch_score_maps <- function(conn, rubric_ids) {
  lapply(setNames(rubric_ids, as.character(rubric_ids)), function(rid) {
    list(
      util = tbl(conn, "rubric_utility") |>
        filter(rubric_id == local(rid)) |>
        left_join(
          tbl(conn, "utility") |> select(utility_id = id, value),
          by = "utility_id"
        ) |>
        select(utility_id, value) |>
        collect(),
      sent = tbl(conn, "rubric_sentiment") |>
        filter(rubric_id == local(rid)) |>
        left_join(
          tbl(conn, "sentiment") |> select(sentiment_id = id, value),
          by = "sentiment_id"
        ) |>
        select(sentiment_id, value) |>
        collect()
    )
  })
}

# ─── DB write helpers ─────────────────────────────────────────────────────────

#' Update competency_score.specificity for a single review assignment
#'
#' Used by both llm_comp_score_run() and batch_score_process().
#'
#' @param conn DB connection
#' @param rid review_assignment ID
#' @param competencies List of items with cIndex (order position) and specificity fields
#' @param commit Commit the transaction. Default = FALSE
#'
#' @import dplyr
#' @importFrom sqlife tbl_update
db_write_score_specificity <- function(conn, rid, competencies, commit = FALSE) {
  if (is.null(competencies) || length(competencies) == 0) {
    return(invisible(NULL))
  }

  rubric_id <- tbl(conn, "review_assignment") |>
    filter(id == local(rid)) |>
    pull(rubric_id)

  order_map <- tbl(conn, "rubric_competency") |>
    filter(rubric_id == local(rubric_id)) |>
    select(comp_order = order, competency_id) |>
    collect()

  existing <- tbl(conn, "competency_score") |>
    filter(review_assignment_id == local(rid)) |>
    collect()

  updates <- data.frame(
    comp_order  = sapply(competencies, "[[", "cIndex"),
    specificity = sapply(competencies, function(x) x[["specificity"]] %||% NA_integer_),
    stringsAsFactors = FALSE
  ) |>
    left_join(order_map, by = "comp_order") |>
    left_join(existing |> select(id, competency_id), by = "competency_id") |>
    select(id, specificity)

  # The scoring model sometimes returns a specificity for a competency that
  # wasn't in the extraction set (an out-of-range cIndex, or one it invented) -
  # there's no competency_score row to update, so drop it rather than let
  # tbl_update choke on a NULL / duplicated primary key. Also drop rows with no
  # usable specificity, and collapse any competency scored more than once.
  dropped <- sum(is.na(updates$id) | is.na(updates$specificity))
  updates <- updates |>
    filter(!is.na(id), !is.na(specificity)) |>
    distinct(id, .keep_all = TRUE)
  if (dropped > 0) {
    warning(sprintf(
      "db_write_score_specificity(): review %s - dropped %d unmatched/empty specificity score(s)",
      rid, dropped
    ))
  }

  if (nrow(updates) > 0) {
    tbl_update(updates, conn, "competency_score", returnData = FALSE, commit = commit)
  }
}

#' Record a submitted batch job and link review assignments
#'
#' Inserts a batch record (mode 'batch' with its step), creates batch_review
#' links, and moves the reviews to the step's submitted status (ra_submitted).
#' The per-review outcome is filled in when the batch is processed
#' (db_batch_outcome()).
#'
#' @param conn DB connection
#' @param file_input_id File ID from llm_batch_upload()
#' @param batch_id Batch ID from llm_batch_create()
#' @param review_ids Integer vector of review_assignment IDs in this batch
#' @param step "extract", "resolve", "score" or "reanchor"
#'
#' @importFrom sqlife tbl_insert tbl_update
#' @returns Inserted batch record data frame
db_record_batch <- function(conn, file_input_id, batch_id, review_ids, step) {
  batch_info <- tbl_insert(
    data.frame(
      file_input_id = file_input_id,
      batch_id = batch_id,
      mode = "batch",
      step = step,
      statusCode = 1L,
      n_requests = length(review_ids)
    ),
    conn, "batch"
  )

  tbl_insert(
    data.frame(batch_id = batch_info$id, review_assignment_id = review_ids),
    conn, "batch_review", returnData = FALSE
  )

  tbl_update(
    data.frame(
      id = review_ids,
      statusCode = ra_submitted[[step]],
      modified = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    ),
    conn, "review_assignment", returnData = FALSE, commit = TRUE
  )

  batch_info
}

#' Store the per-review outcome of a processed batch
#'
#' @param conn DB connection
#' @param batch_id Internal batch ID (row id in the batch table)
#' @param outcomes Data frame with id (review_assignment ID), statusCode,
#'   tokens_in and tokens_out
#'
#' @import dplyr
#' @importFrom sqlife tbl_update
#' @returns Nothing
db_batch_outcome <- function(conn, batch_id, outcomes) {
  links <- tbl(conn, "batch_review") |>
    filter(batch_id == local(batch_id)) |>
    select(id, review_assignment_id) |>
    collect()
  upd <- inner_join(
    links,
    select(outcomes, review_assignment_id = id, statusCode, tokens_in, tokens_out),
    by = "review_assignment_id"
  ) |>
    select(-review_assignment_id)
  if (nrow(upd) > 0) {
    tbl_update(upd, conn, "batch_review", returnData = FALSE, commit = FALSE)
  }
  invisible()
}

#' Record a live (synchronous) run like a processed batch
#'
#' Inserts a batch record with mode 'live', the step and statusCode 4
#' (processed), and one batch_review row per attempt with its outcome, so live
#' and batch attempts are counted the same way (db_step_attempts()).
#'
#' @param conn DB connection
#' @param step "extract", "resolve", "score" or "reanchor"
#' @param outcomes Data frame with review_id, statusCode, tokens_in and
#'   tokens_out, one row per attempt
#'
#' @importFrom sqlife tbl_insert
#' @returns Nothing
db_record_live <- function(conn, step, outcomes) {
  if (is.null(outcomes) || nrow(outcomes) == 0) return(invisible())
  now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  batch_info <- tbl_insert(
    data.frame(
      mode = "live",
      step = step,
      statusCode = 4L,
      n_requests = nrow(outcomes),
      checked = now,
      finished = now,
      tokens_in = sum(outcomes$tokens_in, na.rm = TRUE),
      tokens_out = sum(outcomes$tokens_out, na.rm = TRUE)
    ),
    conn, "batch"
  )
  tbl_insert(
    data.frame(
      batch_id = batch_info$id,
      review_assignment_id = outcomes$review_id,
      statusCode = outcomes$statusCode,
      tokens_in = outcomes$tokens_in,
      tokens_out = outcomes$tokens_out
    ),
    conn, "batch_review", returnData = FALSE, commit = TRUE
  )
  invisible()
}

#' Number of tries of a step per review
#'
#' Counts the batch_review rows with an outcome (batch or live) for the step,
#' since the review last went through an earlier step that starts the count
#' over: conflict resolution counts since the last extraction / re-anchor,
#' scoring since the last extraction / resolution / re-anchor. Batches that
#' failed or were discarded have no outcome and don't count.
#'
#' @param conn DB connection
#' @param review_ids Integer vector of review_assignment IDs
#' @param step "extract", "resolve" or "score"
#'
#' @import dplyr
#' @returns Integer vector of tries, in the order of review_ids
db_step_attempts <- function(conn, review_ids, step) {
  resets <- switch(step,
    extract = character(0),
    resolve = c("extract", "reanchor"),
    score = c("extract", "resolve", "reanchor")
  )
  target <- step
  rows <- tbl(conn, "batch_review") |>
    filter(review_assignment_id %in% local(review_ids), !is.na(statusCode)) |>
    inner_join(
      tbl(conn, "batch") |> select(batch_id = id, step),
      by = "batch_id"
    ) |>
    select(id, review_assignment_id, step) |>
    collect()
  counts <- rows |>
    group_by(review_assignment_id) |>
    summarise(
      n = {
        last_reset <- suppressWarnings(max(c(0L, id[step %in% resets])))
        sum(step == target & id > last_reset)
      },
      .groups = "drop"
    )
  as.integer(coalesce(counts$n[match(review_ids, counts$review_assignment_id)], 0L))
}

#' Mark reviews that ran out of attempts
#'
#' Moves AI reviews still at a fixable status whose step has been tried
#' max_attempts times to that step's "gave up" status: extraction failed /
#' truncated -> -319, extraction conflict -> -329 (resolution tries),
#' scoring failed / truncated -> -339.
#'
#' @param conn DB connection
#' @param review_ids Integer vector of review_assignment IDs to check
#' @param max_attempts Tries per step. Default = llm_max_attempts
#' @param before_write Function called once before writing (e.g. a backup)
#'
#' @import dplyr
#' @importFrom sqlife tbl_update
#' @returns Number of reviews moved
db_apply_attempt_limit <- function(
  conn,
  review_ids,
  max_attempts = llm_max_attempts,
  before_write = function() NULL
) {
  st <- ra_status
  rules <- list(
    list(from = st[c("extract_failed", "extract_truncated")], step = "extract",
      to = st[["extract_gave_up"]]),
    list(from = st["extract_conflict"], step = "resolve", to = st[["resolve_gave_up"]]),
    list(from = st[c("score_failed", "score_truncated")], step = "score",
      to = st[["score_gave_up"]])
  )
  n <- 0L
  for (r in rules) {
    ids <- tbl(conn, "review_assignment") |>
      filter(id %in% local(review_ids), statusCode %in% local(unname(r$from))) |>
      pull(id)
    if (length(ids) == 0) next
    done <- ids[db_step_attempts(conn, ids, r$step) >= max_attempts]
    if (length(done) == 0) next
    before_write()
    tbl_update(
      data.frame(
        id = done, statusCode = r$to,
        modified = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
      ),
      conn, "review_assignment", returnData = FALSE, commit = TRUE
    )
    n <- n + length(done)
  }
  n
}

# ─── Batch / review lookups ──────────────────────────────────────────────────

#' Batches holding a set of reviews
#'
#' @param conn DB connection
#' @param review_ids Integer vector of review_assignment IDs
#' @param open_only Only return batches still open (statusCode 1 Submitted,
#'   2 In progress or 3 Completed but not yet processed). Default = FALSE
#'
#' @import dplyr
#' @returns Data frame (id, created, statusCode, n_requests) with the latest
#'   local batch status, ordered by id
db_review_batches <- function(conn, review_ids, open_only = FALSE) {
  batches <- tbl(conn, "batch_review") |>
    filter(review_assignment_id %in% local(review_ids)) |>
    distinct(id = batch_id) |>
    inner_join(tbl(conn, "batch"), by = "id") |>
    select(id, created, statusCode, n_requests)
  if (open_only) batches <- filter(batches, statusCode %in% c(1, 2, 3))
  batches |>
    collect() |>
    arrange(id)
}

#' Pipeline step of an unprocessed batch
#'
#' @param conn DB connection
#' @param batch_id Internal batch ID (row id in the batch table)
#'
#' @import dplyr
#' @returns The batch's step ("extract", "resolve", "score" or "reanchor"), or
#'   NA if unknown or none of its reviews is still at that step's submitted
#'   status (e.g. handled live meanwhile), i.e. nothing to process
db_batch_step <- function(conn, batch_id) {
  step <- tbl(conn, "batch") |>
    filter(id == local(batch_id)) |>
    pull(step)
  if (length(step) != 1 || is.na(step)) return(NA_character_)
  held <- tbl(conn, "batch_review") |>
    filter(batch_id == local(batch_id)) |>
    inner_join(
      tbl(conn, "review_assignment") |>
        filter(statusCode %in% local(c(ra_submitted[[step]], ra_expired[[step]]))) |>
        select(id),
      by = c("review_assignment_id" = "id")
    ) |>
    count() |>
    pull(n)
  if (held == 0) NA_character_ else step
}

#' Review count per statusCode
#'
#' @param conn DB connection
#' @param review_ids Integer vector of review_assignment IDs
#'
#' @import dplyr
#' @returns Data frame (statusCode, n, description), ordered by statusCode
#' @export
db_review_progress <- function(conn, review_ids) {
  codes <- status_codes(conn, "review_assignment") |>
    select(statusCode = code, description)
  tbl(conn, "review_assignment") |>
    filter(id %in% local(review_ids)) |>
    count(statusCode) |>
    collect() |>
    left_join(codes, by = "statusCode") |>
    arrange(statusCode)
}

# ─── Batch status and result parsing ─────────────────────────────────────────

#' Does a batch have results to process?
#'
#' A completed batch (3) does, and so does one that failed (-1) or expired
#' (-2) after part of its requests ran: the API keeps those responses in the
#' output file. Requests missing from the file are requeued by
#' llm_batch_review().
#'
#' @param batch_info One row of the batch table (e.g. from llm_batch_status())
#'
#' @returns TRUE or FALSE
batch_has_results <- function(batch_info) {
  batch_info$statusCode == 3 ||
    (batch_info$statusCode %in% c(-1, -2) && !is.na(batch_info$file_output_id))
}

#' Check and update the status of a batch job
#'
#' Queries the OpenAI batch API and updates the batch table in the database.
#'
#' @param batch_id Internal batch ID (row id in the batch table)
#' @param conn DB connection
#' @param check Query the API for an updated status. Default = TRUE
#' @param endpoint Gateway base URL. Default = llm_default_endpoint
#' @param api_key API key. Default = HUIT_API_NARRATE env var
#'
#' @import httr2
#' @importFrom sqlife tbl_update
#' @returns Updated batch info data frame
#' @export
llm_batch_status <- function(
  batch_id,
  conn,
  check = TRUE,
  endpoint = llm_default_endpoint,
  api_key = Sys.getenv("HUIT_API_NARRATE")
) {
  batch_info <- tbl(conn, "batch") |> filter(id == local(batch_id)) |> collect()

  if (!batch_info$statusCode %in% c(1, 2) || !check) return(batch_info)

  status <- c(
    "validating" = 2, "in_progress" = 2, "finalizing" = 2,
    "completed" = 3, "failed" = -1, "expired" = -2,
    "cancelling" = -3, "cancelled" = -3
  )

  resp <- llm_request(paste0("/batches/", batch_info$batch_id), endpoint, api_key) |>
    req_error(is_error = ~FALSE) |>
    req_perform() |>
    resp_body_json()

  statusCode <- as.integer(status[names(status) == resp$status])
  if (length(statusCode) == 0) {
    stop("Unknown batch status: ", resp$status %||% "<none>")
  }

  batch_update <- data.frame(
    id = batch_id,
    # null until the batch completes
    file_output_id = resp$output_file_id %||% NA_character_,
    checked = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    statusCode = statusCode
  )

  # When the batch ended: completed, or cut off (expired / failed)
  ended_at <- switch(as.character(statusCode),
    "3" = resp$completed_at, "-2" = resp$expired_at, "-1" = resp$failed_at
  )
  if (!is.null(ended_at)) {
    batch_update$finished <- format(
      as.POSIXct(ended_at, origin = "1970-01-01"),
      "%Y-%m-%d %H:%M:%S"
    )
  }

  tbl_update(batch_update, conn, "batch", commit = TRUE)
}

#' Parse raw batch API output into a structured list
#'
#' Converts the raw JSONL output from llm_batch_results() into a named list
#' keyed by custom_id, with review_id, statusCode, parsed data, and token counts.
#' Used by both batch_extract_process() and batch_score_process().
#'
#' @param file_output_id output_file_id from the completed batch status object
#'
#' @importFrom jsonlite fromJSON
#' @importFrom stringr str_extract
#' @returns Named list (one element per custom_id) with:
#'   - review_id: integer extracted from the custom_id
#'   - statusCode: run status_codes(conn, "batch_results_preprocess") for code details
#'   - data: parsed JSON object on success, NULL otherwise
#'   - tokens_in, tokens_out: integer token counts
batch_results_preprocess <- function(file_output_id) {
  raw <- llm_batch_results(file_output_id)

  lapply(names(raw), function(id) {
    r <- raw[[id]]
    review_id <- str_extract(id, "\\d+$") |> as.integer()

    if (is.null(r)) {
      return(list(
        review_id = review_id, statusCode = -1,
        data = NULL, tokens_in = NA, tokens_out = NA
      ))
    }

    rb <- r$response$body
    raw_text <- llm_output_text(rb)
    tokens_in <- rb$usage$input_tokens
    tokens_out <- rb$usage$output_tokens

    if (llm_output_truncated(rb)) {
      return(list(
        review_id = review_id, statusCode = -3,
        data = NULL, tokens_in = tokens_in, tokens_out = tokens_out
      ))
    }

    parsed <- tryCatch(
      fromJSON(raw_text, simplifyVector = FALSE),
      error = function(e) NULL
    )

    if (is.null(parsed)) {
      return(list(
        review_id = review_id, statusCode = -2,
        data = NULL, tokens_in = tokens_in, tokens_out = tokens_out
      ))
    }

    list(
      review_id = review_id, statusCode = 2,
      data = parsed, tokens_in = tokens_in, tokens_out = tokens_out
    )
  }) |>
    setNames(names(raw))
}
