# Process raw evaluation data into a format that fits the project database
#
# Pipeline (each step can be used on its own):
#   eval_read_raw()        read a raw data file, every column as text
#   eval_standardise()     map raw columns to database fields and fix types
#   eval_split_tables()    split into the database tables, identified by
#                          natural keys (no database ids yet)
#   dbImportEvaluations()  add one or more datasets to a database, keeping
#                          only new, non-redundant data and reporting any
#                          conflicts with what is already there
#
# Natural keys used to recognise data that is already in the database:
#   student     learner_anon_id
#   evaluator   original_evaluator_id + acad_title (title can change over time)
#   clerkship   clerkship + location
#   rotation    student + clerkship + rotation_date
#   evaluation  rotation + original_evaluator_id + summary_flg
#               (one evaluation per person and type for a student's rotation.
#               Timestamps are not used: answers can be saved at different
#               times and records re-saved later. The evaluator's title is
#               not used either as it can change over time)
#   question    question text
#   answer      evaluation + question

# ---- Column mapping and standardisation ----

#' Default mapping between database fields and raw evaluation data columns
#'
#' Named character vector: names are the fields used by the NARRATE database,
#' values the column names in the raw data. Raw column names are matched
#' ignoring case, spaces and punctuation (e.g. "FIRST NBME SCORE" matches
#' "first_nbme_score"). Pass a (partial) vector with the same structure to
#' the `col_map` argument of [eval_standardise()] or [dbImportEvaluations()]
#' to override individual entries for a dataset with different column names.
#'
#' @export
eval_col_map_default <- c(
  rowid = "ROWID",
  clerkship = "CLERKSHIP",
  submission_date = "SUBMISSION_DATE",
  location = "LOCATION",
  acad_yr = "ACAD_YR",
  rotation_date = "ROTATION_DATE",
  summary_flg = "SUMMARY_FLG",
  evaluator = "EVALUATOR",
  original_evaluator_id = "EVALUATOR_ID",
  acad_title = "ACAD_TITLE",
  learner_anon_id = "LEARNER_ANON_ID",
  pce_assign = "PCE_ASSIGN",
  society = "SOCIETY",
  acad_prog = "ACAD_PROG",
  acad_prog_trk = "ACAD_PROG_TRK",
  gender = "GENDER",
  urim_flg = "URIM_FLG",
  age = "AGE",
  first_nbme_score = "FIRST NBME SCORE",
  question = "QUESTION",
  answer_txt = "ANSWER_TXT",
  answer_txt_redacted = "ANSWER_TXT_REDACTED"
)

# Fields that may be absent from the raw data (filled with NA)
eval_fields_optional <- c("answer_txt", "rowid", "age", "first_nbme_score")

# Fields that can not be missing for any row
eval_fields_required_values <- c(
  "learner_anon_id",
  "original_evaluator_id",
  "evaluator",
  "clerkship",
  "rotation_date",
  "summary_flg",
  "question",
  "submission_date"
)

# Student attributes that are compared between datasets (age is not, as it
# depends on the extract date; see birth_year_min / birth_year_max)
eval_student_fields <- c(
  "pce_assign",
  "society",
  "acad_prog",
  "acad_prog_trk",
  "gender",
  "urim_flg"
)

#' Read a raw evaluation data file
#'
#' All columns are read as text so no values are silently coerced (e.g. a
#' "No Score" in a numeric column). Type conversion happens explicitly in
#' [eval_standardise()].
#'
#' @param path Path to an .xlsx, .xls or .csv file
#' @param sheet (Default = 1) Sheet name or number for Excel files
#'
#' @returns A data frame with all columns as character
#' @export
#'
eval_read_raw <- function(path, sheet = 1) {
  if (!file.exists(path)) {
    stop("File not found: ", path)
  }
  ext <- tolower(sub(".*\\.", "", basename(path)))
  if (ext %in% c("xlsx", "xls")) {
    readxl::read_excel(path, sheet = sheet, col_types = "text")
  } else if (ext == "csv") {
    utils::read.csv(
      path,
      colClasses = "character",
      check.names = FALSE,
      na.strings = c("", "NA")
    )
  } else {
    stop("Unsupported file type '.", ext, "' (use .xlsx, .xls or .csv)")
  }
}

#' Normalise column names for matching (case, spaces, punctuation)
#' @noRd
eval_norm_name <- function(x) {
  gsub("[^a-z0-9]", "", tolower(x))
}

#' Match database fields to raw data columns
#'
#' Useful to check which raw columns will be used before importing a dataset
#' with an unfamiliar layout.
#'
#' @param raw Data frame with raw evaluation data
#' @param col_map (Default = NULL) Named character vector overriding entries
#' of [eval_col_map_default]
#'
#' @returns A data frame with one row per database field, the raw column it
#' was matched to (NA if none), whether the field is required, and an
#' example value
#' @export
#'
eval_col_map_check <- function(raw, col_map = NULL) {
  map <- eval_col_map_default
  if (!is.null(col_map)) {
    unknown <- setdiff(names(col_map), names(map))
    if (length(unknown) > 0) {
      stop("Unknown database field(s) in col_map: ", paste(unknown, collapse = ", "))
    }
    map[names(col_map)] <- col_map
  }

  raw_norm <- eval_norm_name(colnames(raw))
  matched <- vapply(
    map,
    function(x) {
      idx <- which(raw_norm == eval_norm_name(x))
      if (length(idx) == 1) colnames(raw)[idx] else NA_character_
    },
    character(1)
  )

  example <- vapply(
    matched,
    function(x) {
      if (is.na(x)) {
        return(NA_character_)
      }
      val <- raw[[x]][!is.na(raw[[x]])]
      if (length(val) == 0) NA_character_ else substr(as.character(val[1]), 1, 50)
    },
    character(1)
  )

  data.frame(
    field = names(map),
    raw_column = unname(matched),
    required = !names(map) %in% eval_fields_optional,
    example = unname(example),
    row.names = NULL
  )
}

#' Parse a numeric column, reporting values that are not numbers
#' @noRd
eval_parse_num <- function(x, field) {
  if (is.numeric(x)) {
    return(as.numeric(x))
  }
  x <- trimws(as.character(x))
  x[x == ""] <- NA
  out <- suppressWarnings(as.numeric(x))
  bad <- unique(x[!is.na(x) & is.na(out)])
  if (length(bad) > 0) {
    warning(
      field,
      ": non-numeric value(s) set to missing: ",
      paste0('"', bad, '"', collapse = ", "),
      call. = FALSE
    )
  }
  out
}

#' Parse a date(time) column given as Date/POSIXct, Excel serial number or
#' text in one of the common formats
#' @noRd
eval_parse_datetime <- function(x, field, date_only = FALSE) {
  fmt_out <- if (date_only) "%Y-%m-%d" else "%Y-%m-%d %H:%M:%S"

  if (inherits(x, "POSIXt")) {
    return(format(x, fmt_out))
  }
  if (inherits(x, "Date")) {
    return(format(x, "%Y-%m-%d"))
  }

  x <- trimws(as.character(x))
  x[x == ""] <- NA
  out <- as.POSIXct(rep(NA_real_, length(x)), tz = "UTC")

  # Excel serial numbers (what readxl returns for date cells read as text)
  num <- suppressWarnings(as.numeric(x))
  serial <- !is.na(num)
  out[serial] <- as.POSIXct(
    round(num[serial] * 86400),
    origin = "1899-12-30",
    tz = "UTC"
  )

  # Text dates; longest formats first because strptime ignores trailing text
  formats <- c(
    "%Y-%m-%d %H:%M:%OS",
    "%Y-%m-%d %H:%M",
    "%Y-%m-%d",
    "%m/%d/%Y %H:%M:%OS",
    "%m/%d/%Y %H:%M",
    "%m/%d/%Y"
  )
  for (f in formats) {
    todo <- is.na(out) & !is.na(x)
    if (!any(todo)) {
      break
    }
    out[todo] <- as.POSIXct(x[todo], format = f, tz = "UTC")
  }

  bad <- unique(x[is.na(out) & !is.na(x)])
  if (length(bad) > 0) {
    stop(
      field,
      ": could not parse date value(s): ",
      paste0('"', utils::head(bad, 5), '"', collapse = ", ")
    )
  }

  format(out, fmt_out, tz = "UTC")
}

#' Standardise raw evaluation data to the fields and types of the database
#'
#' Renames columns according to `col_map` and converts every field to the
#' type used in the database:
#' - ids (`rowid`, `original_evaluator_id`) to integer, e.g. "215435.0" -> 215435
#' - `submission_date` to "YYYY-MM-DD HH:MM:SS", `rotation_date` to
#'   "YYYY-MM-DD" (Excel serial numbers, ISO and m/d/Y text are accepted)
#' - `summary_flg` to 1 (Y) / 0 (N), `acad_yr` to text ("2024")
#' - `age` and `first_nbme_score` to numeric; non-numeric values such as
#'   "No Score" become NA with a warning
#'
#' @param raw Data frame with raw evaluation data (e.g. from [eval_read_raw()])
#' @param col_map (Default = NULL) Named character vector overriding entries
#' of [eval_col_map_default], e.g. `c(original_evaluator_id = "EVAL_ID")`
#'
#' @import dplyr
#'
#' @returns A tibble with one row per answer and the database fields as
#' columns, in the original row order
#' @export
#'
eval_standardise <- function(raw, col_map = NULL) {
  map_check <- eval_col_map_check(raw, col_map)

  missing_fields <- map_check |> filter(is.na(raw_column), required)
  if (nrow(missing_fields) > 0) {
    stop(
      "Required field(s) not found in the raw data: ",
      paste0(
        missing_fields$field,
        " (expected column '",
        eval_col_map_default[missing_fields$field],
        "')",
        collapse = ", "
      ),
      "\nAvailable columns: ",
      paste(colnames(raw), collapse = ", "),
      "\nUse col_map = c(<field> = '<raw column>') to map them"
    )
  }

  get_col <- function(field) {
    col <- map_check$raw_column[map_check$field == field]
    if (is.na(col)) rep(NA, nrow(raw)) else raw[[col]]
  }
  as_txt <- function(field) {
    x <- as.character(get_col(field))
    x[!is.na(x) & trimws(x) == ""] <- NA
    x
  }
  as_int <- function(field) {
    x <- eval_parse_num(get_col(field), field)
    if (any(!is.na(x) & x != round(x))) {
      stop(field, ": expected whole numbers but found decimals")
    }
    as.integer(x)
  }

  summary_flg <- toupper(trimws(as.character(get_col("summary_flg"))))
  summary_flg <- case_when(
    summary_flg %in% c("Y", "YES", "1", "TRUE") ~ 1L,
    summary_flg %in% c("N", "NO", "0", "FALSE") ~ 0L,
    TRUE ~ NA_integer_
  )

  std <- tibble(
    rowid = as_int("rowid"),
    learner_anon_id = as_txt("learner_anon_id"),
    pce_assign = as_txt("pce_assign"),
    society = as_txt("society"),
    acad_prog = as_txt("acad_prog"),
    acad_prog_trk = as_txt("acad_prog_trk"),
    gender = as_txt("gender"),
    urim_flg = as_txt("urim_flg"),
    age = eval_parse_num(get_col("age"), "age"),
    original_evaluator_id = as_int("original_evaluator_id"),
    evaluator = as_txt("evaluator"),
    acad_title = as_txt("acad_title"),
    clerkship = as_txt("clerkship"),
    location = as_txt("location"),
    rotation_date = eval_parse_datetime(
      get_col("rotation_date"),
      "rotation_date",
      date_only = TRUE
    ),
    first_nbme_score = eval_parse_num(
      get_col("first_nbme_score"),
      "first_nbme_score"
    ),
    summary_flg = summary_flg,
    acad_yr = as.character(as_int("acad_yr")),
    question = as_txt("question"),
    submission_date = eval_parse_datetime(
      get_col("submission_date"),
      "submission_date"
    ),
    answer_txt = as_txt("answer_txt"),
    answer_txt_redacted = as_txt("answer_txt_redacted")
  )

  # Rows missing values that the database requires
  missing <- std |>
    mutate(.row = row_number()) |>
    filter(if_any(all_of(eval_fields_required_values), is.na))
  if (nrow(missing) > 0) {
    stop(
      nrow(missing),
      " row(s) are missing required values (",
      paste(eval_fields_required_values, collapse = ", "),
      "). First rows: ",
      paste(utils::head(missing$.row, 10), collapse = ", "),
      ". Note that summary_flg must be Y/N"
    )
  }

  std
}

# ---- Split into database tables ----

#' Approximate birth year range from an age at a given date
#'
#' Someone aged `age` at `extract_date` was born in year(extract_date) - age
#' or the year before (birthdays are unknown).
#' @noRd
eval_birth_years <- function(age, extract_date) {
  if (is.null(extract_date) || is.na(extract_date)) {
    return(list(min = rep(NA_integer_, length(age)), max = rep(NA_integer_, length(age))))
  }
  y <- as.integer(format(as.Date(extract_date), "%Y"))
  list(
    min = as.integer(y - floor(age) - 1),
    max = as.integer(y - floor(age))
  )
}

#' Stop if a natural key is not unique within a dataset
#' @noRd
eval_check_unique <- function(df, key, what) {
  dup <- df |>
    group_by(across(all_of(key))) |>
    filter(n() > 1) |>
    ungroup()
  if (nrow(dup) > 0) {
    stop(
      "Inconsistent ",
      what,
      " data within the dataset: the same ",
      paste(key, collapse = " + "),
      " has different values. Example:\n",
      paste(utils::capture.output(print(as.data.frame(utils::head(dup, 4)))), collapse = "\n")
    )
  }
  invisible(TRUE)
}

#' Split standardised evaluation data into the database tables
#'
#' Each table is identified by its natural key instead of database ids, so
#' the result can be compared against an existing database. See the top of
#' `R/data.R` for the keys used. Stops if the dataset is internally
#' inconsistent (e.g. one student with two different genders).
#'
#' @param std Standardised data from [eval_standardise()]
#' @param extract_date (Default = NA) Date the dataset was extracted; ages
#' are relative to this date and are converted into a birth year range.
#' NA skips the birth year calculation
#' @param redacted_only (Default = TRUE) Drop the unredacted `answer_txt`
#'
#' @import dplyr
#'
#' @returns A named list of tibbles: student, evaluator, clerkship, rotation,
#' evaluation, question and answer
#' @export
#'
eval_split_tables <- function(std, extract_date = NA, redacted_only = TRUE) {
  rot_key <- c("learner_anon_id", "clerkship", "location", "rotation_date")
  eval_key <- c(rot_key, "original_evaluator_id", "summary_flg")

  birth <- eval_birth_years(std$age, extract_date)

  student <- std |>
    mutate(birth_year_min = birth$min, birth_year_max = birth$max) |>
    distinct(
      learner_anon_id,
      across(all_of(eval_student_fields)),
      age,
      birth_year_min,
      birth_year_max
    )
  eval_check_unique(student, "learner_anon_id", "student")

  evaluator <- std |> distinct(original_evaluator_id, evaluator, acad_title)
  eval_check_unique(evaluator, c("original_evaluator_id", "acad_title"), "evaluator")

  clerkship <- std |> distinct(clerkship, location)

  rotation <- std |> distinct(across(all_of(rot_key)), first_nbme_score)
  eval_check_unique(rotation, rot_key, "rotation")

  # An evaluation is complete when all of its questions were answered
  evaluation <- std |>
    group_by(across(all_of(eval_key))) |>
    mutate(
      complete = as.integer(
        (summary_flg[1] == 1 & n() > 3) | (summary_flg[1] == 0 & n() > 2)
      )
    ) |>
    ungroup() |>
    distinct(across(all_of(eval_key)), acad_title, acad_yr, complete)
  eval_check_unique(evaluation, eval_key, "evaluation")

  question <- std |> distinct(question)

  answer <- std |>
    select(
      all_of(eval_key),
      question,
      submission_date,
      if (redacted_only) NULL else "answer_txt",
      answer_txt_redacted,
      rowid
    ) |>
    distinct()
  eval_check_unique(answer, c(eval_key, "question"), "answer")

  list(
    student = student,
    evaluator = evaluator,
    clerkship = clerkship,
    rotation = rotation,
    evaluation = evaluation,
    question = question,
    answer = answer
  )
}

# ---- Import into a database ----

#' Conflict types reported by dbImportEvaluations()
#'
#' Conflicts with an `argument` need a decision ("keep" or "update") passed
#' to [dbImportEvaluations()]; if one occurs without a decision, nothing is
#' imported. The others follow a fixed policy and are reported as warnings.
#'
#' @export
eval_conflict_types <- dplyr::tibble(
  type = c(
    "evaluator_name",
    "student_attribute",
    "rotation_value",
    "birth_year",
    "evaluation_exists",
    "duplicate_evaluation",
    "rotation_fill",
    "possible_duplicate"
  ),
  argument = c(
    "evaluator_conflict",
    "student_conflict",
    "rotation_conflict",
    "birth_year_conflict",
    NA,
    NA,
    NA,
    NA
  ),
  description = c(
    "An evaluator id has a different name than in the database",
    "A student has different attributes (society, gender, ...) than in the database",
    "A rotation has a different first_nbme_score than in the database",
    "The birth year range of a student does not overlap with the one in the database",
    "An evaluation already exists (same student rotation, evaluator and type) but differs, e.g. re-saved or edited later; the existing one is always kept",
    "A new evaluation looks like a copy of an existing one of the same rotation (most answers identical) but by another evaluator; it is still inserted",
    "A missing first_nbme_score in the database is filled in with the new value",
    "A new answer has the exact same text as an existing answer for that student"
  )
)

#' Add the import provenance table and columns to an existing database
#'
#' Adds the `import` table, `answer.import_id` and
#' `student.birth_year_min` / `student.birth_year_max` if they don't exist
#' yet. Only adds; no existing data is changed. Databases created from the
#' current `inst/narrate.sql` already have them. Changes are part of the
#' current transaction (if any) so call `dbFinish(conn)` to commit.
#'
#' @param conn NARRATE database connection
#'
#' @import RSQLite
#'
#' @returns TRUE invisibly if anything was changed, FALSE if not
#' @export
#'
dbMigrateImport <- function(conn) {
  changed <- FALSE

  if (!"import" %in% dbListTables(conn)) {
    dbExecute(
      conn,
      'CREATE TABLE "import" (
  "id" INTEGER PRIMARY KEY AUTOINCREMENT,
  "timestamp" TEXT DEFAULT (datetime(\'now\', \'localtime\')),
  "source" TEXT NOT NULL,
  "md5" TEXT,
  "extract_date" TEXT,
  "n_rows" INTEGER,
  "n_evaluations_new" INTEGER,
  "n_answers_new" INTEGER,
  "note" TEXT
)'
    )
    changed <- TRUE
  }

  add_col <- function(table, column, definition) {
    if (!column %in% dbListFields(conn, table)) {
      dbExecute(
        conn,
        sprintf('ALTER TABLE "%s" ADD COLUMN "%s" %s', table, column, definition)
      )
      changed <<- TRUE
    }
  }
  add_col("student", "birth_year_min", "INTEGER")
  add_col("student", "birth_year_max", "INTEGER")
  add_col("answer", "import_id", 'INTEGER REFERENCES "import"("id")')

  invisible(changed)
}

#' Guess the extract date from a file name like `..._07242025.xlsx`
#' @noRd
eval_extract_date_from_name <- function(name) {
  if (is.na(name)) {
    return(as.Date(NA))
  }
  digits <- regmatches(basename(name), gregexpr("\\d{8}", basename(name)))[[1]]
  for (d in rev(digits)) {
    for (f in c("%m%d%Y", "%Y%m%d")) {
      date <- as.Date(d, format = f)
      if (!is.na(date) && as.integer(format(date, "%Y")) %in% 2000:2100) {
        return(date)
      }
    }
  }
  as.Date(NA)
}

#' Collect evaluation data from the database by natural key (lazy query)
#' @noRd
db_eval_flat <- function(conn) {
  tbl(conn, "answer") |>
    select(
      answer_id = id,
      evaluation_id,
      question_id,
      submission_date,
      answer_txt_redacted,
      rowid,
      import_id
    ) |>
    inner_join(
      tbl(conn, "question") |> select(question_id = id, question),
      by = "question_id"
    ) |>
    inner_join(
      tbl(conn, "evaluation") |>
        select(evaluation_id = id, rotation_id, evaluator_id, summary_flg, acad_yr),
      by = "evaluation_id"
    ) |>
    inner_join(
      tbl(conn, "evaluator") |>
        select(evaluator_id = id, original_evaluator_id, acad_title),
      by = "evaluator_id"
    ) |>
    inner_join(
      tbl(conn, "rotation") |>
        select(rotation_id = id, student_id, clerkship_id, rotation_date),
      by = "rotation_id"
    ) |>
    inner_join(
      tbl(conn, "student") |> select(student_id = id, learner_anon_id),
      by = "student_id"
    ) |>
    inner_join(
      tbl(conn, "clerkship") |> select(clerkship_id = id, clerkship, location),
      by = "clerkship_id"
    )
}

#' Compare fields between incoming (x) and database (x.db) columns
#' @noRd
eval_diff_fields <- function(df, fields, suffix = ".db") {
  lapply(fields, function(f) {
    new <- as.character(df[[f]])
    old <- as.character(df[[paste0(f, suffix)]])
    same <- (is.na(new) & is.na(old)) | (!is.na(new) & !is.na(old) & new == old)
    tibble(.row = which(!same), field = f, existing = old[!same], incoming = new[!same])
  }) |>
    bind_rows()
}

#' Normalise text for duplicate detection (quotes, whitespace, case)
#' @noRd
eval_norm_text <- function(x) {
  x <- gsub("[\u201c\u201d\u201e\u2033]", '"', x)
  x <- gsub("[\u2018\u2019\u2032]", "'", x)
  x <- gsub("\\s+", " ", x)
  tolower(trimws(x))
}

#' Find new evaluations that duplicate an existing one
#'
#' A new evaluation is a duplicate when an existing evaluation of the same
#' rotation and type (summary or not), but by another evaluator, shares at
#' least half of its answers (compared after normalising quotes, whitespace
#' and case; answers shorter than `min_chars` are ignored). Summaries quoting
#' a non-summary evaluation are therefore not considered duplicates.
#' @noRd
eval_find_duplicates <- function(conn, new, inc_ans, eval_key, min_chars = 30) {
  empty <- tibble(
    rotation_id = integer(),
    original_evaluator_id = integer(),
    summary_flg = integer(),
    existing_id = integer(),
    n_same = integer(),
    n_answers = integer(),
    key = character()
  )
  if (nrow(new) == 0) {
    return(empty)
  }

  existing <- tbl(conn, "answer") |>
    select(evaluation_id, answer_txt_redacted) |>
    inner_join(
      tbl(conn, "evaluation") |> select(evaluation_id = id, rotation_id, summary_flg),
      by = "evaluation_id"
    ) |>
    filter(rotation_id %in% local(unique(new$rotation_id))) |>
    collect() |>
    mutate(txt = eval_norm_text(answer_txt_redacted)) |>
    filter(nchar(txt) >= min_chars) |>
    distinct(existing_id = evaluation_id, rotation_id, summary_flg, txt)
  if (nrow(existing) == 0) {
    return(empty)
  }

  ans <- inc_ans |>
    semi_join(new, by = eval_key) |>
    mutate(txt = eval_norm_text(answer_txt_redacted))
  n_answers <- ans |> count(across(all_of(eval_key)), name = "n_answers")

  ans |>
    filter(nchar(txt) >= min_chars) |>
    inner_join(existing, by = c("rotation_id", "summary_flg", "txt")) |>
    count(across(all_of(eval_key)), existing_id, name = "n_same") |>
    inner_join(n_answers, by = eval_key) |>
    filter(n_same >= n_answers / 2) |>
    group_by(across(all_of(eval_key))) |>
    slice_max(n_same, n = 1, with_ties = FALSE) |>
    ungroup() |>
    left_join(
      new |> select(all_of(eval_key), learner_anon_id, clerkship, rotation_date),
      by = eval_key
    ) |>
    mutate(
      key = paste(
        learner_anon_id,
        clerkship,
        rotation_date,
        original_evaluator_id,
        ifelse(summary_flg == 1, "summary", "not summary"),
        sep = " | "
      )
    ) |>
    select(all_of(names(empty)))
}

#' Insert rows if there are any, return inserted rows with their id
#' @noRd
eval_insert <- function(df, conn, table) {
  if (nrow(df) == 0) {
    return(NULL)
  }
  tbl_insert(as.data.frame(df), conn, table, commit = FALSE)
}

#' Import one standardised dataset into the database (inside a transaction)
#' @noRd
eval_import_one <- function(conn, src, decisions, log, redacted_only) {
  tables <- src$tables
  counts <- list()
  conflict <- function(type, key, field, existing, incoming, action) {
    if (length(key) == 0) {
      return(invisible())
    }
    arg <- eval_conflict_types$argument[eval_conflict_types$type == type]
    decision <- if (is.na(arg)) "policy" else (decisions[[arg]] %||% NA_character_)
    log$conflicts[[length(log$conflicts) + 1]] <- tibble(
      source = src$label,
      type = type,
      key = as.character(key),
      field = field,
      existing = as.character(existing),
      incoming = as.character(incoming),
      decision = decision,
      action = action
    )
  }
  decide <- function(arg) identical(decisions[[arg]], "update")

  # Register this import
  import <- eval_insert(
    tibble(
      source = src$label,
      md5 = src$md5,
      extract_date = as.character(src$extract_date),
      n_rows = nrow(src$std)
    ),
    conn,
    "import"
  )
  imp_id <- import$id

  # --- Students
  db <- tbl(conn, "student") |> collect()
  inc <- tables$student
  new <- anti_join(inc, db, by = "learner_anon_id")
  eval_insert(new, conn, "student")
  counts$student_new <- nrow(new)

  both <- inner_join(inc, db, by = "learner_anon_id", suffix = c("", ".db"))
  d <- eval_diff_fields(both, eval_student_fields)
  if (nrow(d) > 0) {
    upd <- decide("student_conflict")
    conflict(
      "student_attribute",
      both$learner_anon_id[d$.row],
      d$field,
      d$existing,
      d$incoming,
      if (upd) "updated" else "kept existing"
    )
    if (upd) {
      for (f in unique(d$field)) {
        rows <- both[d$.row[d$field == f], ]
        tbl_update(
          data.frame(id = rows$id, rows[[f]]) |> setNames(c("id", f)),
          conn,
          "student",
          commit = FALSE
        )
      }
    }
  }

  # Birth year: narrow the range when both are known, fill when unknown
  birth <- both |>
    filter(!is.na(birth_year_min)) |>
    mutate(
      lo = pmax(birth_year_min, birth_year_min.db),
      hi = pmin(birth_year_max, birth_year_max.db),
      status = case_when(
        is.na(birth_year_min.db) ~ "fill",
        lo > hi ~ "conflict",
        lo != birth_year_min.db | hi != birth_year_max.db ~ "narrow",
        TRUE ~ "same"
      )
    )
  bc <- birth |> filter(status == "conflict")
  if (nrow(bc) > 0) {
    upd <- decide("birth_year_conflict")
    conflict(
      "birth_year",
      bc$learner_anon_id,
      "birth_year_min-max",
      paste0(bc$birth_year_min.db, "-", bc$birth_year_max.db),
      paste0(bc$birth_year_min, "-", bc$birth_year_max),
      if (upd) "updated" else "kept existing"
    )
  }
  birth_upd <- birth |>
    filter(
      status %in% c("fill", "narrow") |
        (status == "conflict" & decide("birth_year_conflict"))
    ) |>
    transmute(
      id,
      birth_year_min = if_else(status == "narrow", lo, birth_year_min),
      birth_year_max = if_else(status == "narrow", hi, birth_year_max)
    )
  if (nrow(birth_upd) > 0) {
    tbl_update(as.data.frame(birth_upd), conn, "student", commit = FALSE)
  }
  counts$student_birth_year_updated <- nrow(birth_upd)

  student_ids <- tbl(conn, "student") |>
    select(student_id = id, learner_anon_id) |>
    collect()

  # --- Evaluators
  db <- tbl(conn, "evaluator") |> collect()
  inc <- tables$evaluator

  # Name differences for the same original id (any title)
  names_db <- db |>
    group_by(original_evaluator_id) |>
    summarise(evaluator.db = paste(unique(evaluator), collapse = " / "))
  name_diff <- inc |>
    distinct(original_evaluator_id, evaluator) |>
    inner_join(names_db, by = "original_evaluator_id") |>
    filter(evaluator != evaluator.db)
  if (nrow(name_diff) > 0) {
    upd <- decide("evaluator_conflict")
    conflict(
      "evaluator_name",
      name_diff$original_evaluator_id,
      "evaluator",
      name_diff$evaluator.db,
      name_diff$evaluator,
      if (upd) "updated" else "kept existing"
    )
    if (upd) {
      rows <- db |>
        inner_join(
          name_diff |> select(original_evaluator_id, new_name = evaluator),
          by = "original_evaluator_id"
        )
      tbl_update(
        data.frame(id = rows$id, evaluator = rows$new_name),
        conn,
        "evaluator",
        commit = FALSE
      )
    } else {
      # New rows (e.g. new title) of this evaluator get the existing name
      keep <- db |>
        distinct(original_evaluator_id, .keep_all = TRUE) |>
        select(original_evaluator_id, name_db = evaluator)
      inc <- inc |>
        left_join(keep, by = "original_evaluator_id") |>
        mutate(evaluator = if_else(
          original_evaluator_id %in% name_diff$original_evaluator_id,
          name_db,
          evaluator
        )) |>
        select(-name_db)
    }
  }

  # New (original id, title) combinations inherit a known core faculty start
  cf_start <- db |>
    filter(!is.na(core_faculty_start)) |>
    distinct(original_evaluator_id, core_faculty_start) |>
    group_by(original_evaluator_id) |>
    filter(n() == 1) |>
    ungroup()
  new <- anti_join(inc, db, by = c("original_evaluator_id", "acad_title")) |>
    left_join(cf_start, by = "original_evaluator_id")
  eval_insert(new, conn, "evaluator")
  counts$evaluator_new <- nrow(new)

  evaluator_ids <- tbl(conn, "evaluator") |>
    select(evaluator_id = id, original_evaluator_id, acad_title, core_faculty_start) |>
    collect()

  # --- Clerkships
  db <- tbl(conn, "clerkship") |> collect()
  new <- anti_join(tables$clerkship, db, by = c("clerkship", "location"))
  eval_insert(new, conn, "clerkship")
  counts$clerkship_new <- nrow(new)

  clerkship_ids <- tbl(conn, "clerkship") |>
    select(clerkship_id = id, clerkship, location) |>
    collect()

  # --- Rotations
  rot_key <- c("student_id", "clerkship_id", "rotation_date")
  inc <- tables$rotation |>
    inner_join(student_ids, by = "learner_anon_id") |>
    inner_join(clerkship_ids, by = c("clerkship", "location"))
  db <- tbl(conn, "rotation") |> collect()

  new <- anti_join(inc, db, by = rot_key) |>
    select(student_id, clerkship_id, rotation_date, first_nbme_score)
  eval_insert(new, conn, "rotation")
  counts$rotation_new <- nrow(new)

  both <- inner_join(inc, db, by = rot_key, suffix = c("", ".db")) |>
    mutate(key = paste(learner_anon_id, clerkship, rotation_date, sep = " | "))
  fill <- both |> filter(is.na(first_nbme_score.db), !is.na(first_nbme_score))
  conflict(
    "rotation_fill",
    fill$key,
    "first_nbme_score",
    fill$first_nbme_score.db,
    fill$first_nbme_score,
    "filled in"
  )
  differ <- both |>
    filter(
      !is.na(first_nbme_score.db),
      !is.na(first_nbme_score),
      first_nbme_score != first_nbme_score.db
    )
  upd <- decide("rotation_conflict")
  conflict(
    "rotation_value",
    differ$key,
    "first_nbme_score",
    differ$first_nbme_score.db,
    differ$first_nbme_score,
    if (upd) "updated" else "kept existing"
  )
  rot_upd <- bind_rows(fill, if (upd) differ) |> select(id, first_nbme_score)
  if (nrow(rot_upd) > 0) {
    tbl_update(as.data.frame(rot_upd), conn, "rotation", commit = FALSE)
  }
  counts$rotation_updated <- nrow(rot_upd)

  rotation_ids <- tbl(conn, "rotation") |>
    select(rotation_id = id, student_id, clerkship_id, rotation_date) |>
    collect() |>
    inner_join(student_ids, by = "student_id") |>
    inner_join(clerkship_ids, by = "clerkship_id") |>
    select(rotation_id, learner_anon_id, clerkship, location, rotation_date)

  # --- Questions
  db <- tbl(conn, "question") |> collect()
  new <- anti_join(tables$question, db, by = "question")
  eval_insert(new, conn, "question")
  counts$question_new <- nrow(new)
  question_ids <- tbl(conn, "question") |>
    select(question_id = id, question) |>
    collect()

  # --- Evaluations
  rot_nat <- c("learner_anon_id", "clerkship", "location", "rotation_date")
  eval_key <- c("rotation_id", "original_evaluator_id", "summary_flg")
  inc <- tables$evaluation |>
    inner_join(rotation_ids, by = rot_nat) |>
    inner_join(evaluator_ids, by = c("original_evaluator_id", "acad_title"))
  db <- tbl(conn, "evaluation") |>
    select(evaluation_id = id, rotation_id, evaluator_id, summary_flg, acad_yr) |>
    inner_join(
      tbl(conn, "evaluator") |> select(id, original_evaluator_id, acad_title),
      by = c("evaluator_id" = "id")
    ) |>
    collect()

  # Core faculty status for new evaluations, only if this has been set up
  # in the database (see dbAddCoreFaculty)
  has_cf <- any(!is.na(evaluator_ids$core_faculty_start))
  new <- anti_join(inc, db, by = eval_key) |>
    mutate(
      core_faculty = if (has_cf) {
        as.integer(!is.na(core_faculty_start) & rotation_date >= core_faculty_start)
      } else {
        NA_integer_
      }
    )

  inc_ans <- tables$answer |>
    inner_join(rotation_ids, by = rot_nat) |>
    inner_join(question_ids, by = "question")

  # Evaluations that look like a copy of an existing one by another
  # evaluator are reported, but still inserted (different person / time)
  dup_eval <- eval_find_duplicates(conn, new, inc_ans, eval_key)
  conflict(
    "duplicate_evaluation",
    dup_eval$key,
    "answer_txt_redacted",
    paste("evaluation id", dup_eval$existing_id),
    paste0(dup_eval$n_same, "/", dup_eval$n_answers, " answers (near) identical"),
    "inserted"
  )

  new_eval <- eval_insert(
    new |> select(rotation_id, evaluator_id, summary_flg, complete, acad_yr, core_faculty),
    conn,
    "evaluation"
  )
  counts$evaluation_new <- nrow(new)

  # --- Answers
  # Answers of new evaluations are inserted
  if (nrow(new) > 0) {
    new_map <- new |>
      select(all_of(eval_key)) |>
      mutate(evaluation_id = new_eval$id)
    new_ans <- inc_ans |>
      inner_join(new_map, by = eval_key) |>
      mutate(import_id = imp_id)

    # Heuristic: identical text already stored for the same student
    long_txt <- new_ans |>
      filter(!is.na(answer_txt_redacted), nchar(answer_txt_redacted) >= 30)
    if (nrow(long_txt) > 0) {
      dup <- db_eval_flat(conn) |>
        filter(learner_anon_id %in% local(unique(long_txt$learner_anon_id))) |>
        select(learner_anon_id, answer_txt_redacted, answer_id) |>
        collect() |>
        inner_join(long_txt, by = c("learner_anon_id", "answer_txt_redacted"))
      conflict(
        "possible_duplicate",
        paste0(dup$learner_anon_id, " | rowid ", dup$rowid),
        "answer_txt_redacted",
        paste("answer id", dup$answer_id),
        substr(dup$answer_txt_redacted, 1, 60),
        "inserted"
      )
    }

    eval_insert(
      new_ans |>
        select(
          question_id,
          evaluation_id,
          submission_date,
          any_of("answer_txt"),
          answer_txt_redacted,
          rowid,
          import_id
        ),
      conn,
      "answer"
    )
  }
  counts$answer_new <- if (nrow(new) > 0) nrow(new_ans) else 0L

  # Existing evaluations are never changed; identical ones are skipped
  # silently (and claimed for provenance if they had none yet), differences
  # are reported
  exist <- inner_join(inc, db, by = eval_key, suffix = c("", ".db"))
  counts$evaluation_skipped <- nrow(exist)
  counts$answer_skipped <- 0L
  if (nrow(exist) > 0) {
    ans_inc <- inc_ans |>
      inner_join(exist |> select(all_of(eval_key), evaluation_id), by = eval_key) |>
      select(evaluation_id, question_id, submission_date, answer_txt_redacted, rowid)
    ans_db <- tbl(conn, "answer") |>
      filter(evaluation_id %in% local(exist$evaluation_id)) |>
      select(
        answer_id = id,
        evaluation_id,
        question_id,
        submission_date,
        answer_txt_redacted,
        rowid,
        import_id
      ) |>
      collect()
    cmp <- full_join(
      ans_inc,
      ans_db,
      by = c("evaluation_id", "question_id"),
      suffix = c("", ".db")
    )
    counts$answer_skipped <- nrow(ans_inc)

    # Field differences for questions answered in both, and questions that
    # are only answered on one side
    matched <- cmp |> filter(!is.na(answer_id), !is.na(submission_date))
    ans_diff <- eval_diff_fields(
      matched,
      c("submission_date", "answer_txt_redacted", "rowid")
    ) |>
      mutate(evaluation_id = matched$evaluation_id[.row])
    missing_q <- cmp |>
      filter(is.na(answer_id) | is.na(submission_date)) |>
      transmute(
        evaluation_id,
        field = "question",
        existing = if_else(is.na(answer_id), "absent", "present"),
        incoming = if_else(is.na(submission_date), "absent", "present")
      )
    ev_diff <- eval_diff_fields(exist, c("acad_title", "acad_yr")) |>
      mutate(evaluation_id = exist$evaluation_id[.row])
    all_diff <- bind_rows(ans_diff, missing_q, ev_diff)

    if (nrow(all_diff) > 0) {
      keys <- exist |>
        transmute(
          evaluation_id,
          key = paste(
            learner_anon_id,
            clerkship,
            rotation_date,
            original_evaluator_id,
            ifelse(summary_flg == 1, "summary", "not summary"),
            sep = " | "
          )
        )
      rep_diff <- all_diff |>
        group_by(evaluation_id, field) |>
        summarise(
          existing = paste(unique(existing), collapse = "; "),
          incoming = paste(unique(incoming), collapse = "; "),
          .groups = "drop"
        ) |>
        left_join(keys, by = "evaluation_id") |>
        mutate(key = paste0(key, " (evaluation id ", evaluation_id, ")"))
      conflict(
        "evaluation_exists",
        rep_diff$key,
        rep_diff$field,
        rep_diff$existing,
        rep_diff$incoming,
        "kept existing"
      )
    }

    # Provenance for identical answers without an import yet (legacy data)
    claim <- matched |>
      filter(is.na(import_id), !evaluation_id %in% all_diff$evaluation_id) |>
      transmute(id = answer_id, import_id = imp_id)
    if (nrow(claim) > 0) {
      tbl_update(as.data.frame(claim), conn, "answer", commit = FALSE)
    }
    counts$answer_provenance_claimed <- nrow(claim)
  }

  tbl_update(
    data.frame(
      id = imp_id,
      n_evaluations_new = counts$evaluation_new,
      n_answers_new = counts$answer_new
    ),
    conn,
    "import",
    commit = FALSE
  )

  # --- Sanity check: newly inserted answers match the input exactly
  if (counts$answer_new > 0) {
    check_cols <- c(
      "learner_anon_id",
      "clerkship",
      "location",
      "rotation_date",
      "original_evaluator_id",
      "acad_title",
      "summary_flg",
      "acad_yr",
      "question",
      "submission_date",
      "answer_txt_redacted",
      "rowid"
    )
    stored <- db_eval_flat(conn) |>
      filter(import_id == !!imp_id) |>
      select(all_of(check_cols)) |>
      collect()
    expected <- src$std |>
      semi_join(
        new |> select(learner_anon_id, clerkship, location, rotation_date, original_evaluator_id, summary_flg),
        by = c("learner_anon_id", "clerkship", "location", "rotation_date", "original_evaluator_id", "summary_flg")
      ) |>
      select(all_of(check_cols)) |>
      distinct()
    sort_all <- function(x) {
      x |>
        mutate(across(everything(), as.character)) |>
        arrange(across(everything()))
    }
    if (
      nrow(stored) != nrow(expected) ||
        !isTRUE(all.equal(sort_all(stored), sort_all(expected), check.attributes = FALSE))
    ) {
      stop(
        "Sanity check failed for ",
        src$label,
        ": the stored data does not match the input. Nothing was imported."
      )
    }
  }

  counts$import_id <- imp_id
  counts
}

#' Import evaluation data into a NARRATE database
#'
#' Adds one or more datasets to an existing database, only keeping data that
#' is new: rows already present (matched on natural keys, see `R/data.R`) are
#' skipped, and existing evaluations are never changed or removed, so
#' existing reviews stay valid. Datasets are processed in order of extract
#' date, so the oldest version of an evaluation is the one that is kept.
#'
#' The import runs in two passes. First everything is imported in a
#' transaction that is rolled back, to collect conflicts (see
#' [eval_conflict_types]). If any conflict needs a decision that was not
#' given, the function stops and nothing is changed. Otherwise, a backup of
#' the database is made and the import is repeated and committed. Every
#' import is recorded in the `import` table and new answers link to it via
#' `answer.import_id`. Re-importing a dataset that is already in the
#' database adds nothing.
#'
#' Ages are assumed to be relative to the extract date and are stored as a
#' birth year range (`student.birth_year_min` / `birth_year_max`), which is
#' narrowed down with every dataset.
#'
#' @param dbPath Path to an existing NARRATE database (see [narrate_init()]
#' or `dbSetup()` to create one)
#' @param data Dataset(s) to import: a vector of file paths (.xlsx / .csv), a
#' data frame, or a list of those. Name list elements to label data frames
#' in the `import` table
#' @param extract_date (Default = NULL) Date each dataset was extracted, one
#' per dataset or a single value. NULL takes it from the file name (e.g.
#' `..._07242025.xlsx`) and errors if that fails. NA skips the birth year
#' calculation for that dataset
#' @param col_map (Default = NULL) Named character vector overriding the raw
#' column names in [eval_col_map_default]
#' @param redacted_only (Default = TRUE) Only store the redacted answer text
#' @param evaluator_conflict,student_conflict,rotation_conflict,birth_year_conflict
#' (Default = NULL) Decision for each conflict type: "keep" the database
#' value or "update" it with the new one. Only needed when such a conflict
#' occurs; see [eval_conflict_types]
#' @param backup (Default = TRUE) Back up the database before writing
#' @param backup_dir (Default = tempdir()) Folder for the backup. Note that
#' the system temp folder may be cleared on restart
#' @param dry_run (Default = FALSE) Only report what would be imported and
#' which conflicts occur, without changing anything
#' @param verbose (Default = TRUE) Show progress messages
#'
#' @import dplyr
#' @import RSQLite
#' @importFrom sqlife dbGetConn dbFinish tbl_insert tbl_update
#'
#' @returns Invisibly, a list with
#' - summary: counts per dataset (new / skipped / updated rows per table)
#' - conflicts: one row per conflict with the decision and action taken
#' - backup: path to the backup (NULL if none was made)
#' @export
#'
dbImportEvaluations <- function(
  dbPath,
  data,
  extract_date = NULL,
  col_map = NULL,
  redacted_only = TRUE,
  evaluator_conflict = NULL,
  student_conflict = NULL,
  rotation_conflict = NULL,
  birth_year_conflict = NULL,
  backup = TRUE,
  backup_dir = tempdir(),
  dry_run = FALSE,
  verbose = TRUE
) {
  if (!file.exists(dbPath)) {
    stop("No database found at ", dbPath, ". Create one first with narrate_init() or dbSetup()")
  }

  decisions <- list(
    evaluator_conflict = evaluator_conflict,
    student_conflict = student_conflict,
    rotation_conflict = rotation_conflict,
    birth_year_conflict = birth_year_conflict
  )
  for (arg in names(decisions)) {
    if (!is.null(decisions[[arg]]) && !decisions[[arg]] %in% c("keep", "update")) {
      stop(arg, " must be NULL, 'keep' or 'update'")
    }
  }

  # --- Prepare all datasets before touching the database
  if (is.data.frame(data) || is.character(data)) {
    data <- if (is.data.frame(data)) list(data) else as.list(data)
  }
  if (is.null(extract_date)) {
    extract_date <- rep(list(NULL), length(data))
  } else if (length(extract_date) == 1) {
    extract_date <- rep(list(extract_date), length(data))
  } else if (length(extract_date) == length(data)) {
    extract_date <- as.list(extract_date)
  } else {
    stop("extract_date must have length 1 or one value per dataset")
  }

  sources <- lapply(seq_along(data), function(i) {
    d <- data[[i]]
    label <- names(data)[i]
    if (is.character(d)) {
      path <- d
      if (is.null(label) || label == "") label <- basename(path)
      md5 <- unname(tools::md5sum(path))
      raw <- eval_read_raw(path)
    } else {
      path <- NA
      if (is.null(label) || label == "") label <- paste("data frame", i)
      md5 <- NA_character_
      raw <- d
    }

    ed <- extract_date[[i]]
    if (is.null(ed)) {
      ed <- eval_extract_date_from_name(path)
      if (is.na(ed)) {
        stop(
          "Could not determine the extract date of ",
          label,
          ". Set extract_date (or NA to skip the birth year calculation)"
        )
      }
    }
    ed <- as.Date(ed)
    if (is.na(ed)) {
      warning(label, ": no extract date, so birth years are not calculated", call. = FALSE)
    }

    std <- eval_standardise(raw, col_map)
    list(
      label = label,
      md5 = md5,
      extract_date = ed,
      std = std,
      tables = eval_split_tables(std, ed, redacted_only)
    )
  })

  ord <- order(sapply(sources, function(s) as.numeric(s$extract_date)), na.last = TRUE)
  sources <- sources[ord]

  run <- function(commit) {
    log <- new.env()
    log$conflicts <- list()
    conn <- dbGetConn(dbPath)
    dbBegin(conn)
    dbMigrateImport(conn)

    imported_md5 <- tbl(conn, "import") |> pull(md5)
    summary <- list()
    for (src in sources) {
      if (!is.na(src$md5) && src$md5 %in% imported_md5) {
        if (!commit) {
          warning(src$label, " was imported before (same file), skipping it", call. = FALSE)
        }
        next
      }
      if (verbose) {
        message(if (commit) "Importing " else "Checking ", src$label)
      }
      counts <- eval_import_one(conn, src, decisions, log, redacted_only)
      summary[[src$label]] <- as_tibble(counts) |> mutate(source = src$label, .before = 1)
    }

    conflicts <- bind_rows(log$conflicts)
    if (nrow(conflicts) == 0) {
      conflicts <- tibble(
        source = character(),
        type = character(),
        key = character(),
        field = character(),
        existing = character(),
        incoming = character(),
        decision = character(),
        action = character()
      )
    }
    undecided <- conflicts |> filter(is.na(decision))

    dbFinish(conn, commit = commit && nrow(undecided) == 0)
    summary <- bind_rows(summary)
    if (nrow(summary) == 0) {
      summary <- tibble(source = character())
    }
    list(summary = summary, conflicts = conflicts, undecided = undecided)
  }

  # --- Pass 1: dry run to detect conflicts
  result <- run(commit = FALSE)

  if (nrow(result$undecided) > 0) {
    need <- result$undecided |>
      count(type) |>
      left_join(eval_conflict_types, by = "type")
    print(as.data.frame(result$undecided |> select(-decision, -action)))
    stop(
      "Conflicts found that need a decision, nothing was imported:\n",
      paste0(
        "- ", need$n, " x ", need$type, ": ", need$description,
        "\n  -> set ", need$argument, " = 'keep' or 'update'",
        collapse = "\n"
      ),
      "\nUse dry_run = TRUE to get the full conflict table"
    )
  }

  if (nrow(result$summary) == 0) {
    if (verbose) message("Nothing new to import")
    result$undecided <- NULL
    result$backup <- NULL
    return(invisible(result))
  }

  if (dry_run) {
    if (verbose) message("Dry run: nothing was changed")
    result$undecided <- NULL
    result$backup <- NULL
    return(invisible(result))
  }

  # --- Pass 2: backup and import for real
  backup_path <- NULL
  if (backup) {
    backup_path <- file.path(
      backup_dir,
      paste0(
        sub("\\.[^.]*$", "", basename(dbPath)),
        "_pre-import_",
        format(Sys.time(), "%Y%m%d-%H%M%S"),
        ".db"
      )
    )
    src_conn <- dbConnect(SQLite(), dbPath)
    dst_conn <- dbConnect(SQLite(), backup_path)
    sqliteCopyDatabase(src_conn, dst_conn)
    dbDisconnect(src_conn)
    dbDisconnect(dst_conn)
    if (verbose) message("Backup saved to ", backup_path)
  }

  result <- run(commit = TRUE)
  result$undecided <- NULL
  result$backup <- backup_path

  if (nrow(result$conflicts) > 0) {
    n <- result$conflicts |> count(type, action)
    warning(
      "Conflicts during import (see $conflicts of the result for details):\n",
      paste0("- ", n$n, " x ", n$type, ": ", n$action, collapse = "\n"),
      call. = FALSE
    )
  }

  if (verbose) {
    message("Import finished")
    print(as.data.frame(result$summary))
  }

  invisible(result)
}
