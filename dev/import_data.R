# Import raw evaluation data into a NARRATE database
#
# Works for any starting point:
# - The database does not exist (or is an empty file): it is created from
#   inst/narrate.sql and all files are imported
# - The database exists: only new, non-redundant data is added (see
#   ?dbImportEvaluations). Files that were imported before are skipped and
#   a backup is made before anything is written
#
# Files are always processed from oldest to newest extract date (taken from
# the file name, e.g. ..._07242025.xlsx), whatever order they are listed in.
#
# This only adds evaluation data. Reviewers, rubric prompts and review
# assignments are not created; use narrate_init() for a fully seeded new
# database instead.

# ARGUMENTS
# *********
db_path <- "local/narrate.db"
files <- c(
  "local/raw_data/BIDMC_Med_Neuro_SPE_Comments_Dataset_07242025.xlsx",
  "local/raw_data/BIDMC_Med_Neuro_SPE_Comments_Dataset_11242026.xlsx"
)

# Decisions for conflicts with existing data: NULL, "keep" or "update".
# Leave NULL until a dry run shows such a conflict (see eval_conflict_types)
evaluator_conflict <- "update"
student_conflict <- NULL
rotation_conflict <- NULL
birth_year_conflict <- NULL

dry_run <- FALSE # Set to FALSE to actually import
backup_dir <- "local/backup" # Where the backup of an existing database goes

# SETUP
# *****
pkgload::load_all()

missing_files <- files[!file.exists(files)]
if (length(missing_files) > 0) {
  stop("File(s) not found: ", paste(missing_files, collapse = ", "))
}

# Decide whether to start from scratch or add to an existing database
db_tables <- if (file.exists(db_path)) {
  conn <- dbGetConn(db_path)
  tables <- RSQLite::dbListTables(conn)
  dbFinish(conn)
  tables
} else {
  character(0)
}

if (length(db_tables) == 0) {
  message("No database at ", db_path, ": starting from scratch")
  if (dry_run) {
    # Dry run on a temporary new database so nothing is created yet
    target <- tempfile(fileext = ".db")
  } else {
    if (file.exists(db_path)) {
      file.remove(db_path) # empty file without any tables
    }
    target <- db_path
  }
  dbSetup(target, "inst/narrate.sql")
  has_data <- FALSE
} else if (!"evaluation" %in% db_tables) {
  stop(db_path, " is not a NARRATE database (no evaluation table)")
} else {
  target <- db_path
  conn <- dbGetConn(db_path)
  n_answers <- tbl(conn, "answer") |> count() |> pull(n)
  dbFinish(conn)
  has_data <- n_answers > 0
  message(
    "Existing database at ",
    db_path,
    " with ",
    n_answers,
    " answers: ",
    if (has_data) "adding new data only" else "importing into empty database"
  )
}

# IMPORT
# ******
result <- dbImportEvaluations(
  target,
  files,
  evaluator_conflict = evaluator_conflict,
  student_conflict = student_conflict,
  rotation_conflict = rotation_conflict,
  birth_year_conflict = birth_year_conflict,
  backup = has_data,
  backup_dir = backup_dir,
  dry_run = dry_run
)

# Overview of what was (or would be) imported and all reported conflicts
result$summary
result$conflicts |> count(source, type, action)
# View(result$conflicts)

if (dry_run && target != db_path) {
  file.remove(target)
}

# Check the import history of the database
if (!dry_run) {
  conn <- dbGetConn(db_path)
  print(tbl(conn, "import") |> collect())
  dbFinish(conn)
}
