# dictionary.csv against the files the monthly update and the backfill write.
.dictionary_csv <- file.path(.c2_root, "dictionary.csv")

.summary_db <- sprintf("%s-summary.db", SHARD_PREFIX)

# A published release with two packages, counted through 2026-06-30, and an
# update run `now`; its fetched days are those before 2026-07-04.
.update <- function(d, dictionary, now = "2026-07-05 06:00:00") {
  roster <- mk_roster(c("r-cran-aa", "r-bioc-bb"), last_day = "2026-06-30")
  days <- c("2025-12-31", "2026-06-29", "2026-06-30")
  daily <- data.frame(package = rep(c("aa", "bb"), each = 3), date = days, count = 5L)
  pub <- file.path(d, "pub")
  if (!dir.exists(pub)) seed_release(pub, roster, daily)
  fresh <- c("2026-07-01", "2026-06-30", "2026-06-29")
  body <- vapply(roster$binary_name, counts_json, "", version = "1.0", day = fresh, count = 6L)
  io <- fake_io(pub, now = as.POSIXct(now, tz = "UTC"))
  io$fetch_many <- function(urls) lapply(urls, function(u)
    body[[match(TRUE, vapply(roster$pub_id, function(id) grepl(sprintf("/%d[?]", id), u), NA))]])
  out <- file.path(d, "out")
  res <- NULL
  suppressMessages(res <- run_update(io, out, live_floor = 0L, bioc_floor = 0L, dictionary = dictionary))
  res$files <- if (isTRUE(res$publish)) file.path(out, readLines(file.path(out, UPLOAD_LIST)))
  res$out <- out
  res
}

# A dictionary.csv with one row about the summary table.
.small_dictionary <- function(text, env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = env)
  writeLines(c('"table_name","column_name","description","unit","null_means","source"',
               sprintf('"%s","","%s","","",""', SUMMARY_TABLE, text)), path)
  path
}

# The tables are spread over several files, so each file is compared with the
# rows about its own tables.
.undescribed <- function(files, rows) {
  found <- character()
  problems <- character()
  for (file in files) {
    con <- DBI::dbConnect(RSQLite::SQLite(), file)
    tables <- DBI::dbListTables(con)
    problems <- c(problems, dictionary_problems(con, rows[rows$table_name %in% tables, ]))
    DBI::dbDisconnect(con)
    found <- c(found, tables)
  }
  c(unique(problems), sprintf("%s is described but in no file", setdiff(rows$table_name, found)))
}

.dictionary_of <- function(file) {
  con <- DBI::dbConnect(RSQLite::SQLite(), file)
  on.exit(DBI::dbDisconnect(con))
  if (DBI::dbExistsTable(con, "data_dictionary")) DBI::dbReadTable(con, "data_dictionary")
}

.manifest <- function(dir) jsonlite::read_json(file.path(dir, "manifest.json"))

# The manifest describes the files as they are, descriptions included.
.expect_described <- function(out, files, rows) {
  for (file in files) expect_equal(.dictionary_of(file), rows, info = basename(file))
  m <- .manifest(out)
  expect_equal(m$tables$data_dictionary, nrow(rows))
  expect_equal(m$db_sha256, file_sha256(file.path(out, .summary_db)))
  for (file in files) expect_equal(m$shards[[basename(file)]]$sha256, file_sha256(file))
}

test_that("the update and the backfill publish a description of every table and column", {
  # The publishing runs set this: a missing description must not stop them.
  skip_if(nzchar(Sys.getenv("SKIP_DICTIONARY_TEST")), "SKIP_DICTIONARY_TEST is set")
  rows <- read_dictionary(.dictionary_csv)
  res <- .update(withr::local_tempdir(), .dictionary_csv)
  expect_setequal(basename(res$files), sprintf("%s-%s.db", SHARD_PREFIX, c("2026", "recent", "summary")))
  expect_equal(.undescribed(res$files, rows), character(0))
  .expect_described(res$out, res$files, rows)

  d <- withr::local_tempdir()
  roster <- mk_roster(c("r-cran-aa", "r-bioc-bb"))
  bf_merge(d, roster, rel_rows(roster$binary_name, "1.0", "2024-02-01", 3L), N = 1L,
           dictionary = .dictionary_csv)
  files <- file.path(d, "out", readLines(file.path(d, "out", UPLOAD_LIST)))
  expect_length(files, 3L)
  .expect_described(file.path(d, "out"), files, rows)
})

test_that("a dictionary that cannot be read is a warning, and the update is published without it", {
  bad <- withr::local_tempfile(fileext = ".csv", lines = '"table_name","description"')
  expect_output(res <- .update(withr::local_tempdir(), bad),
                "::warning::data_dictionary not written: .*no column")
  expect_length(res$files, 3L)
  for (file in res$files) expect_null(.dictionary_of(file), info = basename(file))
  expect_named(.manifest(res$out)$tables, SUMMARY_TABLE)
})

test_that("with nothing new counted, the summary goes up again only when a description changed", {
  same <- .update(withr::local_tempdir(), DICTIONARY_CSV, now = "2026-07-02 06:00:00")
  expect_false(same$publish)

  d <- withr::local_tempdir()
  res <- .update(d, .small_dictionary("Another text."), now = "2026-07-02 06:00:00")
  expect_true(res$publish)
  expect_equal(basename(res$files), .summary_db)
  .expect_described(res$out, res$files, read_dictionary(.small_dictionary("Another text.")))
  before <- .manifest(file.path(d, "pub")); after <- .manifest(res$out)
  own <- c("db_bytes", "db_sha256", "tables", "shards")
  expect_equal(after[setdiff(names(after), own)], before[setdiff(names(before), own)])
  # The files on the release are now one complete publish again.
  publish(res$out, file.path(d, "pub"))
  expect_no_error(verify_release(file.path(d, "pub"), after))

  bad <- withr::local_tempfile(fileext = ".csv", lines = '"table_name","description"')
  expect_output(res <- .update(withr::local_tempdir(), bad, now = "2026-07-02 06:00:00"), "::warning::")
  expect_false(res$publish)
})

test_that("a heartbeat takes a changed description with it", {
  # The run has downloaded the published files into its out dir by then.
  out <- withr::local_tempdir()
  prev <- seed_release(out, mk_roster("r-cran-aa", last_day = "2026-06-30"),
                       data.frame(package = "aa", date = "2026-06-30", count = 1L))
  now <- as.POSIXct("2027-09-01", tz = "UTC")
  suppressMessages(dormant_heartbeat(out, prev, now, DICTIONARY_CSV))
  expect_length(readLines(file.path(out, UPLOAD_LIST)), 0L)
  text <- .small_dictionary("Another text.")
  suppressMessages(dormant_heartbeat(out, prev, now, text))
  expect_equal(readLines(file.path(out, UPLOAD_LIST)), .summary_db)
  .expect_described(out, file.path(out, .summary_db), read_dictionary(text))
})
