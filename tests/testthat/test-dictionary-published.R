# dictionary.csv against the files run_update() writes.
.dictionary_csv <- file.path(.copr_root, "dictionary.csv")

# A first run over two chroots, and the paths of the files it leaves for the
# release.
.first_run <- function(out, dictionary) {
  io <- list(
    release_exists = function() FALSE,
    fetch_overview = function() rbind(parsed_row("fedora-43", "x86_64", 1000, 5),
                                      parsed_row("fedora-44", "x86_64", 2000, 7)),
    now            = function() as.POSIXct("2026-06-11 05:30:00", tz = "UTC"))
  file.path(out, run_update(io, out, dictionary = dictionary)$changed_shards)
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

test_that("the run publishes a description of every table and column", {
  # The daily job sets this: a missing description must not cost the day.
  skip_if(nzchar(Sys.getenv("SKIP_DICTIONARY_TEST")), "SKIP_DICTIONARY_TEST is set")
  out <- withr::local_tempdir()
  files <- .first_run(out, .dictionary_csv)
  expect_setequal(basename(files), c("copr-downloads-2026.db", "copr-downloads-recent.db",
                                     "copr-downloads-summary.db"))
  rows <- read_dictionary(.dictionary_csv)
  expect_equal(.undescribed(files, rows), character(0))
  for (file in files) expect_equal(.dictionary_of(file), rows, info = basename(file))
  manifest <- jsonlite::read_json(file.path(out, "manifest.json"))
  expect_equal(manifest$tables$data_dictionary, nrow(rows))
  expect_equal(manifest$db_sha256, file_sha256(file.path(out, "copr-downloads-summary.db")))
})

test_that("a dictionary that cannot be read is a warning, and the day is published without it", {
  bad <- withr::local_tempfile(fileext = ".csv", lines = '"table_name","description"')
  out <- withr::local_tempdir()
  expect_output(files <- .first_run(out, bad), "::warning::data_dictionary not written: .*no column")
  expect_length(files, 3L)
  for (file in files) expect_null(.dictionary_of(file), info = basename(file))
  manifest <- jsonlite::read_json(file.path(out, "manifest.json"))
  expect_named(manifest$tables, "copr_downloads_summary")
})
