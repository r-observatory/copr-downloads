# The daily job runs the suite before the update. A column without a description
# must fail a pull request there, and never cost the day.
.workflow <- function(file) {
  yaml::read_yaml(normalizePath(file.path("..", "..", ".github", "workflows", file)))
}
.suite_step <- function(steps) {
  suite <- Filter(function(x) identical(x$run, "Rscript tests/testthat.R"), steps)
  expect_length(suite, 1L)
  suite[[1]]
}
.packages <- function(steps) {
  Filter(function(x) isTRUE(grepl("setup-r-dependencies", x$uses)), steps)[[1]]$with$packages
}

test_that("a missing description fails a pull request and not the daily run", {
  daily <- .workflow("update.yml")$jobs$update$steps
  expect_equal(.suite_step(daily)$env$SKIP_DICTIONARY_TEST, "true")

  wf <- .workflow("test.yml")
  on <- if (!is.null(wf[["on"]])) wf[["on"]] else wf[["TRUE"]]
  expect_setequal(names(on), c("pull_request", "push"))
  expect_equal(on$push$branches, "main")
  expect_null(.suite_step(wf$jobs$test$steps)$env)
  # The same packages as the daily job.
  expect_equal(.packages(wf$jobs$test$steps), .packages(daily))
})

# The publish step as GitHub runs it, against the fake release of helper-publish.R.
.publish_step <- "Publish changed shards to \"current\" release"
.shards <- c("copr-downloads-2026.db", "copr-downloads-recent.db", "copr-downloads-summary.db")
.old <- list("copr-downloads-2026.db" = "old year", "copr-downloads-recent.db" = "old recent",
             "copr-downloads-summary.db" = "old summary", "manifest.json" = "{}")

# What update.R leaves in out/: the changed files and the manifest that names them.
.new_out <- function(changed = .shards) {
  manifest <- jsonlite::toJSON(list(changed_shards = as.list(changed)), auto_unbox = TRUE)
  c(stats::setNames(as.list(sprintf("new %s", changed)), changed),
    list("manifest.json" = as.character(manifest), "release_notes.md" = "notes"))
}

test_that("the changed shards go up in order, the manifest last, and then the notes", {
  gh <- local_fake_gh(.old)
  r <- run_step(.publish_step, local_checkout(.new_out()))
  expect_identical(r$status, 0L)
  expect_identical(uploads(gh$calls()), c(.shards, "manifest.json"))
  expect_setequal(gh$names(), names(.old))
  expect_equal(gh$text("copr-downloads-recent.db"), "new copr-downloads-recent.db")
  expect_equal(utils::tail(gh$calls(), 1L), "release edit current --notes-file out/release_notes.md")
  expect_length(grep("^release create", gh$calls()), 0L)
})

test_that("a heartbeat, which changed no shard, replaces the manifest alone", {
  gh <- local_fake_gh(.old)
  r <- run_step(.publish_step, local_checkout(.new_out(character(0))))
  expect_identical(r$status, 0L)
  expect_identical(uploads(gh$calls()), "manifest.json")
  expect_equal(gh$text("manifest.json"), "{\"changed_shards\":[]}")
  expect_equal(gh$text("copr-downloads-recent.db"), "old recent")
})

test_that("a changed shard that is not on disk is a warning, and the rest goes up", {
  gh <- local_fake_gh(.old)
  files <- .new_out()
  r <- run_step(.publish_step, local_checkout(files[names(files) != "copr-downloads-2026.db"]))
  expect_identical(r$status, 0L)
  expect_true("WARNING: copr-downloads-2026.db listed in manifest but not present on disk" %in% r$log)
  expect_identical(uploads(gh$calls()), c(.shards[-1], "manifest.json"))
  expect_equal(gh$text("copr-downloads-2026.db"), "old year")
})

test_that("the first run makes the release and fills it", {
  gh <- local_fake_gh(release = FALSE)
  r <- run_step(.publish_step, local_checkout(.new_out()))
  expect_identical(r$status, 0L)
  expect_length(grep("^release create current .*--notes-file out/release_notes.md", gh$calls()), 1L)
  expect_setequal(gh$names(), c(.shards, "manifest.json"))
})

test_that("an upload that fails takes nothing off the release and fails the job", {
  gh <- local_fake_gh(.old, fail = "upload-incoming-copr-downloads-recent.db.part")
  r <- run_step(.publish_step, local_checkout(.new_out()))
  expect_gt(r$status, 0L)
  expect_setequal(gh$names(), names(.old))
  expect_equal(gh$text("copr-downloads-recent.db"), "old recent")
  expect_equal(gh$text("manifest.json"), "{}")
  expect_length(grep("^release edit", gh$calls()), 0L)
})

test_that("no workflow takes an old file off the release before the new one is there", {
  for (f in list.files(file.path(.copr_root, ".github", "workflows"), full.names = TRUE)) {
    expect_false(any(grepl("gh release upload|--clobber", readLines(f))), info = basename(f))
  }
})
