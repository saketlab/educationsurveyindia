run <- function(...) .esi_cli_main(c(..., "--no-color"))
text <- function(expr) paste(capture.output(expr), collapse = "\n")

test_that("esi_install_cli() writes a launcher that runs the CLI and blocks -e injection", {
  expect_true(file.exists(esi_cli_path()))
  dir <- withr::local_tempdir()
  expect_message(path <- esi_install_cli(dir), "Installed")
  expect_error(esi_install_cli(dir), "overwrite")
  expect_no_error(suppressMessages(esi_install_cli(dir, overwrite = TRUE)))
  skip_on_cran()
  skip_on_os("windows")
  out <- system2(path, "help", stdout = TRUE, stderr = TRUE)
  expect_true(any(grepl("download", out)))
  inj <- suppressWarnings(
    system2(path, shQuote(c("-e", "cat('INJECTED')")), stdout = TRUE, stderr = TRUE)
  )
  expect_false(any(grepl("INJECTED", inj, fixed = TRUE)))
  expect_true(any(grepl("Unknown command", inj, fixed = TRUE)))
})

test_that("esi_install_cli() does not write to the home directory without consent", {
  skip_if(interactive())
  expect_error(esi_install_cli(), "No launcher directory")
})

test_that("esi_cli() returns the exit status", {
  expect_output(expect_equal(esi_cli(character(0)), 0L), "Usage: esi")
  expect_message(expect_equal(esi_cli("nope"), 1L), "Unknown command")
})

test_that("a wrong data directory never reads other data", {
  good <- withr::local_tempdir()
  file.create(file.path(good, "x.parquet"))
  withr::local_envvar(ESI_DATA_DIR = good)
  expect_equal(.esi_cli_resolve_data_dir(), normalizePath(good))
  expect_error(.esi_cli_resolve_data_dir(tempfile("no_data_")), "no Parquet files")
})

test_that("CLI discovery commands work without data", {
  expect_match(text(run("indicators")), "enrolment_rate", fixed = TRUE)
  expect_match(text(run("indicators", "enrolmnt", "--fuzzy")), "enrolment_rate", fixed = TRUE)
  expect_message(text(run("indicators", "enrolmnt")), "--fuzzy")
  expect_match(text(run("explain", "coaching_rate")), "esi_coaching", fixed = TRUE)
  expect_error(run("explain", "coaching_rte"), "coaching_rate")
  expect_match(text(run("surveys")), "2017-18", fixed = TRUE)
  expect_match(text(run("completion", "bash")), "state sector gender", fixed = TRUE)
  expect_error(run("indicators", "--bogus"), "Unknown option")
  expect_error(run("indicators", "--topic", "nope"), "Unknown topic")
})

test_that("every catalogue entry names a function and a column of the package", {
  con <- esi_connect(.make_fixture())
  withr::defer(esi_disconnect(con))
  expect_false(anyDuplicated(.ESI_INDICATORS$name) > 0)
  for (i in which(.ESI_INDICATORS$fun != "esi_expenditure_by_category")) {
    expect_length(.esi_estimate(con, .ESI_INDICATORS$name[i])$value, 1L)
  }
})

test_that("CLI analysis and exports work on a built directory", {
  dir <- .make_fixture()
  on_data <- function(...) run(..., "--data-dir", dir)
  expect_match(text(run("status", dir)), "household", fixed = TRUE)
  expect_match(text(on_data("info")), "household", fixed = TRUE)
  expect_match(text(on_data("vars", "sector")), "Sector", fixed = TRUE)
  expect_match(text(on_data("labels", "sector")), "urban", fixed = TRUE)

  csv <- withr::local_tempfile(fileext = ".csv")
  # state 01: weight 100 of 300 is enrolled
  suppressMessages(on_data("estimate", "enrolment_rate", "--state", "jammu", "--out", csv))
  res <- utils::read.csv(csv)
  expect_equal(res$state, "Jammu & Kashmir")
  expect_equal(res$value, 100 / 3, tolerance = 1e-6)
  expect_match(text(on_data("estimate", "enrolment_rate", "--state", "Jammu and Kashmir")), "Jammu", fixed = TRUE)
  expect_match(text(on_data("estimate", "total_expenditure", "--by", "state", "--sort", "desc")), "Maharashtra", fixed = TRUE)
  # --by goes into SQL: only column names pass
  expect_error(on_data("estimate", "enrolment_rate", "--by", "1; DROP TABLE x"), "not a column")
})

test_that("CLI passes the directories and rounds to the download and build functions", {
  seen <- NULL
  local_mocked_bindings(
    esi_build = function(...) seen <<- list(...),
    esi_download = function(...) seen <<- list(...),
    esi_download_all = function(...) seen <<- list(...)
  )
  withr::local_envvar(ESI_DATA_DIR = "env")
  quiet <- function(...) suppressMessages(run(...))
  quiet("build")
  expect_equal(seen, list(raw_dir = NULL, output_dir = "env", overwrite = FALSE))
  quiet("build", "--output-dir", "out", "--overwrite")
  expect_equal(seen, list(raw_dir = NULL, output_dir = "out", overwrite = TRUE))
  quiet("download", "--raw-dir=r")
  expect_equal(seen, list("r", overwrite = FALSE))
  quiet("download", "--rounds", "75,80")
  expect_equal(seen, list(file.path("env", "rounds"), rounds = c("75", "80"), overwrite = FALSE))
})

test_that("CLI options that cannot apply are errors", {
  dir <- .make_fixture()
  expect_error(run("estimate", "enrolment_rate", "--state", "zzz", "--data-dir", dir), "No state matches")
  expect_error(run("estimate", "enrolment_rate", "coaching_rate"), "Unexpected argument")
  expect_error(run("build", "some_dir"), "Unexpected argument")
  expect_error(run("vars", "sector", "--table", "nosuch", "--data-dir", dir), "Unknown table")
  local_mocked_bindings(esi_download_all = function(...) data.frame(missing = I(list("a.zip"))))
  expect_error(suppressMessages(run("download", "--rounds", "75")), "not downloaded")
})
