#' Path to the esi command-line script
#'
#' Returns the file path to the `esi` command-line executable shipped with the
#' package. Run [esi_install_cli()] to place `esi` onto your `PATH`.
#'
#' @return A character string with the executable path.
#' @seealso [esi_install_cli()]
#' @examples
#' esi_cli_path()
#' @export
esi_cli_path <- function() {
  system.file("bin", "esi", package = "educationsurveyindia")
}


#' Install the esi command-line tool
#'
#' Writes a small launcher, `esi` (`esi.cmd` on Windows), into `dir`. The
#' launcher runs the command-line tool of the package with `Rscript`. After
#' this step, you can type `esi` in a terminal, if `dir` is on your `PATH`.
#' For the commands, refer to [esi_cli()].
#'
#' @param dir Directory for the launcher, for example `"~/.local/bin"`. The
#'   function makes the directory if it does not exist. If `NULL`, an
#'   interactive session asks before it writes to `"~/.local/bin"` (on Windows,
#'   to `esi/bin` in `LOCALAPPDATA`). A script must give `dir`.
#' @param overwrite If `TRUE`, the function replaces a launcher that is
#'   already in `dir`.
#' @return The path of the launcher, invisibly.
#' @seealso [esi_cli()], [esi_cli_path()]
#' @examples
#' \donttest{
#' esi_install_cli(tempdir())
#' }
#' @export
esi_install_cli <- function(dir = NULL, overwrite = FALSE) {
  .esi_cli_write_launcher(dir, overwrite)
}


#' Command-line interface
#'
#' Runs the `esi` command-line tool from R. To type `esi` in a terminal, use
#' [esi_install_cli()] one time. For the full list of commands and options,
#' use `esi help`:
#'
#' ```sh
#' esi indicators coaching              # list or search the indicators
#' esi estimate coaching_rate --by state --sort desc --top 10
#' esi vars enrolment                   # search the variables
#' esi surveys                          # the NSS education rounds
#' esi build                            # download, then build the Parquet files
#' esi download --rounds 75,80          # raw files of other rounds
#' ```
#'
#' The data directory is `--data-dir`, else the `ESI_DATA_DIR` environment
#' variable, else the `esi.data_dir` option, else
#' `tools::R_user_dir("educationsurveyindia", "data")`.
#'
#' The API key is read from the `MOSPI_KEY` environment variable only, so it
#' never appears in the process list or shell history.
#'
#' @param args Character vector of command-line arguments.
#' @return Exit status (`0L` on success, `1L` on error), invisibly.
#' @seealso [esi_install_cli()], [esi_indicators()]
#' @export
#' @examples
#' esi_cli("help")
#' esi_cli(c("indicators", "coaching"))
#' esi_cli(c("estimate", "coaching_rate", "--data-dir", esi_example_data()))
esi_cli <- function(args = commandArgs(trailingOnly = TRUE)) {
  invisible(.esi_cli_run(args))
}


# options without a value
.ESI_CLI_FLAGS <- c("fuzzy", "overwrite", "append", "no-bar")

.esi_cli_default_dir <- function() .esi_default_dir()

.esi_cli_choices <- function() {
  list(format = .ESI_CLI_FORMATS, by = c("state", "sector", "gender", "social_group", "school_type"))
}

# read by the parser and the shell completions; the help text is separate
.esi_cli_commands <- function() {
  out <- c("format", "out", "table", "append")
  data <- "data-dir"
  # args: maximum number of positional arguments
  cmd <- function(desc, ..., args = 0) list(desc = desc, opts = c(...), args = args)
  list(
    indicators = cmd("List or search the indicators", "topic", "fuzzy", "threshold", "limit", out, args = Inf),
    explain    = cmd("Explain an indicator", args = 1),
    surveys    = cmd("List the NSS education rounds", out),
    vars       = cmd("Search the variables", "fuzzy", "threshold", "limit", data, out, args = Inf),
    labels     = cmd("Show variable value labels", data, out, args = 1),
    estimate   = cmd("Compute weighted estimates", "by", "state", "top", "sort", "no-bar", data, out, args = 1),
    download   = cmd("Download the raw files", "raw-dir", "rounds", "overwrite"),
    build      = cmd("Download if necessary, then build", "raw-dir", "output-dir", "overwrite"),
    setup      = cmd("Same as build", "raw-dir", "output-dir", "overwrite"),
    status     = cmd("Show built tables and rows", data, out, args = 1),
    info       = cmd("Same as status", data, out, args = 1),
    completion = cmd("Print shell tab completion", args = 1)
  )
}


.esi_cli_usage <- function() {
  dot <- paste0("  ", .esi_ui_sym("bullet"), "  ")
  cmd_row <- function(cmd, desc) {
    paste0("  ", cli::col_cyan(formatC(cmd, width = 42L, flag = "-")), " ", desc)
  }
  paste(
    c(
      .esi_ui_banner(
        paste0("esi ", .esi_cli_version(), dot, "NSS Education Survey Microdata & Analysis CLI"),
        paste0(
          "DuckDB/Parquet analysis", dot,
          "Docs: ", cli::style_hyperlink("esi.saketlab.org", "https://esi.saketlab.org"), dot,
          "Data: ", cli::style_hyperlink("microdata.gov.in", "https://microdata.gov.in")
        )
      ),
      "",
      paste0(cli::style_bold("Usage: "), "esi ", cli::col_cyan("<command>"), " [arguments] ", cli::col_silver("[options]")),
      "",
      .esi_ui_rule("Search & Discovery"),
      cmd_row("indicators [query] [--topic T] [--fuzzy]", "List or search the indicators (no data needed)"),
      cmd_row("explain <indicator>", "Explain an indicator (no data needed)"),
      cmd_row("surveys", "List the NSS education rounds, 1986-87 to 2025 (no data needed)"),
      cmd_row("vars <query> [--table T] [--fuzzy]", "Search variable names and labels in labels.duckdb"),
      cmd_row("labels <variable> [--table T]", "Show the coded values of a variable"),
      "",
      .esi_ui_rule("Quick Analysis", "DuckDB on local Parquet"),
      cmd_row("estimate <indicator> [--by state,sector]", "Compute weighted CMS-E estimates (--state, --top, --sort)"),
      "",
      .esi_ui_rule("Data Setup & Management", "download needs MOSPI_KEY"),
      cmd_row("download [--raw-dir DIR] [--overwrite]", "Download the CMS-E raw files"),
      cmd_row("download --rounds 75,80|all", "Download every file of other education rounds"),
      cmd_row("build [--output-dir DIR] [--raw-dir DIR]", "Download if necessary, then build Parquet + labels.duckdb"),
      cmd_row("status [data_dir]", "Show built tables and row counts"),
      "",
      .esi_ui_rule("Output & Shell Options"),
      cmd_row("--data-dir DIR", "Built Parquet directory (or set ESI_DATA_DIR)"),
      cmd_row(paste0("--format ", paste(.ESI_CLI_FORMATS, collapse = "|")), "Output format (auto-inferred from --out extension)"),
      cmd_row("--out FILE [--table NAME] [--append]", "Export query results to CSV, TSV, JSON, Parquet, or DuckDB"),
      cmd_row("completion <bash|zsh> | --no-color", "Shell tab completion or plain output (--version for version)"),
      "",
      cli::col_silver(paste0("Default data directory: ", .esi_ui_shorten_home(.esi_default_dir())))
    ),
    collapse = "\n"
  )
}


.esi_cli_indicator <- function(name) {
  if (!name %in% .ESI_INDICATORS$name) {
    close <- .ESI_INDICATORS$name[which.min(utils::adist(tolower(name), .ESI_INDICATORS$name))]
    cli::cli_abort(c(
      "x" = "Unknown indicator {.val {name}}.",
      "i" = "Did you mean {.val {close}}? Refer to {.code esi indicators}."
    ))
  }
  .ESI_INDICATORS[.ESI_INDICATORS$name == name, ]
}

.esi_cli_decode <- function(df, con, by) {
  for (v in by) {
    codes <- as.character(df[[v]])
    df[[v]] <- if (v == "state") {
      dplyr::coalesce(unname(ESI_STATE_CODES[codes]), codes)
    } else {
      tryCatch(esi_decode(con, "person", v, codes), error = function(e) codes)
    }
  }
  df
}


# ctx comes from .esi_cli_context()
.esi_cli_command <- function(cmd, pos, ctx) {
  opt <- ctx$opt
  emit <- ctx$emit
  query <- if (length(pos)) paste(pos, collapse = " ")
  need <- function(usage) if (!length(pos)) cli::cli_abort("Usage: esi {usage}")
  heading <- function(left, right) cat(.esi_ui_rule(left, right), "\n", sep = "")
  split_list <- function(x) if (!is.null(x)) trimws(strsplit(x, ",", fixed = TRUE)[[1L]])
  con <- NULL
  on.exit(if (!is.null(con)) esi_disconnect(con), add = TRUE)
  open_con <- function(dir = NULL) {
    con <<- suppressMessages(esi_connect(.esi_cli_resolve_data_dir(opt("data-dir"), pos_dir = dir)))
  }

  if (cmd == "indicators") {
    lim <- ctx$int("limit", Inf)
    res <- esi_indicators(query, topic = opt("topic"), fuzzy = isTRUE(opt("fuzzy")), fuzzy_threshold = ctx$threshold)
    if (ctx$to_screen) {
      res <- res[, intersect(c("name", "topic", "label", "unit", "similarity"), names(res))]
      if (nrow(res) == 0L && !isTRUE(opt("fuzzy"))) {
        cli::cli_alert_info("No indicator matches. Try {.code --fuzzy}, or {.code esi indicators} for the full list.")
      }
    }
    return(emit(res, lim))
  }

  if (cmd == "explain") {
    need("explain <indicator>")
    ind <- .esi_cli_indicator(pos[1L])
    cat(.esi_ui_banner(ind$name, cli::col_silver(ind$topic)), "\n", sep = "")
    cat(paste(.esi_ui_kv(
      c("Definition", "Unit", "Table", "Weight", "In R", "Shell"),
      c(
        ind$label, ind$unit, "person", "weight (final survey weight)",
        cli::col_cyan(paste0(ind$fun, "(con)")), cli::col_cyan(paste0("esi estimate ", ind$name, " --by state"))
      )
    ), collapse = "\n"), "\n", sep = "")
    return(0L)
  }

  if (cmd == "surveys") {
    res <- esi_surveys()
    if (ctx$to_screen) res <- res[, c("round", "period", "title", "idno")]
    return(emit(res))
  }

  if (cmd == "vars") {
    need("vars <query> [--table TABLE] [--fuzzy] [--data-dir DIR]")
    lim <- ctx$int("limit", 50L)
    open_con()
    return(emit(
      esi_find(con, query, table = .esi_cli_label_table(con, opt("table")), fuzzy = isTRUE(opt("fuzzy")), fuzzy_threshold = ctx$threshold),
      lim
    ))
  }

  if (cmd == "labels") {
    need("labels <variable> [--table TABLE] [--data-dir DIR]")
    open_con()
    res <- do.call(rbind, lapply(.esi_cli_label_table(con, opt("table")) %||% esi_tables(con), function(t) {
      x <- esi_value_labels(con, t, pos[1L])
      if (nrow(x)) cbind(table = t, x)
    }))
    return(emit(res %||% data.frame(table = character(), value = character(), label = character())))
  }

  if (cmd == "estimate") {
    need("estimate <indicator> [--by state,sector,gender,...] [--state NAME] [--top N] [--sort desc|asc]")
    ind <- .esi_cli_indicator(pos[1L])
    by <- split_list(opt("by"))
    state <- opt("state")
    if (!is.null(state)) {
      state <- esi_normalize_state(state)
      by <- unique(c("state", by))
    }
    open_con()
    res <- .esi_cli_decode(.esi_estimate(con, ind$name, by), con, by)
    res <- .esi_cli_filter_rows(res, "value", state, ctx$sort, ctx$top)
    if (!ctx$to_screen) {
      return(emit(cbind(indicator = ind$name, res)))
    }
    heading(paste0("CMS-E 2025: ", ind$name), paste0(ind$label, " (", ind$unit, ")"))
    if (!is.null(by) && !isTRUE(opt("no-bar"))) {
      res$bar <- .esi_ui_hbar(res$value, max_val = if (ind$unit == "percent") 100)
    }
    return(emit(res))
  }

  if (cmd %in% c("status", "info")) {
    open_con(if (length(pos)) pos[1L])
    if (ctx$to_screen) heading("CMS-E Built Tables", .esi_ui_shorten_home(attr(con, "esi_data_dir")))
    return(emit(esi_available_data(con)))
  }

  t0 <- Sys.time()
  overwrite <- isTRUE(opt("overwrite"))
  cli::cli_h1("esi {cmd}")
  if (cmd == "download") {
    rounds <- split_list(opt("rounds"))
    if (is.null(rounds)) {
      esi_download(opt("raw-dir") %||% file.path(.esi_default_dir(), "raw"), overwrite = overwrite)
    } else {
      res <- esi_download_all(
        opt("raw-dir") %||% file.path(.esi_default_dir(), "rounds"),
        rounds = if (!identical(rounds, "all")) rounds, overwrite = overwrite
      )
      if (sum(lengths(res$missing))) cli::cli_abort("Some files are not downloaded. Run the command again.")
    }
  } else {
    skipped <- character()
    withCallingHandlers(
      esi_build(raw_dir = opt("raw-dir"), output_dir = opt("output-dir") %||% .esi_default_dir(), overwrite = overwrite),
      esi_missing_file = function(w) skipped <<- c(skipped, w$table)
    )
    if (length(skipped)) cli::cli_abort("Not built: {.val {skipped}}. The raw files are missing.")
  }
  cli::cli_rule()
  cli::cli_alert_success("Finished in {format(round(Sys.time() - t0, 1))}.")
  0L
}
