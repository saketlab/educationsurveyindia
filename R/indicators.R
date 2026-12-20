# fun and column: the query function and its result column
.ESI_INDICATORS <- tibble::tribble(
  ~name, ~topic, ~label, ~unit, ~fun, ~column,
  "enrolment_rate", "Participation", "Persons of all ages who are enrolled in school", "percent", "esi_school_participation", "enrolment_rate",
  "total_expenditure", "Expenditure", "Mean annual expenditure per student on school and private coaching", "rupees", "esi_expenditure_by_state", "mean_total_expenditure",
  "school_expenditure", "Expenditure", "Mean annual expenditure per student on school", "rupees", "esi_expenditure_by_state", "mean_school_expenditure",
  "coaching_expenditure", "Expenditure", "Mean annual expenditure per student on private coaching, all students", "rupees", "esi_expenditure_by_state", "mean_coaching_expenditure",
  "coaching_rate", "Private coaching", "Students who receive private coaching", "percent", "esi_coaching", "coaching_rate",
  "coaching_expenditure_coached", "Private coaching", "Mean annual expenditure on private coaching, students with coaching only", "rupees", "esi_coaching", "mean_coaching_expenditure_coached",
  "school_course_fee", "Expenditure items", "Mean annual school course fee per student", "rupees", "esi_expenditure_by_category", "school_exp_course_fee",
  "school_transport", "Expenditure items", "Mean annual expenditure per student on transport to school", "rupees", "esi_expenditure_by_category", "school_exp_transport",
  "school_uniform", "Expenditure items", "Mean annual expenditure per student on school uniform", "rupees", "esi_expenditure_by_category", "school_exp_uniform",
  "school_books", "Expenditure items", "Mean annual expenditure per student on school textbooks and stationery", "rupees", "esi_expenditure_by_category", "school_exp_textbooks_stationery",
  "school_other", "Expenditure items", "Mean annual other school expenditure per student", "rupees", "esi_expenditure_by_category", "school_exp_other",
  "coaching_course_fee", "Expenditure items", "Mean annual coaching course fee per student", "rupees", "esi_expenditure_by_category", "private_coaching_exp_course_fee",
  "coaching_transport", "Expenditure items", "Mean annual expenditure per student on transport to coaching", "rupees", "esi_expenditure_by_category", "private_coaching_exp_transport",
  "coaching_uniform", "Expenditure items", "Mean annual expenditure per student on coaching uniform", "rupees", "esi_expenditure_by_category", "private_coaching_exp_uniform",
  "coaching_books", "Expenditure items", "Mean annual expenditure per student on coaching textbooks and material", "rupees", "esi_expenditure_by_category", "private_coaching_exp_textbooks_material",
  "coaching_other", "Expenditure items", "Mean annual other coaching expenditure per student", "rupees", "esi_expenditure_by_category", "private_coaching_exp_other",
  "hostel_fee", "Expenditure items", "Mean annual hostel fee per student", "rupees", "esi_expenditure_by_category", "hostel_fee_expenditure"
)

#' List or search the CMS-E indicators
#'
#' The catalogue of the indicators that this package can estimate from the
#' CMS-E data. It works without the data. The `fun` column names the function
#' that calculates the indicator. The command-line tool calculates one with
#' `esi estimate <name>`.
#'
#' @param search Optional text to find in the name, topic or label, in any
#'   case.
#' @param topic Optional topic, in any case, for example `"Expenditure"`.
#' @param fuzzy If `TRUE`, `search` also matches near-spellings. The best match
#'   is first.
#' @param fuzzy_threshold Minimum similarity (0-1) for `fuzzy = TRUE`.
#' @return Tibble with `name`, `topic`, `label`, `unit`, `fun` and `column`
#'   (plus `similarity` when `fuzzy = TRUE`).
#' @seealso [esi_cli()]
#' @export
#' @examples
#' esi_indicators()
#' esi_indicators("coaching")
#' esi_indicators("enrolmnt", fuzzy = TRUE)
esi_indicators <- function(search = NULL, topic = NULL, fuzzy = FALSE, fuzzy_threshold = 0.75) {
  .esi_filter_catalogue(.ESI_INDICATORS, search, topic, fuzzy, fuzzy_threshold)
}

# percent indicators are 0-100, not 0-1
.esi_estimate <- function(con, name, by = NULL) {
  ind <- .ESI_INDICATORS[.ESI_INDICATORS$name == name, ]
  res <- do.call(ind$fun, list(con, by))
  if ("category" %in% names(res)) {
    res <- res[res$category == ind$column, ]
    value <- res$mean_expenditure
  } else {
    value <- res[[ind$column]]
  }
  out <- res[by]
  out$value <- if (ind$unit == "percent") 100 * value else value
  out$n <- res[[intersect(c("n_persons", "n_students"), names(res))]]
  tibble::as_tibble(out)
}

.esi_filter_catalogue <- function(out, search, topic, fuzzy, fuzzy_threshold) {
  if (length(fuzzy) != 1L || !is.logical(fuzzy) || is.na(fuzzy)) {
    cli::cli_abort("{.arg fuzzy} must be {.code TRUE} or {.code FALSE}.")
  }
  if (length(fuzzy_threshold) != 1L || !is.numeric(fuzzy_threshold) ||
    !is.finite(fuzzy_threshold) || fuzzy_threshold < 0 || fuzzy_threshold > 1) {
    cli::cli_abort("{.arg fuzzy_threshold} must be a single number between 0 and 1.")
  }
  if (!is.null(topic)) {
    if (!.is_scalar_string(topic)) cli::cli_abort("{.arg topic} must be a single non-empty string.")
    topics <- unique(out$topic)
    if (!tolower(topic) %in% tolower(topics)) {
      cli::cli_abort(c("x" = "Unknown topic {.val {topic}}.", "i" = "Available topics: {.val {topics}}"))
    }
    out <- out[tolower(out$topic) == tolower(topic), ]
  }
  if (!is.null(search)) {
    if (!.is_scalar_string(search)) cli::cli_abort("{.arg search} must be a single non-empty string.")
    if (fuzzy) {
      out$similarity <- .esi_fuzzy_score(search, out$name, out$label, out$topic)
      out <- out[out$similarity >= fuzzy_threshold, ]
      out <- out[order(-out$similarity), ]
    } else {
      out <- out[grepl(tolower(search), tolower(paste(out$name, out$topic, out$label)), fixed = TRUE), ]
    }
  }
  out
}
