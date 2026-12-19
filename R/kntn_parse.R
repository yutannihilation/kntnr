#' Parse 'Kintone' API Response
#'
#' Convert various kinds of fields to the correspondent R classes.
#'
#' @name kntn_parse
#'
#' @param record List object converted from a single Kintone record.
#' @param records List objects converted from multiple Kintone records.
#'
#' @examples
#' library(jsonlite)
#'
#' rcd_file <- system.file("extdata/record.json", package = "kntnr")
#' rcd <- fromJSON(rcd_file, simplifyVector = FALSE)$record
#' kntnr:::kntn_parse_record(rcd)
#'
#' rcds_file <- system.file("extdata/records.json", package = "kntnr")
#' rcds <- jsonlite::fromJSON(rcds_file, simplifyVector = FALSE)$records
#' kntnr:::kntn_parse_records(rcds)
#'
#' @seealso \url{https://kintone.dev/en/docs/kintone/overview/field-types/}
NULL

#' @rdname kntn_parse
#' @keywords internal
kntn_parse_records <- function(records) {
  if (length(records) == 0) {
    return(tibble::tibble())
  }

  field_names <- unique(unlist(lapply(records, names), use.names = FALSE))
  if (length(field_names) == 0) {
    return(tibble::tibble(.rows = length(records)))
  }

  cols <- purrr::map(
    rlang::set_names(field_names),
    function(nm) kntn_parse_col(lapply(records, `[[`, nm))
  )
  tibble::as_tibble(cols)
}

#' @rdname kntn_parse
#' @keywords internal
kntn_parse_record <- function(record) {
  kntn_parse_records(list(record))
}

NESTED_TYPES <- c(
  "CHECK_BOX",
  "MULTI_SELECT",
  "CATEGORY",
  "CREATOR",
  "MODIFIER",
  "USER_SELECT",
  "ORGANIZATION_SELECT",
  "GROUP_SELECT",
  "STATUS_ASSIGNEE",
  "FILE",
  "SUBTABLE"
)

#' @rdname kntn_parse
#' @keywords internal
kntn_parse_col <- function(x) {
  non_null <- purrr::compact(x)
  raw_types <- lapply(non_null, `[[`, "type")
  if (
    any(
      vapply(
        raw_types,
        function(t) !rlang::is_scalar_character(t),
        logical(1)
      )
    )
  ) {
    stop(
      "Field element is missing a valid scalar character `type`.",
      call. = FALSE
    )
  }
  types <- unique(unlist(raw_types, use.names = FALSE))
  if (length(types) == 0) {
    return(rep(NA_character_, length(x)))
  }
  if (length(types) > 1) {
    stop(
      sprintf(
        "Inconsistent field types within a column: %s",
        paste(types, collapse = ", ")
      ),
      call. = FALSE
    )
  }
  type <- types[[1]]

  values <- lapply(x, function(el) el$value)
  if (!type %in% NESTED_TYPES) {
    # NULL cannot be treated as character.
    values <- purrr::map_chr(values, function(v) v %||% NA_character_)
  }

  switch(
    type,
    `__ID__` = as.integer(values),
    `__REVISION__` = as.integer(values),
    NUMBER = as.numeric(values),
    DATE = lubridate::ymd(values, quiet = TRUE),
    DATETIME = kntn_parse_datetime(values),
    CREATED_TIME = kntn_parse_datetime(values),
    UPDATED_TIME = kntn_parse_datetime(values),
    TIME = values, # TODO: R has no method to handle timestamp without date
    CHECK_BOX = kntn_wrap_with_list(values),
    MULTI_SELECT = kntn_wrap_with_list(values),
    CATEGORY = kntn_wrap_with_list(values),
    CREATOR = kntn_parse_single_user(values),
    MODIFIER = kntn_parse_single_user(values),
    USER_SELECT = kntn_parse_multi_user(values),
    ORGANIZATION_SELECT = kntn_parse_multi_user(values),
    GROUP_SELECT = kntn_parse_multi_user(values),
    STATUS_ASSIGNEE = kntn_parse_multi_user(values),
    FILE = kntn_parse_file(values),
    SUBTABLE = kntn_parse_subtable(values),
    values
  )
}

kntn_parse_datetime <- function(x) {
  lubridate::parse_date_time2(x, "YmdHMS")
}

kntn_wrap_with_list <- function(x) {
  purrr::map(x, function(v) as.character(unlist(v, use.names = FALSE)))
}

kntn_parse_single_user <- function(x) {
  # NULL$code is NULL
  purrr::map_chr(x, function(u) u$code %||% NA_character_)
}

kntn_parse_multi_user <- function(x) {
  purrr::map(x, function(users) {
    purrr::map_chr(users, function(u) u$code %||% NA_character_)
  })
}

kntn_parse_file <- function(x) {
  purrr::map(x, kntn_parse_file_one)
}

kntn_parse_file_one <- function(x) {
  if (length(x) == 0) {
    return(tibble::tibble())
  }

  res <- tibble::as_tibble(dplyr::bind_rows(x))
  if ("size" %in% names(res)) {
    res$size <- as.numeric(res$size)
  }
  res
}

kntn_parse_subtable <- function(x) {
  purrr::map(x, kntn_parse_subtable_one)
}

kntn_parse_subtable_one <- function(x) {
  if (length(x) == 0) {
    return(tibble::tibble())
  }

  kntn_parse_records(lapply(x, function(row) row$value))
}
