local_kntn_env <- function(env = parent.frame()) {
  vars <- c("KNTN_URL", "KNTN_AUTH", "KNTN_AUTH_TYPE", "KNTN_SLEEP_TIME")
  old <- Sys.getenv(vars, unset = NA_character_)

  Sys.setenv(
    KNTN_URL = "https://example.cybozu.com",
    KNTN_AUTH = "test-token",
    KNTN_AUTH_TYPE = "token",
    KNTN_SLEEP_TIME = "0"
  )

  do.call(
    on.exit,
    list(
      substitute(
        {
          for (nm in names(old)) {
            if (is.na(old[[nm]])) {
              Sys.unsetenv(nm)
            } else {
              do.call(Sys.setenv, stats::setNames(list(old[[nm]]), nm))
            }
          }
        },
        list(old = old)
      ),
      add = TRUE
    ),
    envir = env
  )
}

make_fake_records <- function(n, start_id = 1L) {
  if (n == 0L) {
    return(list())
  }
  lapply(seq.int(start_id, length.out = n), function(id) {
    list(
      record_id = list(type = "RECORD_NUMBER", value = as.character(id))
    )
  })
}

make_mock_kntn_records_once <- function(total_records, calls_env) {
  all_records <- make_fake_records(total_records)

  function(
    url,
    app,
    fields,
    query,
    as = c("data.frame", "list", "text"),
    verbose = FALSE
  ) {
    as <- match.arg(as)
    calls_env$queries <- c(calls_env$queries, query)

    m <- regmatches(
      query,
      regexec("limit\\s+(\\d+)\\s+offset\\s+(\\d+)\\s*$", query)
    )[[1]]
    limit <- as.integer(m[2])
    offset <- as.integer(m[3])

    start <- offset + 1L
    end <- min(offset + limit, total_records)
    page_records <- if (start <= end) all_records[start:end] else list()

    response_list <- list(records = page_records, totalCount = NULL)

    if (as == "text") {
      return(
        as.character(
          jsonlite::toJSON(response_list, auto_unbox = TRUE, null = "null")
        )
      )
    }
    if (as == "list") {
      return(response_list)
    }
    kntn_parse_records(page_records)
  }
}

test_that("count_records counts records for all output types", {
  recs_0 <- make_fake_records(0L)
  recs_3 <- make_fake_records(3L)

  expect_identical(count_records(kntn_parse_records(recs_0), "data.frame"), 0L)
  expect_identical(count_records(kntn_parse_records(recs_3), "data.frame"), 3L)

  expect_identical(
    count_records(list(records = recs_0, totalCount = NULL), "list"),
    0L
  )
  expect_identical(
    count_records(list(records = recs_3, totalCount = NULL), "list"),
    3L
  )

  json_0 <- jsonlite::toJSON(
    list(records = recs_0, totalCount = NULL),
    auto_unbox = TRUE,
    null = "null"
  )
  json_3 <- jsonlite::toJSON(
    list(records = recs_3, totalCount = NULL),
    auto_unbox = TRUE,
    null = "null"
  )
  expect_identical(count_records(json_0, "text"), 0L)
  expect_identical(count_records(json_3, "text"), 3L)
})

test_that("kntn_records paginates and exits early for as = 'data.frame'", {
  local_kntn_env()
  calls <- new.env(parent = emptyenv())
  calls$queries <- character()

  testthat::local_mocked_bindings(
    kntn_records_once = make_mock_kntn_records_once(7L, calls)
  )

  res <- suppressMessages(
    kntn_records(
      app = 1L,
      max_records = 15L,
      records_per_request = 3L,
      as = "data.frame"
    )
  )

  expect_s3_class(res, "tbl_df")
  expect_identical(nrow(res), 7L)
  expect_identical(res$record_id, as.character(1:7))
  expect_length(calls$queries, 3L)
})

test_that("kntn_records paginates and exits early for as = 'list'", {
  local_kntn_env()

  # limit > 2: must not exit after the first page when more records exist
  calls <- new.env(parent = emptyenv())
  calls$queries <- character()
  testthat::local_mocked_bindings(
    kntn_records_once = make_mock_kntn_records_once(7L, calls)
  )

  res <- suppressMessages(
    kntn_records(
      app = 1L,
      max_records = 15L,
      records_per_request = 3L,
      as = "list"
    )
  )

  expect_length(calls$queries, 3L)
  expect_length(res, 3L)
  expect_identical(
    vapply(res, function(x) length(x$records), integer(1)),
    c(3L, 3L, 1L)
  )

  # limit <= 2: must still exit early when fewer than limit records are returned
  calls2 <- new.env(parent = emptyenv())
  calls2$queries <- character()
  testthat::local_mocked_bindings(
    kntn_records_once = make_mock_kntn_records_once(1L, calls2)
  )

  res2 <- suppressMessages(
    kntn_records(
      app = 1L,
      max_records = 10L,
      records_per_request = 2L,
      as = "list"
    )
  )

  expect_length(calls2$queries, 1L)
  expect_length(res2, 1L)
  expect_length(res2[[1]]$records, 1L)
})

test_that("kntn_records paginates and exits early for as = 'text'", {
  local_kntn_env()
  calls <- new.env(parent = emptyenv())
  calls$queries <- character()

  testthat::local_mocked_bindings(
    kntn_records_once = make_mock_kntn_records_once(7L, calls)
  )

  res <- suppressMessages(
    kntn_records(
      app = 1L,
      max_records = 15L,
      records_per_request = 3L,
      as = "text"
    )
  )

  expect_length(calls$queries, 3L)
  expect_length(res, 3L)
  expect_true(all(vapply(res, is.character, logical(1))))
  expect_identical(
    vapply(res, count_records, integer(1), as = "text"),
    c(3L, 3L, 1L)
  )
})

test_that("kntn_records exits early on empty page after exact multiple of limit", {
  local_kntn_env()

  for (as_type in c("data.frame", "list", "text")) {
    calls <- new.env(parent = emptyenv())
    calls$queries <- character()

    testthat::local_mocked_bindings(
      kntn_records_once = make_mock_kntn_records_once(6L, calls)
    )

    res <- suppressMessages(
      kntn_records(
        app = 1L,
        max_records = 15L,
        records_per_request = 3L,
        as = as_type
      )
    )

    # Page 1: 3 records, Page 2: 3 records, Page 3: 0 records -> stop
    expect_length(calls$queries, 3L)
    if (as_type == "data.frame") {
      expect_identical(nrow(res), 6L)
    } else {
      expect_length(res, 3L)
    }
  }
})

test_that("kntn_records preserves quoted limit/offset in query while paginating", {
  local_kntn_env()
  calls <- new.env(parent = emptyenv())
  calls$queries <- character()

  testthat::local_mocked_bindings(
    kntn_records_once = make_mock_kntn_records_once(2L, calls)
  )

  suppressMessages(
    kntn_records(
      app = 1L,
      query = 'memo like "limit 10" limit 5 offset 2',
      max_records = 10L,
      records_per_request = 3L,
      as = "list"
    )
  )

  expect_identical(
    calls$queries,
    'memo like "limit 10"   limit 3 offset 0'
  )
})
