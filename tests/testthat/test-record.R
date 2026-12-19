test_that("build_records_query_params omits fields when NULL or empty", {
  expect_equal(
    build_records_query_params(app = 1L, fields = NULL, query = "limit 10"),
    list(app = 1L, query = "limit 10")
  )

  expect_equal(
    build_records_query_params(
      app = 1L,
      fields = character(0),
      query = "limit 10"
    ),
    list(app = 1L, query = "limit 10")
  )

  url <- httr::modify_url(
    "https://example.cybozu.com",
    path = "/k/v1/records.json",
    query = build_records_query_params(
      app = 1L,
      fields = NULL,
      query = "limit 10"
    )
  )
  expect_equal(
    url,
    "https://example.cybozu.com/k/v1/records.json?app=1&query=limit%2010"
  )
})

test_that("build_records_query_params encodes fields with 0-based indices", {
  expect_equal(
    build_records_query_params(
      app = 1L,
      fields = "timestamp",
      query = "limit 10"
    ),
    list(
      app = 1L,
      `fields[0]` = "timestamp",
      query = "limit 10"
    )
  )

  params <- build_records_query_params(
    app = 1L,
    fields = c("timestamp", "value"),
    query = "limit 10"
  )
  expect_equal(
    params,
    list(
      app = 1L,
      `fields[0]` = "timestamp",
      `fields[1]` = "value",
      query = "limit 10"
    )
  )

  url <- httr::modify_url(
    "https://example.cybozu.com",
    path = "/k/v1/records.json",
    query = params
  )
  expect_equal(
    url,
    "https://example.cybozu.com/k/v1/records.json?app=1&fields%5B0%5D=timestamp&fields%5B1%5D=value&query=limit%2010"
  )
})

test_that("build_records_query_params drops NULL query", {
  expect_equal(
    build_records_query_params(
      app = 1L,
      fields = c("a", "b"),
      query = NULL
    ),
    list(
      app = 1L,
      `fields[0]` = "a",
      `fields[1]` = "b"
    )
  )
})

test_that("build_records_query_params validates fields", {
  expect_error(
    build_records_query_params(app = 1L, fields = 1L),
    "fields must be a character vector without NA"
  )
  expect_error(
    build_records_query_params(app = 1L, fields = NA),
    "fields must be a character vector without NA"
  )
  expect_error(
    build_records_query_params(app = 1L, fields = c("a", NA_character_)),
    "fields must be a character vector without NA"
  )
})

test_that("kntn_records_once passes indexed fields and omits NULL fields", {
  skip_if_not_installed("testthat", "3.2.0")

  captured_query <- NULL
  fake_response <- structure(
    list(
      content = charToRaw('{"records":[]}'),
      headers = structure(
        list(`content-type` = "application/json; charset=utf-8"),
        class = c("insensitive", "list")
      )
    ),
    class = "response"
  )

  local_mocked_bindings(
    kntn_api = function(verb, url, path, app, query, verbose = FALSE) {
      captured_query <<- query
      fake_response
    }
  )

  kntn_records_once(
    url = "https://example.cybozu.com",
    app = 1L,
    fields = NULL,
    query = "limit 100 offset 0",
    as = "text"
  )
  expect_equal(
    captured_query,
    list(app = 1L, query = "limit 100 offset 0")
  )

  kntn_records_once(
    url = "https://example.cybozu.com",
    app = 1L,
    fields = c("timestamp", "value"),
    query = "limit 100 offset 0",
    as = "text"
  )
  expect_equal(
    captured_query,
    list(
      app = 1L,
      `fields[0]` = "timestamp",
      `fields[1]` = "value",
      query = "limit 100 offset 0"
    )
  )
})
