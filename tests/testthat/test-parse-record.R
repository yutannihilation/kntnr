library(dplyr, warn.conflicts = FALSE)

test_that("parsing a single record works", {
  record_file <- system.file("extdata/record.json", package = "kntnr")
  record_obj <- jsonlite::fromJSON(
    record_file,
    simplifyVector = FALSE
  )$record %>%
    kntn_parse_record

  expect_identical(dim(record_obj), c(1L, 21L))
})

test_that("parsing multiple records works", {
  records_file <- system.file("extdata/records.json", package = "kntnr")
  records_obj <- jsonlite::fromJSON(
    records_file,
    simplifyVector = FALSE
  )$records %>%
    kntn_parse_records

  expect_identical(dim(records_obj), c(3L, 6L))
})

test_that("unnesting records works", {
  records_file <- system.file("extdata/records.json", package = "kntnr")
  records_obj <- jsonlite::fromJSON(
    records_file,
    simplifyVector = FALSE
  )$records %>%
    kntn_parse_records %>%
    kntn_unnest

  expect_identical(dim(records_obj), c(6L, 7L))
  expect_equal(
    table(records_obj$record_id),
    as.table(purrr::set_names(c(3, 1, 2), 1:3)),
    ignore_attr = TRUE
  )

  na_count <- dplyr::group_by(records_obj, record_id) %>%
    dplyr::summarize(
      na_count_checkbox = sum(is.na(checkbox)),
      na_count_subfield1 = sum(is.na(subfield1))
    )
  expect_identical(na_count$na_count_checkbox, c(3L, 0L, 0L))
  expect_identical(na_count$na_count_subfield1, c(0L, 0L, 2L))
})

test_that("unnesting terriblly-nested records works", {
  records_file <- system.file("extdata/records_nested.json", package = "kntnr")
  records_obj <- jsonlite::fromJSON(
    records_file,
    simplifyVector = FALSE
  )$records %>%
    kntn_parse_records %>%
    kntn_unnest

  expect_identical(dim(records_obj), c(5L, 7L))
  expect_equal(
    table(records_obj$record_id),
    as.table(purrr::set_names(c(3, 2), 1:2)),
    ignore_attr = TRUE
  )

  na_count <- dplyr::group_by(records_obj, record_id) %>%
    dplyr::summarize(
      na_count_fileKey = sum(is.na(fileKey)),
      na_count_subfield1 = sum(is.na(subfield1))
    )
  expect_identical(na_count$na_count_fileKey, c(0L, 2L))
  expect_identical(na_count$na_count_subfield1, c(0L, 1L))
  expect_type(records_obj$size, "double")
})

test_that("kntn_parse_records() handles empty records list", {
  res <- kntn_parse_records(list())
  expect_true(tibble::is_tibble(res))
  expect_identical(dim(res), c(0L, 0L))

  res_empty_rows <- kntn_parse_records(list(list(), list()))
  expect_true(tibble::is_tibble(res_empty_rows))
  expect_identical(dim(res_empty_rows), c(2L, 0L))
})

test_that("kntn_parse_records() handles heterogeneous fields across records", {
  records <- list(
    list(
      `$id` = list(type = "__ID__", value = "1"),
      only_first_num = list(type = "NUMBER", value = "10"),
      only_first_date = list(type = "DATE", value = "2024-01-02"),
      only_first_dt = list(type = "DATETIME", value = "2024-01-02T03:04:00Z"),
      only_first_creator = list(
        type = "CREATOR",
        value = list(code = "alice", name = "Alice")
      ),
      only_first_cb = list(type = "CHECK_BOX", value = list("A", "B")),
      only_first_users = list(
        type = "USER_SELECT",
        value = list(list(code = "bob", name = "Bob"))
      ),
      only_first_file = list(
        type = "FILE",
        value = list(
          list(
            contentType = "text/plain",
            fileKey = "k1",
            name = "a.txt",
            size = "123"
          )
        )
      ),
      only_first_subtable = list(
        type = "SUBTABLE",
        value = list(
          list(
            id = "1",
            value = list(sub_a = list(type = "SINGLE_LINE_TEXT", value = "x"))
          )
        )
      )
    ),
    list(
      `$id` = list(type = "__ID__", value = "2"),
      only_second_text = list(type = "SINGLE_LINE_TEXT", value = "hello"),
      only_second_num = list(type = "NUMBER", value = "20"),
      only_second_cb = list(type = "CHECK_BOX", value = list("C")),
      only_second_file = list(
        type = "FILE",
        value = list(
          list(
            contentType = "text/plain",
            fileKey = "k2",
            name = "b.txt",
            size = "456"
          )
        )
      )
    )
  )

  res <- kntn_parse_records(records)

  expect_identical(nrow(res), 2L)
  expect_identical(
    names(res),
    c(
      "$id",
      "only_first_num",
      "only_first_date",
      "only_first_dt",
      "only_first_creator",
      "only_first_cb",
      "only_first_users",
      "only_first_file",
      "only_first_subtable",
      "only_second_text",
      "only_second_num",
      "only_second_cb",
      "only_second_file"
    )
  )

  expect_identical(res$`$id`, c(1L, 2L))
  expect_identical(res$only_first_num, c(10, NA_real_))
  expect_identical(res$only_first_date, as.Date(c("2024-01-02", NA)))
  expect_true(is.na(res$only_first_dt[2]))
  expect_true(lubridate::is.POSIXct(res$only_first_dt))
  expect_identical(res$only_first_creator, c("alice", NA_character_))
  expect_identical(res$only_first_cb, list(c("A", "B"), character(0)))
  expect_identical(res$only_first_users, list("bob", character(0)))
  expect_identical(res$only_first_file[[1]]$size, 123)
  expect_identical(res$only_first_file[[2]], tibble::tibble())
  expect_identical(res$only_first_subtable[[1]]$sub_a, "x")
  expect_identical(res$only_first_subtable[[2]], tibble::tibble())

  expect_identical(res$only_second_text, c(NA_character_, "hello"))
  expect_identical(res$only_second_num, c(NA_real_, 20))
  expect_identical(res$only_second_cb, list(character(0), "C"))
  expect_identical(res$only_second_file[[1]], tibble::tibble())
  expect_identical(res$only_second_file[[2]]$size, 456)
})

test_that("kntn_parse_subtable_one() handles heterogeneous fields across rows", {
  rows <- list(
    list(
      id = "1",
      value = list(a = list(type = "SINGLE_LINE_TEXT", value = "foo"))
    ),
    list(
      id = "2",
      value = list(b = list(type = "NUMBER", value = "42"))
    )
  )

  res <- kntn_parse_subtable_one(rows)
  expect_identical(names(res), c("a", "b"))
  expect_identical(res$a, c("foo", NA_character_))
  expect_identical(res$b, c(NA_real_, 42))
})

test_that("kntn_parse_col() errors on inconsistent or missing field types", {
  x <- list(
    list(type = "SINGLE_LINE_TEXT", value = "a"),
    list(type = "NUMBER", value = "1")
  )
  expect_error(kntn_parse_col(x), "Inconsistent field types")

  expect_error(
    kntn_parse_col(list(list(value = "a"))),
    "missing a valid scalar character `type`"
  )
})

test_that("kntn_unnest() works on heterogeneous records", {
  records <- list(
    list(
      `$id` = list(type = "__ID__", value = "1"),
      cb = list(type = "CHECK_BOX", value = list("A")),
      file = list(
        type = "FILE",
        value = list(
          list(
            contentType = "text/plain",
            fileKey = "k1",
            name = "a.txt",
            size = "123"
          )
        )
      )
    ),
    list(
      `$id` = list(type = "__ID__", value = "2"),
      sub = list(
        type = "SUBTABLE",
        value = list(
          list(
            id = "1",
            value = list(s = list(type = "SINGLE_LINE_TEXT", value = "x"))
          )
        )
      )
    )
  )

  res <- kntn_unnest(kntn_parse_records(records))
  expect_identical(nrow(res), 2L)
  expect_identical(res$`$id`, c(1L, 2L))
  expect_identical(res$size, c(123, NA_real_))
  expect_identical(res$s, c(NA_character_, "x"))
  expect_identical(res$cb, c("A", NA_character_))
})

test_that("kntn_parse_multi_user() handles NULL code", {
  res <- kntn_parse_multi_user(
    list(
      list(
        list(code = "alice", name = "Alice"),
        list(code = NULL, name = "Unknown")
      )
    )
  )
  expect_identical(res, list(c("alice", NA_character_)))
})

test_that("kntn_parse_file_one() handles empty and NULL size", {
  res_empty <- kntn_parse_file_one(
    list(
      list(
        contentType = "text/plain",
        fileKey = "k1",
        name = "a.txt",
        size = ""
      )
    )
  )
  expect_identical(res_empty$size, NA_real_)

  res_null <- kntn_parse_file_one(
    list(
      list(
        contentType = "text/plain",
        fileKey = "k1",
        name = "a.txt",
        size = NULL
      )
    )
  )
  expect_false("size" %in% names(res_null))
})

test_that("kntn_wrap_with_list() drops names", {
  res <- kntn_wrap_with_list(list(list(a = "x", b = "y")))
  expect_identical(res, list(c("x", "y")))
})
