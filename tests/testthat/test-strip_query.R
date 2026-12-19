test_that("strip_query strips limit and offset", {
  expect_equal(strip_query("limit 1"), "")
  expect_equal(strip_query("limit    1 "), " ")
  expect_equal(strip_query("a limit 1"), "a ")
  expect_equal(strip_query("offset    1 "), " ")
  expect_equal(strip_query("a offset 1"), "a ")
  expect_equal(strip_query("limit 1 offset 1"), " ")
  expect_equal(strip_query("a limit 1 offset 1"), "a  ")
  expect_equal(strip_query("offset 1 limit 1"), " ")
  expect_equal(strip_query("a offset 1 limit 1"), "a  ")
  expect_equal(strip_query("a offset 1 limit 1 order by b"), "a   order by b")
})

test_that("strip_query does not touch quoted string literals", {
  expect_equal(strip_query('memo like "limit 10"'), 'memo like "limit 10"')
  expect_equal(strip_query('memo like "offset 20"'), 'memo like "offset 20"')
  expect_equal(
    strip_query('memo like "limit 10 offset 20"'),
    'memo like "limit 10 offset 20"'
  )
  expect_equal(
    strip_query('memo like "limit 10" limit 5'),
    'memo like "limit 10" '
  )
  expect_equal(
    strip_query('memo like "offset 20" offset 5'),
    'memo like "offset 20" '
  )
  expect_equal(
    strip_query(
      'memo like "limit 10" and note like "offset 5" limit 50 offset 100'
    ),
    'memo like "limit 10" and note like "offset 5"  '
  )
})

test_that("strip_query handles escaped quotes and backslashes inside strings", {
  expect_equal(
    strip_query('memo like "say \\"limit 10\\""'),
    'memo like "say \\"limit 10\\""'
  )
  expect_equal(
    strip_query('memo like "say \\"limit 10\\"" limit 5'),
    'memo like "say \\"limit 10\\"" '
  )
  expect_equal(
    strip_query('memo like "ends with \\\\" limit 5'),
    'memo like "ends with \\\\" '
  )
  expect_equal(
    strip_query('memo like "a\\\\\\"limit 10" limit 20'),
    'memo like "a\\\\\\"limit 10" '
  )
  expect_equal(strip_query('memo like "limit 10'), 'memo like "limit 10')
  expect_equal(strip_query('memo like "limit 10\\'), 'memo like "limit 10\\')
})

test_that("strip_query respects token boundaries and strips multiple clauses", {
  expect_equal(strip_query("my_limit 10"), "my_limit 10")
  expect_equal(strip_query("my_offset 10"), "my_offset 10")
  expect_equal(strip_query("limit 10abc"), "limit 10abc")
  expect_equal(
    strip_query("limit = 10 and offset = 20 limit 50 offset 100"),
    "limit = 10 and offset = 20  "
  )
  expect_equal(strip_query('a = "limit 1"limit 2'), 'a = "limit 1"')
  expect_equal(strip_query("(a = 1)limit 2"), "(a = 1)")
  expect_equal(
    strip_query("a limit 10 limit 20 offset 30 offset 40"),
    "a    "
  )
  expect_equal(
    strip_query('\u30e1\u30e2 like "limit 10" limit 5 offset 10'),
    '\u30e1\u30e2 like "limit 10"  '
  )
  expect_equal(
    strip_query("\u4e0a\u9650limit 10"),
    "\u4e0a\u9650limit 10"
  )
  expect_equal(strip_query(""), "")
  expect_equal(strip_query(NA_character_), NA_character_)
})
