drg_window <- c(as.Date("2021-01-01"), as.Date("2023-12-31"))

test_that("drg_sghforlob prices come from the published tariff list and add up", {
  schema <- fixture_schema()
  pop <- tiny_pop(schema, n = 80L, seed = 91)
  a <- suppressWarnings(generate_register("drg_sghforlob", pop, schema, drg_window[1], drg_window[2], seed = 91))
  b <- suppressWarnings(generate_register("drg_sghforlob", pop, schema, drg_window[1], drg_window[2], seed = 91))
  expect_equal(a, b)
  expect_true(nrow(a) > 0L)
  expect_true(all(a$pnr %in% pop$pnr))
  expect_false(anyDuplicated(a$id) > 0L)
  tariffs <- fiktive:::drg_tariffs()
  g <- match(a$drg_drgsghf, tariffs$drg)
  expect_false(anyNA(g))
  expect_equal(a$pris_drg_drgsghf, tariffs$tariff_2026[g])
  expect_equal(a$totalpris_drgsghf, a$pris_drg_drgsghf + a$langliggerpris_drgsghf)
  expect_true(all(a$udtidspunkt_drgsghf >= a$indtidspunkt_drgsghf))
  expect_equal(a$aktivitetsaar, as.integer(format(a$udtidspunkt_drgsghf, "%Y")))
  expect_true(all(a$liggedage_drgsghf <= dplyr::coalesce(a$trimpunkt_drgsghf, 0L)))
})

test_that("drg_kontakter points to drg_sghforlob courses made with the same seed", {
  schema <- fixture_schema()
  pop <- tiny_pop(schema, n = 80L, seed = 92)
  courses <- suppressWarnings(generate_register("drg_sghforlob", pop, schema, drg_window[1], drg_window[2], seed = 92))
  contacts <- suppressWarnings(generate_register("drg_kontakter", pop, schema, drg_window[1], drg_window[2], seed = 92))
  expect_true(all(contacts$drgsghforlob_id %in% courses$id))
  expect_equal(nrow(contacts), sum(courses$antal_i_forlob))
  m <- match(contacts$drgsghforlob_id, courses$id)
  expect_equal(contacts$pnr, courses$pnr[m])
})

test_that("drg_kontakter carries its course's aktivitetsaar", {
  # The guide partitions both tables by aktivitetsaar (year=YYYY) and joins
  # contacts to courses within one year, so the contact needs the course's year.
  schema <- fixture_schema()
  pop <- tiny_pop(schema, n = 80L, seed = 93)
  courses <- suppressWarnings(generate_register("drg_sghforlob", pop, schema, drg_window[1], drg_window[2], seed = 93))
  contacts <- suppressWarnings(generate_register("drg_kontakter", pop, schema, drg_window[1], drg_window[2], seed = 93))
  m <- match(contacts$drgsghforlob_id, courses$id)
  expect_equal(contacts$aktivitetsaar, courses$aktivitetsaar[m])
})
