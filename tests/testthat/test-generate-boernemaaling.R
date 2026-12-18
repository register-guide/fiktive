bdb_window <- c(as.Date("2005-01-01"), as.Date("2023-12-31"))

bdb_children <- function(schema, seed) {
  generate_background_population(
    n = 300L, seed = seed, schema = schema,
    birth_from = as.Date("1995-01-01"), birth_to = as.Date("2015-12-31")
  )
}

test_that("boernemaaling is deterministic, joins to the population and starts in April 2009", {
  schema <- fixture_schema()
  pop <- bdb_children(schema, seed = 61)
  a <- suppressWarnings(generate_register("boernemaaling", pop, schema, bdb_window[1], bdb_window[2], seed = 61))
  b <- suppressWarnings(generate_register("boernemaaling", pop, schema, bdb_window[1], bdb_window[2], seed = 61))
  expect_equal(a, b)
  expect_true(nrow(a) > 0L)
  expect_true(all(a$cprnummer_encrypted %in% pop$pnr))
  expect_true(all(a$maaling_dato >= as.Date("2009-04-01")))
  expect_true(all(a$maaling_dato <= bdb_window[2]))
  expect_true(all(a$koen %in% c("M", "K", "Ukendt")))
})

test_that("boernemaaling school stage, age, height, weight and bmi agree on each row", {
  schema <- fixture_schema()
  pop <- bdb_children(schema, seed = 62)
  a <- suppressWarnings(generate_register("boernemaaling", pop, schema, bdb_window[1], bdb_window[2], seed = 62))
  # Stage from age in months, as the order sheet defines it.
  expect_true(all(a$skolefase %in% 1:3))
  expect_equal(a$skolefase, findInterval(a$alder_maaned, c(60, 120, 156)))
  expect_equal(a$flag_indskoling + a$flag_mellemtrin + a$flag_udskoling, rep(1L, nrow(a)))
  expect_equal(a$alder_aar, a$alder_maaned %/% 12L)
  # The order sheet's plausibility limits per age group.
  young <- a$alder_aar <= 8
  expect_true(all(a$hoejde[young] >= 65 & a$hoejde[young] <= 170))
  expect_true(all(a$vaegt[young] >= 10000 & a$vaegt[young] <= 100000))
  expect_true(all(a$hoejde >= 65 & a$hoejde <= 220))
  expect_equal(a$bmi, round((a$vaegt / 1000) / (a$hoejde / 100)^2, 1))
  expect_true(all(a$amning_antaldage >= 0 & a$amning_antaldage <= 365))
  expect_equal(a$amningslut_dato, a$foedselsdato + a$amning_antaldage)
  expect_true(all(is.na(a$vaegtkategori)))
})

test_that("boernemaaling is empty for a window before the register started", {
  schema <- fixture_schema()
  pop <- bdb_children(schema, seed = 63)
  a <- suppressWarnings(generate_register("boernemaaling", pop, schema, as.Date("2000-01-01"), as.Date("2009-03-31"), seed = 63))
  expect_equal(nrow(a), 0L)
})
