# values_from.kind = "fixed_width" (icd8). The file is built here in the
# layout of Sundhedsdatastyrelsen's SGDklass_ICD8.txt, so the tests need no
# network: record type, code field, three dates, label.
fw_line <- function(code, from, to, label) {
  sprintf("%-3s%-20s%-8s%-8s%-8s%-120s", "dia", code, from, from, to, label)
}

fw_spec <- function() {
  list(
    kind = "fixed_width",
    url = "https://example.invalid/icd8.txt",
    encoding = "latin1",
    record_type = list(start = 1, end = 3, value = "dia"),
    code = list(start = 4, end = 23),
    label = list(start = 48, end = 167),
    valid_from = list(start = 24, end = 31),
    valid_to = list(start = 40, end = 47),
    date_format = "%Y%m%d"
  )
}

fw_file <- function() {
  path <- tempfile(fileext = ".txt")
  writeLines(c(
    fw_line("07000", "19710401", "19861231", "HEPATITIS INFECTIOSA, EPIDEMICA"),
    fw_line("07000", "19870101", "19931231", "HEPATITIS VIRALIS ACUTA,TYPUS A,CUM COMA"),
    fw_line("44630", "19710401", "19931231", "ARTERITIS TEMPORALIS"),
    fw_line("44692", "19810101", "19931231", "MORBUS KAWASAKI"),
    "xyz99999               197104011971040119931231NOT A DIAGNOSIS RECORD"
  ), path)
  path
}

test_that("a fixed-width file is read by position, one row per code version", {
  cat <- parse_fixed_width_cs_source(fw_file(), fw_spec())
  expect_equal(nrow(cat), 4L) # the non-dia line is dropped
  expect_equal(sum(cat$code == "07000"), 2L)
  expect_equal(cat$label[cat$code == "44630"], "ARTERITIS TEMPORALIS")
  expect_equal(cat$valid_from[cat$code == "44692"], as.Date("1981-01-01"))
})

test_that("codes are drawn only from the versions valid on each row's date", {
  cat <- parse_fixed_width_cs_source(fw_file(), fw_spec())
  set.seed(1)
  early <- sample_fixed_width_codes(cat, 200L, as.Date("1978-06-01"), "icd8")
  expect_setequal(unique(early), c("07000", "44630")) # Kawasaki not before 1981
  late <- sample_fixed_width_codes(cat, 200L, as.Date("1990-06-01"), "icd8")
  expect_setequal(unique(late), c("07000", "44630", "44692"))
})

test_that("a date outside every version gives NA and a warning, not an invented code", {
  cat <- parse_fixed_width_cs_source(fw_file(), fw_spec())
  expect_warning(
    out <- sample_fixed_width_codes(cat, 3L, as.Date(c("1970-06-01", "1980-01-01", "1995-01-01")), "icd8"),
    "no icd8 code is valid"
  )
  expect_true(is.na(out[[1]]))
  expect_false(is.na(out[[2]]))
  expect_true(is.na(out[[3]]))
})

test_that("lpr_diag before 1994 draws ICD-8 from the file, deterministically", {
  schema <- fixture_schema()
  schema$code_systems$icd8$values_from <- fw_spec()
  withr::local_options(list(fiktive.icd8 = fw_file()))
  rm(list = ls(fiktive:::.fiktive_fw_cs_cache), envir = fiktive:::.fiktive_fw_cs_cache)
  pop <- tiny_pop(schema, n = 40L, seed = 11)
  a <- generate_register("lpr_diag", pop, schema, as.Date("1990-01-01"), as.Date("1992-12-31"), seed = 1)
  b <- generate_register("lpr_diag", pop, schema, as.Date("1990-01-01"), as.Date("1992-12-31"), seed = 1)
  expect_true(nrow(a) > 0L)
  expect_true(all(a$c_diag %in% c("07000", "44630", "44692")))
  expect_identical(a, b)
})

test_that("a fixed_width code system with no file configured is a SCHEMA GAP naming the opt-in", {
  schema <- fixture_schema()
  schema$code_systems$icd8$values_from <- fw_spec()
  withr::local_options(list(fiktive.icd8 = NULL, fiktive.fetch_icd8 = FALSE))
  # An empty user cache, so a copy fetched on this machine earlier is not found.
  withr::local_envvar(c(FIKTIVE_ICD8 = "", FIKTIVE_FETCH_ICD8 = "", R_USER_CACHE_DIR = withr::local_tempdir()))
  rm(list = ls(fiktive:::.fiktive_fw_cs_cache), envir = fiktive:::.fiktive_fw_cs_cache)
  pop <- tiny_pop(schema, n = 40L, seed = 11)
  err <- tryCatch(
    generate_register("lpr_diag", pop, schema, as.Date("1990-01-01"), as.Date("1992-12-31"), seed = 1),
    error = function(e) e
  )
  expect_match(err$message, "^SCHEMA GAP:")
  expect_match(err$message, "fiktive.fetch_icd8")
})

test_that("a contact admitted in 1993 and discharged in 1994 takes its codes by discharge date", {
  # Sundhedsdatastyrelsen's LPR documentation describes the change to ICD-10
  # by discharge date, so a stay over the new year is coded in ICD-10.
  parent <- tibble::tibble(
    d_inddto = as.Date(c("1993-12-20", "1993-06-01")),
    d_uddto = as.Date(c("1994-01-05", NA))
  )
  expect_equal(fiktive:::parent_event_when(parent), as.Date(c("1994-01-05", "1993-06-01")))
})
