# DRG hospital courses (drg_sghforlob) and their contacts (drg_kontakter):
# the LPR3 tariff tables DST delivers for 2021-2025.
#
# Each course gets a DRG group drawn from Sundhedsdatastyrelsen's published
# tariff list "DRG-takster 2026" (916 groups, bundled as
# inst/extdata/drg-takster-2026.csv and built by data-raw/drg_tariffs.R), and
# that group's real 2026 tariff and trim point. The tariff is the hospitals'
# average operating cost in the group. Groups are drawn evenly, as fiktive
# does with every code list, so the mix of groups, and therefore the
# distribution of prices, is not Denmark's. The 2026 tariffs are used for
# every activity year.
#
# A stay never passes its group's trim point, so there is no long-stay price:
# langliggerdage and langliggerpris are 0 and totalpris equals the tariff.
# The number of courses per person (1.2 on average over the window) is the
# same plausible-tier rate fiktive uses for LPR contacts, not a measured one.

.DRG_COURSES_PER_PERSON <- 1.2
.DRG_MAX_CONTACTS <- 3L

drg_tariffs <- function() {
  path <- system.file("extdata", "drg-takster-2026.csv", package = "fiktive")
  utils::read.csv(path, colClasses = c(drg = "character"))
}

generate_drg_courses <- function(population, schema, spec, from, to, seed) {
  pop <- validate_population(population)
  from <- as_date1(from)
  to <- as_date1(to)
  if (is.na(from) || is.na(to) || to < from) {
    stop("`from` must be a Date on or before `to`.", call. = FALSE)
  }
  win <- clip_requested_window(from, to, effective_coverage(spec, schema))
  with_rng_seed(seed, {
    if (!nrow(pop) || win$to < win$from) {
      return(empty_from_spec(spec))
    }
    # Courses per person, and a start date for each inside the person's own
    # part of the window (not before birth).
    k <- stats::rpois(nrow(pop), .DRG_COURSES_PER_PERSON)
    lo <- pmax(pop$foed_dag, win$from)
    k[lo > win$to] <- 0L
    who <- rep(seq_len(nrow(pop)), k)
    if (!length(who)) {
      return(empty_from_spec(spec))
    }
    span <- as.integer(win$to - lo[who])
    start_day <- lo[who] + floor(stats::runif(length(who)) * (span + 1))
    rows <- tibble::tibble(
      pnr = pop$pnr[who],
      foed_dag = pop$foed_dag[who],
      koen = pop$koen[who],
      event_date = as.Date(start_day),
      referencetid = as.Date(start_day)
    )
    tbl <- emit_schema_table(spec, rows, schema)

    # The tariff columns come from the published list, one group per course.
    tariffs <- drg_tariffs()
    g <- sample.int(nrow(tariffs), nrow(rows), replace = TRUE)
    trim <- tariffs$trim_point_2026[g]
    trim[is.na(trim)] <- 0L
    bed_days <- floor(stats::runif(nrow(rows)) * (trim + 1)) # 0 up to the trim point
    start <- as.POSIXct(rows$event_date, tz = "UTC") +
      floor(stats::runif(nrow(rows)) * 24 * 3600)
    end <- start + bed_days * 24 * 3600 + floor(stats::runif(nrow(rows)) * 8 * 3600)

    set <- function(col, value) {
      if (col %in% names(tbl)) tbl[[col]] <<- coerce_schema_type(value, spec_col_type(spec, col))
    }
    set("id", sprintf("F%09d", seq_len(nrow(rows))))
    set("pnr", rows$pnr)
    set("drg_drgsghf", tariffs$drg[g])
    set("drg_grouper_drgsghf", tariffs$drg[g])
    set("mdc_drgsghf", substr(tariffs$drg[g], 1, 2)) # the group code starts with its MDC
    set("pris_drg_drgsghf", tariffs$tariff_2026[g])
    set("trimpunkt_drgsghf", tariffs$trim_point_2026[g])
    set("liggedage_drgsghf", bed_days)
    set("langliggerdage_drgsghf", 0L)
    set("langliggerpris_drgsghf", 0)
    set("lonsumafgift_langliggerpris", 0)
    set("totalpris_drgsghf", tariffs$tariff_2026[g])
    set("indtidspunkt_drgsghf", start)
    set("udtidspunkt_drgsghf", end)
    set("varighed_time_drgsghf", floor(as.numeric(difftime(end, start, units = "hours"))))
    set("aktivitetsaar", lubridate::year(end))
    set("maaned_drgsghf", lubridate::month(end))
    set("alder_aar_drgsghf", age_years(rows$foed_dag, rows$event_date))
    set("alder_dage_drgsghf", as.integer(rows$event_date - rows$foed_dag))
    set("antal_i_forlob", sample.int(.DRG_MAX_CONTACTS, nrow(rows), replace = TRUE))
    tbl
  })
}

# One row per DRG contact. Each course from generate_drg_courses() (made with
# the same seed, so the ids match a drg_sghforlob table generated alongside)
# gets antal_i_forlob contacts, inside the course's own start and end.
generate_drg_contacts <- function(population, schema, spec, from, to, seed) {
  course_spec <- schema$registers[["drg_sghforlob"]]
  if (is.null(course_spec)) {
    schema_gap("parent register 'drg_sghforlob' for 'drg_kontakter'", "drg_sghforlob.yaml in registers/")
  }
  with_rng_seed(seed, {
    courses <- generate_drg_courses(population, schema, course_spec, from, to, seed = NULL)
    if (!nrow(courses)) {
      return(empty_from_spec(spec))
    }
    n_contacts <- courses$antal_i_forlob
    n_contacts[is.na(n_contacts)] <- 1L
    of <- rep(seq_len(nrow(courses)), n_contacts)
    start <- courses$indtidspunkt_drgsghf[of]
    end <- courses$udtidspunkt_drgsghf[of]
    span <- as.numeric(difftime(end, start, units = "secs"))
    contact_start <- start + floor(stats::runif(length(of)) * span)
    rows <- tibble::tibble(
      pnr = courses$pnr[of],
      event_date = as.Date(contact_start),
      referencetid = as.Date(contact_start)
    )
    pop <- validate_population(population)
    m <- match(rows$pnr, pop$pnr)
    rows$foed_dag <- pop$foed_dag[m]
    rows$koen <- pop$koen[m]
    tbl <- emit_schema_table(spec, rows, schema)
    set <- function(col, value) {
      if (col %in% names(tbl)) tbl[[col]] <<- coerce_schema_type(value, spec_col_type(spec, col))
    }
    set("id", sprintf("K%09d", seq_along(of)))
    set("drgsghforlob_id", courses$id[of])
    set("pnr", rows$pnr)
    # The course's activity year, so a contact sits in the same yearly file
    # (year=YYYY) as its course and the two can be joined within a year.
    set("aktivitetsaar", courses$aktivitetsaar[of])
    tbl
  })
}
