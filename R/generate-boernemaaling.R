# boernemaaling: the main table of Sundhedsdatastyrelsen's Danish National
# Child Health Register (Den Nationale Børnedatabase), one row per child per
# measurement date. Columns from the guide's boernemaaling.yaml, which follows
# Sundhedsdatastyrelsen's order sheet (Bestillingsark - Forskermaskinen, sheet
# BDB, read 2026-12-18).
#
# Only school measurements are generated (skolefase 1-3), not the rows for
# small children that hold breastfeeding or smoke exposure alone.
#
# The generic column draw gives the structure; this file sets the columns that
# must agree with each other or with the order sheet:
#   - maaling_dato falls in one of the three school stages, which the order
#     sheet defines by age: 60 to under 120 months, 120 to under 156, 156 to
#     under 198. alder_maaned, alder_aar, skolefase and the three stage flags
#     are computed from it.
#   - hoejde (cm) and vaegt (grams) are drawn evenly inside the order sheet's
#     own plausibility limits for the child's age group (5-8, 9-13, 14-17
#     years), and bmi is computed from them. Evenly means structurally valid,
#     not realistic growth: a 6-year-old can be 160 cm tall.
#   - koen is the register's letter code (M/K/Ukendt), mapped from the
#     population's 1/2/9.
#   - amning_antaldage is at most 365, because the order sheet caps full
#     breastfeeding at 12 months, and amningslut_dato is birth plus that many
#     days.
#   - vaegtkategori and the four weight flags are NA: the order sheet names
#     the reference curves behind them (Sundhedsstyrelsen 2014) but not the
#     codes, so there is nothing to draw from.
#
# Measurements start on 1 April 2009, when the register was set up
# (esundhed.dk, Børnedatabasen, "Kort om registeret").
#
# Share of children measured in each stage: 88% in indskoling and 65% in
# udskoling, the average coverage over 2012-2018 in Statistics Denmark's
# analysis "Overvægt blandt børn rammer skævt" (DST Perspektiv, 17 Aug 2021).
# Mellemtrin has no published figure and takes udskoling's 65% (uncited).

.BDB_START <- as.Date("2009-04-01")
.BDB_STAGE_FROM_MONTHS <- c(60, 120, 156)
.BDB_STAGE_TO_MONTHS <- c(120, 156, 198)
.BDB_MEASURED_SHARE <- c(0.88, 0.65, 0.65)

# Order sheet, column vaegtkategori: valid height (cm) and weight (g) by age
# group in years. Rows outside these limits are removed by the register.
.BDB_LIMITS <- data.frame(
  age_from = c(5, 9, 14),
  height_min = c(65, 80, 95),
  height_max = c(170, 210, 220),
  weight_min = c(10000, 12000, 17000),
  weight_max = c(100000, 155000, 210000)
)

generate_boernemaaling <- function(population, schema, spec, from, to, seed) {
  pop <- validate_population(population)
  from <- as_date1(from)
  to <- as_date1(to)
  if (is.na(from) || is.na(to) || to < from) {
    stop("`from` must be a Date on or before `to`.", call. = FALSE)
  }
  win <- clip_requested_window(from, to, effective_coverage(spec, schema))
  win$from <- max(win$from, .BDB_START) # coverage is by year; the register began in April
  with_rng_seed(seed, {
    if (!nrow(pop) || win$to < win$from) {
      return(empty_from_spec(spec))
    }
    # One candidate measurement per person per stage, on a day inside the
    # stage's age range. Months are turned into days with 30.4375 days each.
    n <- nrow(pop)
    who <- rep(seq_len(n), times = 3L)
    stage <- rep(1:3, each = n)
    day_from <- .BDB_STAGE_FROM_MONTHS[stage] * 30.4375
    day_to <- .BDB_STAGE_TO_MONTHS[stage] * 30.4375
    date <- pop$foed_dag[who] + floor(day_from + stats::runif(3L * n) * (day_to - day_from))
    keep <- stats::runif(3L * n) < .BDB_MEASURED_SHARE[stage] &
      date >= win$from & date <= win$to
    who <- who[keep]
    date <- date[keep]
    if (!length(who)) {
      return(empty_from_spec(spec))
    }
    rows <- tibble::tibble(
      pnr = pop$pnr[who],
      foed_dag = pop$foed_dag[who],
      koen = pop$koen[who],
      event_date = as.Date(date),
      referencetid = as.Date(date)
    )
    tbl <- emit_schema_table(spec, rows, schema)

    m <- nrow(rows)
    # Completed months, as the order sheet's alder_maaned.
    months <- as.integer(lubridate::interval(rows$foed_dag, rows$event_date) %/% months(1))
    # The draw stays inside a stage, but whole months can land one day either
    # side of a boundary, so the stage is taken from the age, as the register does.
    skolefase <- findInterval(months, c(60, 120, 156, 198))
    skolefase[skolefase > 3L] <- 0L
    years <- months %/% 12L
    lim <- .BDB_LIMITS[findInterval(years, .BDB_LIMITS$age_from), ]
    hoejde <- round(stats::runif(m, lim$height_min, lim$height_max), 1)
    vaegt <- as.integer(round(stats::runif(m, lim$weight_min, lim$weight_max)))
    amning <- as.integer(floor(stats::runif(m) * 366))
    koen <- c("M", "K")[match(rows$koen, c(1L, 2L))]
    koen[is.na(koen)] <- "Ukendt"

    set <- function(col, value) {
      if (col %in% names(tbl)) tbl[[col]] <<- coerce_schema_type(value, spec_col_type(spec, col))
    }
    set("cprnummer_encrypted", rows$pnr)
    set("koen", koen)
    set("foedselsdato", rows$foed_dag)
    set("foedselsaargang", as.integer(lubridate::year(rows$foed_dag)))
    set("maaling_dato", rows$event_date)
    set("alder_maaned", months)
    set("alder_aar", years)
    set("skolefase", skolefase)
    set("flag_indskoling", as.integer(skolefase == 1L))
    set("flag_mellemtrin", as.integer(skolefase == 2L))
    set("flag_udskoling", as.integer(skolefase == 3L))
    set("hoejde", hoejde)
    set("vaegt", vaegt)
    set("bmi", round((vaegt / 1000) / (hoejde / 100)^2, 1))
    set("amning_antaldage", amning)
    set("amningslut_dato", rows$foed_dag + amning)
    for (col in c("vaegtkategori", "flag_undervaegt", "flag_normalvaegt",
                  "flag_moderatovervaegt", "flag_svaerovervaegt")) {
      set(col, rep(NA_integer_, m))
    }
    tbl
  })
}
