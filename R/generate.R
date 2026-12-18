# Public generate_register() lives in generate-api.R (scenario + fidelity).

.KNOWN_GRAINS <- c(
  "person",
  "person_reference_date",
  "event_from_person",
  "expand_from_parent",
  "household_year",
  "time_to_event"
)

.IMPLEMENTED_SNAPSHOT <- c("bef", "udda", "akm")
.IMPLEMENTED_EVENTS <- c(
  "dod", "lmdb", "vnds", "cancer", "mfr", "lab_dm_forsker", "laboratorieproevesvar",
  "labka",
  "dodsaars", "dodsaasg", "dodsaarsager",
  "sysi", "sssy",
  "vnds_hist", "vnds_ind", "vnds_ud",
  # Simple person-level events reusing "recnum" as their own primary key,
  # not a foreign key into lpr_adm/t_psyk_adm (unlike the expand_from_parent
  # children below) -- same generic event-draw path as dod/cancer/mfr.
  "t_psyk_psykio", "t_psyk_udtilsgh", "lpr_foedsler", "lpr_udtilsgh"
)
# uaf_adm: LPR2 somatic contacts still open when DST took its copy. Same
# columns and shape as lpr_adm, so the same generator; uaf_diag is its child.
.IMPLEMENTED_PARENTS <- c("lpr_adm", "lpr_a_kontakt", "t_psyk_adm", "uaf_adm")
.IMPLEMENTED_EXPAND <- c(
  "lpr_diag", "lpr_sksopr", "lpr_sksube",
  "lpr_a_diagnose", "lpr_a_procregistrering",
  "t_psyk_diag",
  # lpr_adm's other real child tables (operations, outpatient visits,
  # waiting-period tracking, accident codes) -- same expand-from-parent
  # shape as lpr_diag/lpr_sksopr/lpr_sksube, just without a code_system on
  # most of their own columns.
  "lpr_afl", "lpr_bes", "lpr_opr", "lpr_pas", "lpr_ulyk", "lpr_vente",
  # t_psyk_adm's equivalent child tables.
  "t_psyk_afl", "t_psyk_opr", "t_psyk_pas", "t_psyk_pers",
  "t_psyk_sksopr", "t_psyk_sksube", "t_psyk_ulyk", "t_psyk_vente",
  "uaf_diag"
)
.IMPLEMENTED_HOUSEHOLD_YEAR <- c("faik")

dispatch_generate_register <- function(register, spec, population, schema, from, to, seed) {
  grain <- as.character(spec$one_row_per %||% "")
  if (nzchar(grain) && !grain %in% .KNOWN_GRAINS) {
    schema_gap(
      sprintf("one_row_per '%s' for register '%s'", grain, register),
      "a documented ALLOWED_GRAIN (person / person_reference_date / event_from_person / expand_from_parent / household_year / unknown)"
    )
  }
  if (identical(grain, "unknown")) {
    schema_gap(
      sprintf("one_row_per 'unknown' for register '%s'", register),
      "a concrete grain in the schema before generation"
    )
  }
  if (identical(grain, "household_year")) {
    # Unlike the other four grains below, this branch used to dispatch
    # unconditionally -- no whitelist check at all. Harmless while `faik`
    # is the only household_year register in the schema, but it meant any
    # future one registers-guide adds would start silently generating,
    # un-reviewed, the moment fiktive picked up the new schema (see
    # .IMPLEMENTED_SNAPSHOT/.IMPLEMENTED_EVENTS/etc. below, which all
    # gate their grains this way already).
    if (!register %in% .IMPLEMENTED_HOUSEHOLD_YEAR) {
      stop(
        sprintf("Register '%s' is in the schema but is not implemented yet.", register),
        call. = FALSE
      )
    }
    return(generate_household_year(population, schema, spec, from, to, seed))
  }

  # Prefer one_row_per when present; else fall back to register-id lists (thin fixtures).
  # Bundled DCH/DCH-NG registers (all one_row_per: person) extend this
  # whitelist dynamically, read from the installed package -- see
  # dch_register_ids() in R/schema.R. A DST register in the schema but not
  # in either list still correctly errors below, unchanged.
  implemented_snapshot <- c(.IMPLEMENTED_SNAPSHOT, dch_register_ids())
  if (identical(grain, "person_reference_date") || identical(grain, "person") ||
      (!nzchar(grain) && register %in% implemented_snapshot)) {
    if (!register %in% implemented_snapshot) {
      stop(
        sprintf("Register '%s' is in the schema but is not implemented yet.", register),
        call. = FALSE
      )
    }
    cadence <- snapshot_cadence_for(register, spec)
    return(generate_snapshot(population, schema, spec, from, to, seed, cadence = cadence))
  }

  if (identical(grain, "expand_from_parent") ||
      (!nzchar(grain) && register %in% .IMPLEMENTED_EXPAND)) {
    if (!register %in% .IMPLEMENTED_EXPAND) {
      stop(
        sprintf("Register '%s' is in the schema but is not implemented yet.", register),
        call. = FALSE
      )
    }
    return(generate_expand_from_parent(population, schema, spec, from, to, seed))
  }

  if (identical(grain, "event_from_person") ||
      (!nzchar(grain) && register %in% c(.IMPLEMENTED_EVENTS, .IMPLEMENTED_PARENTS))) {
    if (register %in% .IMPLEMENTED_PARENTS) {
      return(generate_parent_contacts(population, schema, spec, from, to, seed))
    }
    if (identical(register, "mfr")) {
      return(generate_mfr(population, schema, spec, from, to, seed))
    }
    if (identical(register, "ftbarn")) {
      return(generate_ftbarn(population, schema, spec, from, to, seed))
    }
    if (identical(register, "drg_sghforlob")) {
      return(generate_drg_courses(population, schema, spec, from, to, seed))
    }
    if (identical(register, "drg_kontakter")) {
      return(generate_drg_contacts(population, schema, spec, from, to, seed))
    }
    if (identical(register, "smr")) {
      return(generate_smr(population, schema, spec, from, to, seed))
    }
    if (identical(register, "boernemaaling")) {
      return(generate_boernemaaling(population, schema, spec, from, to, seed))
    }
    if (register %in% .IMPLEMENTED_EVENTS) {
      return(generate_events(population, schema, spec, from, to, seed))
    }
    stop(
      sprintf("Register '%s' is in the schema but is not implemented yet.", register),
      call. = FALSE
    )
  }

  stop(
    sprintf("Register '%s' is in the schema but is not implemented yet.", register),
    call. = FALSE
  )
}

snapshot_cadence_for <- function(register, spec) {
  if (identical(register, "bef")) {
    return("quarterly")
  }
  cad <- as.character(spec$update_cadence %||% "")
  if (identical(cad, "quarterly")) {
    return("quarterly")
  }
  "annual"
}

generate_snapshot <- function(population, schema, spec, from, to, seed, cadence) {
  if (identical(spec$one_row_per, "person")) {
    return(generate_person_snapshot(population, schema, spec, from, to, seed))
  }
  pop <- validate_population(population)
  from <- as_date1(from)
  to <- as_date1(to)
  if (is.na(from) || is.na(to) || to < from) {
    stop("`from` must be a Date on or before `to`.", call. = FALSE)
  }
  dates <- snapshot_dates(from, to, spec$coverage, cadence)
  with_rng_seed(seed, {
    if (!length(dates) || !nrow(pop)) {
      return(empty_from_spec(spec))
    }
    grid <- tibble::tibble(
      pnr = rep(pop$pnr, each = length(dates)),
      referencetid = rep(dates, times = nrow(pop))
    )
    rows <- dplyr::left_join(grid, pop, by = "pnr")
    rows <- rows[rows$referencetid >= rows$foed_dag, , drop = FALSE]
    emit_schema_table(spec, rows, schema)
  })
}

# Schema-driven counterpart to generate_custom_person() (R/generate-custom.R)
# -- same fix, same reason: one_row_per = "person" is a baseline cohort
# table (one row per participant), not a repeated snapshot, so it must not
# go through the person x snapshot-date grid above. cadence is silently
# irrelevant here (unlike the custom-register path, generate_register()'s
# public API has no cadence= argument to conflict with in the first place --
# it's purely schema-derived via snapshot_cadence_for(), which the caller in
# dispatch_generate_register() still computes but this branch never uses).
generate_person_snapshot <- function(population, schema, spec, from, to, seed) {
  pop <- validate_population(population)
  from <- as_date1(from)
  to <- as_date1(to)
  if (is.na(from) || is.na(to) || to < from) {
    stop("`from` must be a Date on or before `to`.", call. = FALSE)
  }
  # DCH/DCH-NG's own coverage is their real one-time recruitment window
  # (1993-12 to 1997-05 / 2015-03 to 2019-12), not a repeatable annual
  # register -- clip the requested window down to it the same way
  # generate_events() clips by spec$coverage, so referencetid (and any
  # column that derives from it, e.g. mdato/ffq_date) can't land outside
  # when the cohort was actually recruited.
  if (!is.null(spec$coverage)) {
    if (!is.null(spec$coverage$from)) {
      from <- max(from, ym_start(spec$coverage$from))
    }
    if (!is.null(spec$coverage$to)) {
      to <- min(to, ym_end(spec$coverage$to))
    }
    if (to < from) {
      return(empty_from_spec(spec))
    }
  }
  with_rng_seed(seed, {
    rows <- pop[pop$foed_dag <= to, , drop = FALSE]
    if (!nrow(rows)) {
      return(empty_from_spec(spec))
    }
    lo <- pmax(rows$foed_dag, from)
    span <- as.integer(to - lo)
    # One independent date per person within their own eligible window --
    # not a shared as-of date like person_reference_date's snapshot dates.
    # Faithful to staggered recruitment (e.g. DCH/DCH-NG's baseline cohort
    # enrolled over several years): referencetid means "this person's own
    # date", a different meaning from the snapshot grain's.
    rows$referencetid <- lo + floor(stats::runif(nrow(rows)) * (span + 1L))
    emit_schema_table(spec, rows, schema)
  })
}

generate_events <- function(population, schema, spec, from, to, seed) {
  pop <- validate_population(population)
  from <- as_date1(from)
  to <- as_date1(to)
  if (is.na(from) || is.na(to) || to < from) {
    stop("`from` must be a Date on or before `to`.", call. = FALSE)
  }
  if (!is.null(spec$coverage)) {
    if (!is.null(spec$coverage$from)) {
      from <- max(from, ym_start(spec$coverage$from))
    }
    if (!is.null(spec$coverage$to)) {
      to <- min(to, ym_end(spec$coverage$to))
    }
  }
  with_rng_seed(seed, {
    if (!nrow(pop) || to < from) {
      return(empty_from_spec(spec))
    }
    n_people <- nrow(pop)
    lo <- pmax(pop$foed_dag, from)
    hi <- rep(to, n_people)
    n_ev <- event_counts(spec$id, n_people, years_in_window(lo, hi))
    pieces <- vector("list", n_people)
    for (i in seq_len(n_people)) {
      k <- n_ev[[i]]
      if (k < 1L || lo[[i]] > hi[[i]]) {
        next
      }
      span <- as.integer(hi[[i]] - lo[[i]])
      event_date <- lo[[i]] + sample.int(span + 1L, k, replace = TRUE) - 1L
      pieces[[i]] <- tibble::tibble(
        pnr = pop$pnr[[i]],
        foed_dag = pop$foed_dag[[i]],
        koen = pop$koen[[i]],
        event_date = as.Date(event_date)
      )
    }
    rows <- dplyr::bind_rows(pieces)
    if (!nrow(rows)) {
      return(empty_from_spec(spec))
    }
    rows$referencetid <- rows$event_date
    emit_schema_table(spec, rows, schema)
  })
}

# Mothers and fathers, for the registers that link a child to its parents (mfr,
# ftbarn). Assigned once per child in the population, the same way for every
# register, so mfr's cpr_moder and ftbarn's MOR1 name the same woman (for the
# same population and seed).
#   - Children: everyone born from .PARENT_LINKS_FROM, the earliest year a
#     register with parent links covers (ftbarn, 1973).
#   - Neighbouring pnrs with the same foed_dag are twins (see make_twins() in
#     R/population.R): one delivery, one mother, one father.
#   - Each delivery gets a mother: a woman in the population aged 15-49 on the
#     day, with no delivery of her own in the year before. Women can have
#     several deliveries, so parity and birth spacing can be derived.
#   - Each delivery gets a father: a man in the population aged 15-64 on the day.
# The age bands (15-49 is the usual "childbearing age" in fertility
# statistics, 15-64 for fathers) and the one-year gap are plausibility rules,
# not values from any delivery. Who is paired with whom is random: no
# encoded family structure beyond "these children share a mother". A child
# with no eligible parent in the population gets NA.
.PARENT_LINKS_FROM <- as.Date("1973-01-01")
.MOTHER_AGE <- c(15, 49)
.FATHER_AGE <- c(15, 64)
.MIN_GAP_DAYS <- 365L

# Returns one row per child: pnr, mother, father (pnr or NA).
assign_parents <- function(pop, seed) {
  with_rng_seed(seed, {
    pop <- pop[order(pop$pnr), , drop = FALSE]
    born <- which(pop$foed_dag >= .PARENT_LINKS_FROM)
    if (!length(born)) {
      return(tibble::tibble(pnr = character(), mother = character(), father = character()))
    }
    # A child whose pnr neighbour above has the same birth date is the second
    # twin and joins that neighbour's delivery.
    second_twin <- born > 1L & pop$foed_dag[pmax(born - 1L, 1L)] == pop$foed_dag[born]
    delivery <- cumsum(!second_twin)
    first_child <- born[!second_twin]
    when <- pop$foed_dag[first_child]

    women <- which(pop$koen == 2L)
    men <- which(pop$koen == 1L)
    last_birth <- rep(as.Date(NA), nrow(pop))
    mother <- rep(NA_integer_, length(first_child))
    father <- rep(NA_integer_, length(first_child))
    # Deliveries in date order, so the one-year gap looks back in time.
    for (d in order(when)) {
      day <- when[[d]]
      ok_mother <- function(i) {
        age <- age_years(pop$foed_dag[i], day)
        age >= .MOTHER_AGE[1] & age <= .MOTHER_AGE[2] &
          (is.na(last_birth[i]) | as.integer(day - last_birth[i]) >= .MIN_GAP_DAYS)
      }
      ok_father <- function(i) {
        age <- age_years(pop$foed_dag[i], day)
        age >= .FATHER_AGE[1] & age <= .FATHER_AGE[2]
      }
      mother[[d]] <- draw_eligible(women, ok_mother)
      father[[d]] <- draw_eligible(men, ok_father)
      if (!is.na(mother[[d]])) {
        last_birth[mother[[d]]] <- day
      }
    }
    tibble::tibble(
      pnr = pop$pnr[born],
      mother = pop$pnr[mother[delivery]],
      father = pop$pnr[father[delivery]]
    )
  })
}

# The children born inside the window (clipped to the register's coverage),
# with their parents from assign_parents(). NULL when there are none.
children_with_parents <- function(population, spec, from, to, seed) {
  pop <- validate_population(population)
  from <- as_date1(from)
  to <- as_date1(to)
  if (is.na(from) || is.na(to) || to < from) {
    stop("`from` must be a Date on or before `to`.", call. = FALSE)
  }
  win <- clip_requested_window(from, to, spec$coverage)
  if (!nrow(pop) || win$to < win$from) {
    return(NULL)
  }
  parents <- assign_parents(pop, seed)
  kids <- pop[pop$foed_dag >= win$from & pop$foed_dag <= win$to, , drop = FALSE]
  kids <- kids[order(kids$pnr), , drop = FALSE]
  if (!nrow(kids)) {
    return(NULL)
  }
  m <- match(kids$pnr, parents$pnr)
  tibble::tibble(
    pnr = kids$pnr,
    foed_dag = kids$foed_dag,
    koen = kids$koen,
    event_date = kids$foed_dag,
    referencetid = kids$foed_dag,
    mother = parents$mother[m],
    father = parents$father[m]
  )
}

# MFR Levendefoedte: one row per child born inside the window, so the child,
# the mother and the father all join to bef on pnr. foedselsdato is the
# child's own foed_dag.
generate_mfr <- function(population, schema, spec, from, to, seed) {
  rows <- children_with_parents(population, spec, from, to, seed)
  if (is.null(rows)) {
    return(empty_from_spec(spec))
  }
  with_rng_seed(seed, {
    rows$cpr_moder <- rows$mother
    rows$cpr_fader <- rows$father
    emit_schema_table(spec, rows, schema)
  })
}

# FTBARN (Fertilitet - boern): one row per child born inside the window, with
# the same parents as mfr. The register's column names are upper case, so the
# person columns are set here rather than by derived_column(). The adoption
# codes (MOR_FOED_ADOP, FAR_FOED_ADOP) are drawn from DST's code list like any
# code column; they are not tied to who the parent is.
generate_ftbarn <- function(population, schema, spec, from, to, seed) {
  rows <- children_with_parents(population, spec, from, to, seed)
  if (is.null(rows)) {
    return(empty_from_spec(spec))
  }
  pop <- validate_population(population)
  with_rng_seed(seed, {
    tbl <- emit_schema_table(spec, rows, schema)
    birth_of <- function(p) pop$foed_dag[match(p, pop$pnr)]
    set <- function(col, value) {
      if (col %in% names(tbl)) tbl[[col]] <<- coerce_schema_type(value, spec_col_type(spec, col))
    }
    set("PNR", rows$pnr)
    set("FOED_DAG", rows$foed_dag)
    set("FOEDAAR", lubridate::year(rows$foed_dag))
    set("MOR1", rows$mother)
    set("FAR1", rows$father)
    set("MOR_ALDER", age_years(birth_of(rows$mother), rows$foed_dag))
    set("FAR_ALDER", age_years(birth_of(rows$father), rows$foed_dag))
    tbl
  })
}

spec_col_type <- function(spec, name) {
  for (col in spec$columns %||% list()) {
    if (identical(as.character(col$name %||% col$id), name)) {
      return(col$type %||% "character")
    }
  }
  "character"
}

# Draws one candidate at random until `ok()` accepts one. Tries in batches so a
# large population is not scanned in full for every delivery; gives NA when no
# one in the population qualifies.
draw_eligible <- function(candidates, ok, batch = 50L, max_tries = 20L) {
  if (!length(candidates)) {
    return(NA_integer_)
  }
  for (try in seq_len(max_tries)) {
    pick <- candidates[sample.int(length(candidates), min(batch, length(candidates)))]
    hit <- pick[ok(pick)]
    if (length(hit)) {
      return(hit[[1]])
    }
  }
  NA_integer_
}

generate_household_year <- function(population, schema, spec, from, to, seed) {
  # Household × year on familie_id (not person-level). Structural noise only;
  # no family-graph truth. pnr is not a FAIK key — blank/NA when present.
  pop <- validate_population(population)
  # familie_id must come from the population -- generate_background_population()
  # provides it -- not be minted fresh here. Bef's snapshot generator picks
  # up the same population-level familie_id via derived_column() (map
  # carefully, exactly like pnr/koen/foed_dag); minting a second,
  # independent set of ids here would make bef and faik's familie_id
  # values disconnected, the actual reported bug.
  if (!"familie_id" %in% names(pop)) {
    stop(
      "`population` must have a `familie_id` column for a household-grain ",
      "register like '", spec$id %||% "this register", "' -- ",
      "generate_background_population() provides one; a hand-built ",
      "population needs to add one so it matches bef's.",
      call. = FALSE
    )
  }
  from <- as_date1(from)
  to <- as_date1(to)
  if (is.na(from) || is.na(to) || to < from) {
    stop("`from` must be a Date on or before `to`.", call. = FALSE)
  }
  win <- clip_requested_window(from, to, effective_coverage(spec, schema))
  from <- win$from
  to <- win$to
  with_rng_seed(seed, {
    if (!nrow(pop) || to < from) {
      return(empty_from_spec(spec))
    }
    y0 <- lubridate::year(from)
    y1 <- lubridate::year(to)
    years <- seq.int(y0, y1)
    dates <- as.Date(sprintf("%d-12-31", years))
    dates <- dates[dates >= from & dates <= to]
    if (!length(dates)) {
      return(empty_from_spec(spec))
    }
    familie_ids <- unique(pop$familie_id)
    n_hh <- length(familie_ids)
    n_y <- length(dates)
    rows <- tibble::tibble(
      familie_id = rep(familie_ids, each = n_y),
      referencetid = rep(dates, times = n_hh),
      # Not a real FAIK key (often empty in deliveries); do not invent person grain.
      pnr = rep(NA_character_, n_hh * n_y)
    )
    emit_schema_table(spec, rows, schema)
  })
}

# Years each person can have events in, from `lo` (birth or window start) to
# `hi` (window end); 0 for someone born after the window.
years_in_window <- function(lo, hi) {
  pmax(as.numeric(hi - lo) + 1, 0) / 365.25
}

# Prescriptions per person per year in LMDB. Source: Statistics Denmark's
# statbank table MEDI1 ("Koeb af receptpligtig medicin"), whole country, all
# ages, all medicine types, 2024: 1012.8 prescriptions per 100 citizens. One
# rate for every age, sex and year: in MEDI1 it runs from about 2 (ages 0-17)
# to about 22 (60 and over) per year, so ages are not realistic.
.LMDB_PER_PERSON_YEAR <- 10

# Number of events per person. `years` is each person's time in the window, in
# years; only lmdb uses it. The other registers draw a count per person for the
# whole window, whatever its length (plausible-tier, uncited).
event_counts <- function(register_id, n, years = rep(1, n)) {
  if (identical(register_id, "dod")) {
    return(stats::rbinom(n, 1L, 0.3))
  }
  if (identical(register_id, "lmdb")) {
    return(stats::rpois(n, .LMDB_PER_PERSON_YEAR * years))
  }
  if (identical(register_id, "cancer")) {
    # Tumours per person (incident cancers); empty tables remain valid.
    return(stats::rpois(n, 0.5))
  }
  if (identical(register_id, "mfr")) {
    # Live births (Levendefoedte) per person; empty tables remain valid.
    return(stats::rpois(n, 0.4))
  }
  if (register_id %in% c("lab_dm_forsker", "laboratorieproevesvar")) {
    # Lab results per person; empty tables remain valid.
    # laboratorieproevesvar is the table SDS has delivered since October 2025
    # in place of lab_dm_forsker, so it gets the same rate.
    return(stats::rpois(n, 2.0))
  }
  if (identical(register_id, "labka")) {
    # Regional lab register, same shape as lab_dm_forsker; empty tables remain valid.
    return(stats::rpois(n, 2.0))
  }
  stats::rpois(n, 0.4)
}

effective_coverage <- function(spec, schema) {
  if (!is.null(spec$coverage)) {
    return(spec$coverage)
  }
  fam_id <- spec$family
  if (!is.null(fam_id) && !is.null(schema$families)) {
    fam <- schema$families[[as.character(fam_id)]]
    if (!is.null(fam) && !is.null(fam$coverage)) {
      return(fam$coverage)
    }
  }
  NULL
}

spec_has_col <- function(spec, id) {
  cols <- spec$columns %||% list()
  any(vapply(cols, function(col) {
    identical(as.character(col$id %||% col$name), id)
  }, logical(1)))
}

clip_requested_window <- function(from, to, coverage) {
  if (!is.null(coverage)) {
    if (!is.null(coverage$from)) {
      from <- max(from, ym_start(coverage$from))
    }
    if (!is.null(coverage$to)) {
      to <- min(to, ym_end(coverage$to))
    }
  }
  list(from = from, to = to)
}

lpr_parent_id <- function(register_id) {
  switch(
    register_id,
    lpr_diag = "lpr_adm",
    lpr_sksopr = "lpr_adm",
    lpr_sksube = "lpr_adm",
    lpr_afl = "lpr_adm",
    lpr_bes = "lpr_adm",
    lpr_opr = "lpr_adm",
    lpr_pas = "lpr_adm",
    lpr_ulyk = "lpr_adm",
    lpr_vente = "lpr_adm",
    lpr_a_diagnose = "lpr_a_kontakt",
    lpr_a_procregistrering = "lpr_a_kontakt",
    t_psyk_diag = "t_psyk_adm",
    t_psyk_afl = "t_psyk_adm",
    t_psyk_opr = "t_psyk_adm",
    t_psyk_pas = "t_psyk_adm",
    t_psyk_pers = "t_psyk_adm",
    t_psyk_sksopr = "t_psyk_adm",
    t_psyk_sksube = "t_psyk_adm",
    t_psyk_ulyk = "t_psyk_adm",
    t_psyk_vente = "t_psyk_adm",
    uaf_diag = "uaf_adm",
    NULL
  )
}
