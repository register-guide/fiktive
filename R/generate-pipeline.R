# Parent contact + expand-from-parent pipelines (loaded with generate.R).

# Hospital contacts per person per year. Source: Statistics Denmark's statbank
# table SBR04 ("Sygehusbenyttelse i befolkningen"), 2024, all ages, both sexes,
# key figure "Ophold per person": 2.0 somatic, 0.2 psychiatric, 2.2 either.
# The denominator is the whole population: SBR03 shows at least 8.4 million
# stays among 3.0 million people with any stay, more than 2.2 per patient.
# Simplifications: a DST "ophold" joins contacts less than four hours apart,
# so real LPR has somewhat more contacts; the rate is the same for every age,
# sex and year. uaf_adm (outpatient courses still open) has no such source and
# keeps 1.2 per person over the whole window.
.CONTACTS_PER_PERSON_YEAR <- c(lpr_adm = 2.0, t_psyk_adm = 0.2, lpr_a_kontakt = 2.2)

# Before 1995 LPR2 held admissions only (outpatient and emergency contacts
# from 1995), so lpr_adm uses the admission rate up to the end of 1994.
# Source: Statistics Denmark's statbank tables UD3 (admissions, whole country)
# and BEFOLK1 (population on 1 January): 982,188 admissions and 5,196,641
# people in 1994 (1991: 955,736 and 5,146,469), about 0.19 per person-year.
.LPR2_ADMISSIONS_ONLY_UNTIL <- as.Date("1994-12-31")
.LPR2_ADMISSIONS_PER_PERSON_YEAR <- 0.19

generate_parent_contacts <- function(population, schema, spec, from, to, seed) {
  pop <- validate_population(population)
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
    n_people <- nrow(pop)
    lo <- pmax(pop$foed_dag, from)
    hi <- rep(to, n_people)
    rate <- .CONTACTS_PER_PERSON_YEAR[spec$id]
    if (is.na(rate)) {
      rows <- contact_rows(pop, lo, hi, stats::rpois(n_people, 1.2))
    } else if (identical(spec$id, "lpr_adm")) {
      # Two periods: admissions only up to 1994, all contacts from 1995.
      cut <- .LPR2_ADMISSIONS_ONLY_UNTIL
      early_hi <- pmin(hi, cut)
      late_lo <- pmax(lo, cut + 1L)
      early <- stats::rpois(n_people, .LPR2_ADMISSIONS_PER_PERSON_YEAR * years_in_window(lo, early_hi))
      late <- stats::rpois(n_people, rate * years_in_window(late_lo, hi))
      rows <- dplyr::bind_rows(
        contact_rows(pop, lo, early_hi, early),
        contact_rows(pop, late_lo, hi, late)
      )
      rows <- rows[order(rows$pnr, rows$event_date), , drop = FALSE]
    } else {
      rows <- contact_rows(pop, lo, hi, stats::rpois(n_people, rate * years_in_window(lo, hi)))
    }
    if (!nrow(rows)) {
      return(empty_from_spec(spec))
    }
    n <- nrow(rows)
    rows$contact_id <- sprintf("C%010d", seq_len(n))
    rows$recnum <- rows$contact_id
    rows$dw_ek_kontakt <- rows$contact_id
    stay <- sample.int(15L, n, replace = TRUE) - 1L
    rows$discharge_date <- rows$event_date + stay
    rows$referencetid <- rows$event_date
    if (spec_has_col(spec, "kont_starttidspunkt")) {
      tod <- sample.int(24L * 3600L, n, replace = TRUE) - 1L
      start0 <- as.POSIXct(
        paste(format(rows$event_date, "%Y-%m-%d"), "00:00:00"),
        tz = "UTC"
      )
      rows$event_datetime <- start0 + tod
      rows$discharge_datetime <- rows$event_datetime + stay * 86400
    }
    emit_schema_table(spec, rows, schema)
  })
}

# One row per contact: person i gets n_ev[i] dates drawn evenly in
# [lo[i], hi[i]] (none when lo[i] > hi[i]).
contact_rows <- function(pop, lo, hi, n_ev) {
  pieces <- vector("list", nrow(pop))
  for (i in seq_len(nrow(pop))) {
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
  dplyr::bind_rows(pieces)
}

generate_expand_from_parent <- function(population, schema, spec, from, to, seed) {
  parent_id <- lpr_parent_id(spec$id %||% spec$name)
  if (is.null(parent_id)) {
    schema_gap(
      sprintf("expand-from-parent mapping for '%s'", spec$id %||% "register"),
      "a documented parent contact register"
    )
  }
  parent_spec <- schema$registers[[parent_id]]
  if (is.null(parent_spec)) {
    schema_gap(
      sprintf("parent register '%s' for '%s'", parent_id, spec$id %||% "child"),
      "the parent register YAML in registers/"
    )
  }
  with_rng_seed(seed, {
    parent_tbl <- generate_parent_contacts(
      population, schema, parent_spec, from, to, seed = NULL
    )
    # koen/foed_dag are not schema columns of the parent contact register
    # (emit_schema_table already dropped them), so re-attach them from
    # population by pnr -- a lookup, not a fresh random draw, so it doesn't
    # touch the RNG stream. Used only so fill_schema_column can rule out
    # sex/age-incoherent diagnosis chapters when expanding to children.
    if ("pnr" %in% names(parent_tbl) && nrow(parent_tbl)) {
      pop <- validate_population(population)
      m <- match(parent_tbl$pnr, pop$pnr)
      parent_tbl$koen <- pop$koen[m]
      parent_tbl$foed_dag <- pop$foed_dag[m]
    }
    expand_child_rows(parent_tbl, spec, schema)
  })
}

parent_event_when <- function(parent_tbl) {
  # LPR2: the discharge date, since Sundhedsdatastyrelsen's documentation
  # describes the change from ICD-8 to ICD-10 by discharge date (a stay from
  # December 1993 to January 1994 is coded in ICD-10). The admission date
  # where no discharge date is given.
  if ("d_uddto" %in% names(parent_tbl) && "d_inddto" %in% names(parent_tbl)) {
    return(dplyr::coalesce(parent_tbl$d_uddto, parent_tbl$d_inddto))
  }
  if ("d_inddto" %in% names(parent_tbl)) {
    return(parent_tbl$d_inddto)
  }
  if ("kont_starttidspunkt" %in% names(parent_tbl)) {
    return(parent_tbl$kont_starttidspunkt)
  }
  schema_gap(
    "parent event/contact date",
    "d_inddto or kont_starttidspunkt on the parent table"
  )
}

child_join_key <- function(parent_tbl, spec) {
  keys <- spec$join_keys
  if (!is.null(keys) && length(keys)) {
    k <- as.character(keys[[1]])
    if (k %in% names(parent_tbl)) {
      return(k)
    }
  }
  if ("dw_ek_kontakt" %in% names(parent_tbl)) {
    return("dw_ek_kontakt")
  }
  if ("recnum" %in% names(parent_tbl)) {
    return("recnum")
  }
  schema_gap(
    sprintf("join key for '%s'", spec$id %||% "child"),
    "join_keys pointing at a parent contact id"
  )
}

child_event_counts <- function(register_id, n) {
  if (register_id %in% c("lpr_diag", "lpr_a_diagnose", "uaf_diag")) {
    return(stats::rpois(n, 1.5))
  }
  stats::rpois(n, 0.6)
}

expand_child_rows <- function(parent_tbl, spec, schema) {
  if (!nrow(parent_tbl)) {
    return(empty_from_spec(spec))
  }
  key <- child_join_key(parent_tbl, spec)
  when <- parent_event_when(parent_tbl)
  keep <- in_ym_coverage(when, effective_coverage(spec, schema))
  parent_tbl <- parent_tbl[keep, , drop = FALSE]
  when <- when[keep]
  if (!nrow(parent_tbl)) {
    return(empty_from_spec(spec))
  }
  n_parent <- nrow(parent_tbl)
  n_ch <- child_event_counts(spec$id, n_parent)
  idx <- rep(seq_len(n_parent), times = n_ch)
  if (!length(idx)) {
    return(empty_from_spec(spec))
  }
  event_date <- as.Date(when[idx])
  key_vals <- as.character(parent_tbl[[key]][idx])
  rows <- tibble::tibble(
    contact_id = key_vals,
    recnum = key_vals,
    dw_ek_kontakt = key_vals,
    event_date = event_date,
    referencetid = event_date
  )
  # Not schema columns of the child register (emit_schema_table only ever
  # writes out spec$columns) -- carried through only so fill_schema_column
  # can rule out sex/age-incoherent diagnosis chapters for icd10_sks.
  if ("koen" %in% names(parent_tbl)) {
    rows$koen <- parent_tbl$koen[idx]
  }
  if ("foed_dag" %in% names(parent_tbl)) {
    rows$foed_dag <- parent_tbl$foed_dag[idx]
  }
  if ("kont_starttidspunkt" %in% names(parent_tbl)) {
    rows$event_datetime <- as.POSIXct(parent_tbl$kont_starttidspunkt[idx], tz = "UTC")
  }
  if ("kont_sluttidspunkt" %in% names(parent_tbl)) {
    rows$discharge_datetime <- as.POSIXct(parent_tbl$kont_sluttidspunkt[idx], tz = "UTC")
  }
  if ("d_uddto" %in% names(parent_tbl)) {
    rows$discharge_date <- as.Date(parent_tbl$d_uddto[idx])
  }
  emit_schema_table(spec, rows, schema)
}
