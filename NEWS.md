# fiktive 0.0.0.9000

fiktive has not been released yet (no version bump past this placeholder,
no tag). This first entry describes what the package can do as of now,
rather than a commit-by-commit history.

## Child health: boernemaaling

* `boernemaaling`, the main table of Sundhedsdatastyrelsen's Danish National
  Child Health Register (Børnedatabasen) in its February 2026 data model, now
  generates. One school measurement per child per school stage (88% of
  children in indskoling, 65% in mellemtrin and udskoling), from April 2009.
  Height and weight are drawn evenly inside the register's own plausibility
  limits for the child's age, so they are structurally valid but not
  realistic growth. School stage, age, BMI and the stage flags are computed
  from them. Weight category is NA, because its codes are not published.
* `vaegt` is only derived from `bmi` and `stahqjde` when the register has
  both (DCH). Existing seeds give the same data as before.

## Laboratory results: laboratorieproevesvar

* `laboratorieproevesvar`, the laboratory table Sundhedsdatastyrelsen has
  delivered since October 2025 in place of `lab_dm_forsker`, now generates.
  It uses the `lab_dm_forsker` generator (2.0 results per person, NPU codes,
  per-analyte ranges) under the new column names: `cprnummer`, `samplevalue`
  and `rekvirent_id_type`.

## LMDB and LPR: events per person-year

* Breaking: `lmdb` now gives each person about 10 prescriptions per year in
  the window (Poisson, mean 10 x years from birth or window start to window
  end). Before, everyone got 1.5 in total whatever the window, so a cohort
  followed for 30 years had almost no prescriptions in any given year. The
  rate is from Statistics Denmark's statbank table MEDI1: 1012.8
  prescriptions per 100 citizens in 2024, whole country, all ages. It is the
  same for every age, sex and year.
* Breaking: hospital contacts work the same way. `lpr_adm` gets 2.0 contacts
  per person-year, `t_psyk_adm` 0.2 and `lpr_a_kontakt` 2.2, from Statistics
  Denmark's statbank table SBR04 (hospital stays per person in the
  population, 2024). Before, everyone got 1.2 contacts in total. Their child
  tables (`lpr_diag`, `t_psyk_diag`, `lpr_a_diagnose` ...) follow. Up to the
  end of 1994, when LPR2 held admissions only, `lpr_adm` gets 0.19 per
  person-year: 982,188 admissions (statbank table UD3) in a population of
  5,196,641 (BEFOLK1) in 1994. `uaf_adm` has no source and keeps 1.2 per
  person over the window.
* Existing seeds give different `lmdb`, LPR and psychiatric data, and far more
  rows over long windows.

## ICD-8 before 1994

* LPR2 diagnoses and `dodsaars` causes of death before 1994 can now be
  generated. The guide's schema describes Sundhedsdatastyrelsen's ICD-8 list
  (`SGDklass_ICD8.txt`) as `values_from.kind: fixed_width`, and the new
  `load_fixed_width_code_system()` reads it. As with the DST csv lists it is
  opt-in: set `options(fiktive.fetch_icd8 = TRUE)` to download it, or point
  `fiktive.icd8` at a copy. Without it, years before 1994 still stop with a
  `SCHEMA GAP`. Codes are drawn evenly among the versions valid on each row's
  date, so a code that changed meaning (07000 in 1987) or came later (44692,
  Kawasaki, from 1981) is right for its year. Rows dated before the list starts
  (April 1971; `dodsaars` runs from 1970) are NA with a warning. Existing seeds
  do not change: these years stopped with an error before.
* Known limitation: child diagnosis rows take their date from the contact's
  `d_inddto`, so a contact admitted in 1993 and discharged in 1994 gets ICD-8.
  Sundhedsdatastyrelsen ties the change to the discharge date.

## SMR (hospital medication)

* `smr` (Sygehusmedicinregisteret) now generates: one row per medicine given
  or dispensed at a public hospital, with the columns of the registers-guide's
  `smr.yaml` (Sundhedsdatastyrelsen's data declaration for SMR, June 2026).
  `d_adm` is a datetime never before 15 May 2018, when reporting began;
  `v_cpr` is a person in the population; `c_atc` is drawn from the WHO ATC
  catalogue; `c_slettet` is 0 or 1; and dose 0 occurs, as it did before the
  regions moved to reporting guide 2.0. The rate (1.5 per person), the 2%
  deleted rows, the 5% dose 0 and the dose range are uncited, plausible-tier
  choices. Existing seeds do not change: no shared code was touched.

## DRG tariff tables and FTBARN

* `drg_sghforlob` (DRG hospital courses) and `drg_kontakter` (their contacts)
  now generate. Each course gets a DRG group drawn from Sundhedsdatastyrelsen's
  published tariff list "DRG-takster 2026" (916 groups, bundled as
  `inst/extdata/drg-takster-2026.csv`, built by `data-raw/drg_tariffs.R`) and
  that group's real tariff and trim point. Groups are drawn evenly, so the price
  distribution is not Denmark's. Stays stay within the trim point (no long-stay
  price), and `aktivitetsaar` is the year the course ended. Every contact in
  `drg_kontakter` points to a course through `drgsghforlob_id`, when both are
  generated with the same seed.
* `ftbarn` (Fertilitet - boern) now generates: one row per child, with `MOR1`
  and `FAR1` the same mother and father as `mfr`'s `cpr_moder` and
  `cpr_fader`. Parents are now assigned once per child born from 1973, the
  same way for both registers, so `mfr` changes again for a given seed.

## Births, twins and open LPR2 contacts (existing seeds change)

* `generate_background_population()` now makes twins: 20.9 twin deliveries
  per 1,000 deliveries (Denmark 2010, Heino et al. 2016, PLoS One
  11(3):e0149252, doi:10.1371/journal.pone.0149252, Table 1). A twin pair is
  two neighbouring `pnr`s with the same `foed_dag`. Triplets are left out.
* `mfr` (Levendefoedte) is now built from the population itself, one row per
  person born inside the window. `foedselsdato` is the child's own birth
  date (it used to be a random event date after birth). `cpr_moder` is a
  woman in the population aged 15-49 with no delivery in the year before,
  and `cpr_fader` a man aged 15-64, so mother, father and child all join to
  `bef`; mothers can have several deliveries, and twins share one mother and
  one father. The age bands and the one-year gap are plausibility rules, not
  values from any delivery. `koen_barn` is still undocumented noise: DST
  does not document its coding.
* `uaf_adm` and `uaf_diag` (LPR2 somatic contacts still open when DST took
  its copy) now generate, with the same generator as `lpr_adm`/`lpr_diag`.
* **Seeds:** the same seed now gives different data. `foed_dag` changes for
  about 2% of people (the second twin of each pair); `koen` and `familie_id`
  do not. Every register that uses `foed_dag` can shift slightly for those
  people, and `mfr` is different throughout.

## Core generation

* `generate_register()` / `generate_registers()` generate fictitious data
  for real Danish administrative registers (BEF, LPR, LMDB, MFR, cancer,
  deaths, migrations, labs, ...), driven entirely by the
  [registers-guide](https://github.com/register-guide/registers-guide)
  schema -- no hardcoded column lists.
* `generate_background_population()` creates the shared population
  (`pnr`, `foed_dag`, `koen`, `familie_id`) that every register call joins
  on, so the same fake people appear consistently across tables.
* `generate_custom_register()` describes a register that isn't in the
  schema at all (a study cohort, a questionnaire, a set of scores) and
  generates structural noise for it the same way, joinable via `pnr` or a
  custom household key.
* LPR2's and LPR psykiatri's other real child tables -- operations
  (`lpr_sksopr`/`lpr_afl`/`lpr_opr` and their `t_psyk_*` psychiatric
  equivalents), outpatient visits (`lpr_bes`), waiting-period tracking
  (`lpr_pas`/`lpr_vente`), accident codes (`lpr_ulyk`), birth records
  (`lpr_foedsler`, with curated newborn length/weight/parity and visit
  counts), and discharge destination (`lpr_udtilsgh`/`t_psyk_udtilsgh`) --
  generate the same way as `lpr_diag`/`lpr_sksopr` already did, joined to
  their parent admission on `recnum`.
* Structural noise by default (every code valid, drawn uniformly, no
  attempt to look like real Denmark); opt into `constraints=` for
  real-world-shaped defaults (`weighted_municipality`,
  `valid_diagnosis_sex_age`, `weighted_lprindberetningssystem`).
* Curated, realistic value ranges (not generic noise) for columns where a
  generic uniform draw would be structurally wrong -- gestational age,
  Apgar scores, lab reference intervals, clinical vitals, and more -- with
  a documented, two-tier "cited vs. plausible-clinical" provenance split
  throughout.

## Bundled DCH / DCH-NG cohort data

* `dch` and `dchng` (Diet, Cancer and Health / ...and Next Generations)
  ship bundled inside the package and generate exactly like any DST
  register. Variable name, type, and label only, per the cohorts' own
  data-sharing approval -- no real data, no license to reuse the metadata
  outside fiktive.
* Each collapses ~8 (dch) or ~19 (dchng) real underlying SAS datasets into
  one register per cohort; a `dataset` field on every column (surfaced by
  `codebook()`) still records which real table a column came from.
* Numeric/categorical ranges are two-tier: a handful of anthropometric/
  biomarker anchors are cited directly from each cohort's own published
  profile paper (Lacoppidan et al. 2015 for dch; Zhang et al. 2025 for
  dchng); `dch_range_source()` (or `codebook()`'s `value_source` column)
  reports which tier a given column is in.
* `vaegt` (weight) is derived from `bmi` and `stahqjde` (height) so the
  three can never disagree on the same row -- the one cross-column
  reconciliation fiktive does for DCH/DCH-NG. `vaegtc`/`energitot`/
  nutrient `_tot`/`_ffq`/`_ktsk` trios are not reconciled against their
  own components -- documented, not silently wrong.
* Both cohorts' real 1993-12/1997-05 and 2015-03/2019-12 recruitment
  windows are respected: a requested `from`/`to` outside that window
  correctly returns zero rows instead of fabricating out-of-era
  participation dates.

## Code systems and external catalogues

* Real code systems for diagnosis codes (ICD-10, ICD-10-SKS via `sksr`),
  procedures (SKS), ATC drug codes, and DST classifications (`koen`,
  `kom`, ...) -- never invented lists.
* Lab analyte values (`lab_dm_forsker`, `labka`) use real NORIP reference
  intervals for 25 common analytes where the value is grounded in Rustad
  et al. 2004's own Table I, not guessed.
* External catalogues fiktive won't fabricate (LabTerm/NPU codes, WHOCC's
  ATC index, DST's DISCO-08/NACE classifications for `akm`) are opt-in
  runtime fetches (`load_labterm_catalogue()`, `load_whocc_atc_catalogue()`,
  `load_csv_code_system()`) -- off by default so tests and offline use
  stay deterministic; generating a column that needs one without it
  configured is a `schema_gap()` naming exactly what's missing and how to
  supply it, never silently-wrong noise.
* `schema_gap()` is the general "the schema doesn't provide this, don't
  invent it" signal used throughout the package.

## Scenarios: planting a known, testable answer

* `scenario_association()`, `scenario_confounding()`,
  `scenario_misclassification()`, `scenario_mnar()`,
  `scenario_complete_case()`, `scenario_immortal_time()`, and
  `scenario_left_truncation()` overlay a specific, documented relationship
  (or bias) on top of the structural draw -- for testing analysis code
  against a *known* answer, not just plausible-looking background noise.
* `get_truth()` returns the planted answer for anything generated with a
  scenario; `get_scenario()` returns the scenario object itself. Neither
  needs passing in by hand -- both come free with the generated table.
* `time_to_event` is a dedicated grain (via `generate_custom_register()`)
  for immortal time bias and left truncation testing, with a fixed
  column shape driven entirely by the scenario.

## Fidelity, documentation, and I/O

* `fidelity = "messy"` (plus `na_rate`/`outlier_rate` overrides) adds
  cosmetic missingness/outliers on top of a clean structural draw, for
  pipeline robustness testing -- independent of what any scenario plants.
* `codebook()` surfaces registers-guide's/fiktive's own human-readable
  column and value labels (Danish and English) for any register, whether
  or not you've generated anything yet; `label_columns()` attaches that
  same text as a `"label"` attribute directly on a generated table's
  columns, without renaming them.
* `register_stamps()` reports what a generated table's fidelity/seed/
  schema provenance actually was.
* `write_register()` / `write_all_registers()` write generated tables to
  CSV or Parquet, including hive-partitioned by year.
