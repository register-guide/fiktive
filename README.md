# fiktive

Generate realistic **fake** Danish register data, so you can write, test,
and teach analysis code without needing real access to Statistics Denmark
(DST).

The data isn't real. It's shaped exactly like the real thing (same column
names, same codes, same join keys), but every value is randomly generated.
Nothing in it comes from an actual person.

## Contents

- [Why would I use this?](#why-would-i-use-this)
- [Install](#install)
- [The 5-minute quickstart](#the-5-minute-quickstart)
- [What registers can I generate?](#what-registers-can-i-generate)
- [Saving your data to files](#saving-your-data-to-files)
- [Joining tables together](#joining-tables-together)
- [Hospital data needs two tables](#hospital-data-needs-two-tables)
- [Where the data model comes from](#where-the-data-model-comes-from)
- [Learn more](#learn-more)
- [Licenses](#licenses)
- [Available registers](#available-registers)

## Why would I use this?

- **Write your analysis script before you have DST access.** Get your
  pipeline working end-to-end on fake data with the right shape, so it's
  ready to run the moment you're inside the real DST environment.
- **Check that your analysis code is actually correct.** fiktive can
  secretly bake a known, true relationship into the data (e.g. "X causes a
  2-point increase in Y") and hand you back that true answer. Run your
  analysis and check whether it finds the number you were told to expect.
- **Teach or demo register-based analysis** without touching real,
  sensitive data.
- **Stress-test your code** against missing values and extreme outliers,
  without needing real messy data to do it.

## Install

```r
install.packages("remotes")   # if you don't already have it
remotes::install_github("register-guide/fiktive")
```

Everything fiktive needs (dplyr, tibble, sksr, codeCollection, etc.)
installs automatically. No extra steps.

## The 5-minute quickstart

Every fiktive script follows the same three steps: **load the schema → make
a population of fake people → generate the registers you want.**

```r
library(fiktive)

# 1. Load the rulebook: column names, types, and codes for real Danish registers
schema <- load_registers_schema()

# 2. Make some fake people (the same people appear in every table you generate)
pop <- generate_background_population(
  n = 100,        # however many people you want -- 100 is just an example
  seed = 1,       # any number; the same seed always gives the same people
  schema = schema
)

# 3. Generate the registers you want, for those people
tables <- generate_registers(
  registers = c("bef", "lmdb"),   # "population register" + "prescriptions" -- pick any ids from the table below
  population = pop,
  schema = schema,
  from = as.Date("2008-01-01"),   # window start -- these dates are just an example, use your own
  to = as.Date("2009-12-31"),     # window end
  seed = 1                        # any number; same seed -> same fake data every time
)

tables$bef    # not required -- just prints the tibble so you can see what you got: fake population snapshots
tables$lmdb   # not required -- same, for fake dispensed prescriptions
```

`tables$bef` and `tables$lmdb` are ordinary tibbles: inspect them, filter
them, join them, just like any other data frame.

`seed = 1` makes it reproducible: run this exact code again and you get
back the exact same fake data.

`generate_background_population()` only strictly needs `n` and `schema`
(`seed` isn't required either, but skip it and you can't reproduce the same
fake people later). Want a specific age range instead of the default
(roughly ages 19-86 as of today)? Pass `age_min`/`age_max` (whole years,
optionally with `reference_date`) or `birth_from`/`birth_to` (actual
dates); see `?generate_background_population` for both styles.

## What registers can I generate?

Anything Statistics Denmark actually has a register for, as long as
[`registers-guide`](https://github.com/register-guide/registers-guide) (the
project fiktive reads its rulebook from) has documented its columns. See the
full, current list at the bottom of this page:
**[Available registers](#available-registers)**.

A few common ones to get started:

| id | What it is |
|---|---|
| `bef` | Population register: who's alive, where they live, marital status |
| `boernemaaling` | Den Nationale Børnedatabase (child health register) | event_from_person | Held by Sundhedsdatastyrelsen. One school measurement per child per school stage, from April 2009. Person key `cprnummer_encrypted`, mapped to `pnr`; height and weight drawn evenly inside the register's own limits for the child's age, with stage, age and BMI computed from them; weight category NA (codes not published) |
| `lmdb` | Prescriptions dispensed at pharmacies |
| `lpr_adm` / `lpr_diag` | Hospital contacts and their diagnoses (see [below](#hospital-data-needs-two-tables)) |
| `dod` | Deaths |
| `udda` | Education |
| `akm` | Employment status |
| `mfr` | Births |

You ask for a register by putting its id in `registers = c(...)`: that's
the whole interface, no matter which register it is.

Column and code names are often short and cryptic (`civst`, `hfaudd`,
`koen = 1`). `codebook("bef", schema)` looks up the real description for
each, in Danish and English. See the [vignette](vignettes/fiktive.Rmd) for details.

## Saving your data to files

`write_register()` saves **one** table. `write_all_registers()` saves **every**
table in a named list (like `tables` from `generate_registers()`) in one
call: it's just a shortcut for calling `write_register()` on each one
yourself.

```r
write_register(tables$bef, "out/bef")      # one table -> writes out/bef.csv
write_all_registers(tables, "out/registers")   # whole list -> writes out/registers/bef.csv, out/registers/lmdb.csv, ...
```

CSV is the default. For parquet instead, add `format = "parquet"` to either
function:

```r
write_register(tables$bef, "out/bef", format = "parquet")    # writes out/bef.parquet
write_all_registers(tables, "out/registers", format = "parquet") # same, for every table
```

Either way, each file also gets a small `.meta.yaml` sidecar recording
exactly how it was generated, so you can always prove later which schema
version and seed made a given file.

## Joining tables together

Every table generated from the same `pop` shares the same people (via
`pnr`, the person-id column), so you join them just like real register
data:

```r
joined <- dplyr::inner_join(
  tables$bef, tables$lmdb,
  by = "pnr", relationship = "many-to-many"
)
```

`relationship = "many-to-many"` is there because `bef` has several
snapshots per person and `lmdb` has several prescriptions per person: a
genuinely many-rows-to-many-rows join, same as in real register data.

## Hospital data needs two tables

Hospital registers work a little differently: one table holds the
**contact** (the hospital visit itself), and a separate table holds the
**diagnoses** attached to that visit, because in real life one visit can
have several diagnoses. So the diagnosis table has no `pnr` of its own. It
only points back to its visit.

The same pattern applies to every other LPR2/LPR psykiatri child table, not
just diagnoses -- operations (`lpr_sksopr`/`lpr_afl`/`lpr_opr`), outpatient
visits (`lpr_bes`), waiting-period tracking (`lpr_pas`/`lpr_vente`),
accident codes (`lpr_ulyk`), and their `t_psyk_*` psychiatric-register
equivalents all point back to a contact the same way.

The join key depends on which version of the register you're using:
**LPR2** (`lpr_adm` and its children above) and **LPR psykiatri**
(`t_psyk_adm` and its children) join on `recnum`; **LPR3** (`lpr_a_kontakt` /
`lpr_a_diagnose` / `lpr_a_procregistrering`) joins on `dw_ek_kontakt`
instead. They're separate register families. Don't mix an LPR2/LPR
psykiatri contact table with an LPR3 diagnosis table or vice versa.

Ask for both in the same call, and join them on `recnum` instead of `pnr`
(LPR2 shown here; swap in the LPR3 ids and `dw_ek_kontakt` for LPR3):

```r
lpr <- generate_registers(
  registers = c("lpr_adm", "lpr_diag"),   # lpr_adm = the visit, lpr_diag = its diagnoses
  population = pop,
  schema = schema,
  from = as.Date("2010-01-01"),   # this call can use its own window -- doesn't have to match other calls
  to = as.Date("2010-12-31"),
  seed = 1
)
diagnoses_with_visits <- dplyr::inner_join(lpr$lpr_diag, lpr$lpr_adm, by = "recnum")
```

A couple of things worth knowing:

- Order in `registers=` doesn't matter, just make sure both ids are in the
  list, or you won't get the one you left out back to join to.
- `lpr`/`tables` came from two separate `generate_registers()` calls with
  different windows, but they share the same `pop`, so `tables$bef` and
  `lpr$lpr_adm` still join on `pnr` if you need both together.
- Not every contact gets a diagnosis row, and some get several. Real
  hospital contacts work the same way (a coded diagnosis isn't
  guaranteed, and one visit can carry multiple). Decide deliberately
  between `inner_join()` (only contacts with a coded diagnosis) and
  `left_join()` (every contact, `NA` diagnosis fields where there isn't
  one) depending on what your analysis needs to handle.

## Where the data model comes from

fiktive doesn't invent what a Danish register looks like. It reads the
column layouts live from
[`register-guide/registers-guide`](https://github.com/register-guide/registers-guide),
a project that documents the real DST register structures. That means:

- The schema can be updated any time, without a new fiktive release.
- To work offline, pass a local copy instead of fetching live:
  `load_registers_schema(source = "path/to/local/registers-guide/schema")`.
- If fiktive doesn't know how to fill in a value safely, it stops with a
  clear error rather than guessing. See below.

`load_registers_schema()` also always merges in fiktive's own bundled
metadata for **DCH** (Diet, Cancer and Health) and **DCH-NG** (...and Next
Generations) as two more registers, `dch` and `dchng` — variable name,
type, and Danish/English label only, per KKH/DCH's data-sharing approval.
This is fiktive's own data, separate from registers-guide, and included
automatically — not a second call to remember. See the
[vignette](vignettes/fiktive.Rmd#dch-and-dch-ng) for how they're built,
where the values come from, and cohort references.

### "SCHEMA GAP" errors

If you see an error starting with `SCHEMA GAP:`, fiktive is telling you it
deliberately refused to make something up, rather than risk giving you
subtly wrong fake data. This usually means either a column needs
information the live schema doesn't have yet, or (for a few registers) the
real-world code list mixes two eras of history with no way to tell them
apart safely. For example, Danish municipality codes were reorganized in
2007, and some old codes were reused for entirely different, unrelated
municipalities. This isn't something to work around in your own code. It's
a gap in the schema itself, worth reporting upstream.

## Learn more

The quickstart above gets you generating and joining fake data shaped
like real registers. The
**[full vignette](vignettes/fiktive.Rmd)** covers everything else: an
opt-in `constraints=` for real-world-shaped defaults, looking up what a column or code means
(`codebook()`), building your own custom register (including from a CSV of
columns), and the whole scenario/truth system for testing whether your
analysis code recovers a known answer (associations, confounding,
missingness, misclassification, immortal time bias, left truncation bias).

Read it right here on GitHub via the link above, or from inside R once
fiktive is installed:

```r
vignette("fiktive", package = "fiktive")
```

## Licenses

- Package code: MIT
- Generated (fake) datasets: [CC-BY-4.0](https://creativecommons.org/licenses/by/4.0/)
- Bundled DCH/DCH-NG metadata (variable name, type, and Danish/English
  label -- see [Where the data model comes
  from](#where-the-data-model-comes-from)): **no license granted for
  reuse.** Shared with fiktive under a specific, scoped, email-based
  approval from KKH/DCH, not something registers-guide or DST publishes
  openly -- neither the MIT nor the CC-BY-4.0 term above covers it. It's
  included here only as far as that approval allows (to drive fiktive's
  own fake-data generation); redistributing or reusing it outside fiktive
  needs your own permission from KKH/DCH, not a license from this repo.

fiktive **creates** fictitious tables. It never extracts rows from a real
Danish register.

## Available registers

Pass any `id` below to `registers=` in `generate_register()` /
`generate_registers()`. No `generate_custom_register()` step needed. That
function is only for columns the guide doesn't define (see the
[vignette](vignettes/fiktive.Rmd)).

This is the set of DST registers fiktive can currently generate -- not the
full live schema. registers-guide's schema keeps growing (it now documents
many more registers than fiktive implements yet); a register showing up in
`names(load_registers_schema()$registers)` isn't automatically generatable
here -- `generate_register()` errors with "is in the schema but is not
implemented yet" for anything not in the table below, which is the
definitive, up-to-date list of what actually works.

| id | Register | Grain | Notes |
|---|---|---|---|
| `akm` | Arbejdsklassifikationsmodulet (labour classification) | person_reference_date | Socioeconomic status per person per year (employed, unemployed, pensioner, …). Occupation/industry (`disco08_alle_indk_13`/`nace_db07_13`) need DST's public DISCO-08/NACE code lists; errors with a `SCHEMA GAP` otherwise rather than inventing codes. No registration required, but fiktive never downloads them on its own -- set `options(fiktive.fetch_disco08 = TRUE, fiktive.fetch_nace_db07 = TRUE)` first (see `?load_csv_code_system`) |
| `bef` | Befolkningen (population register) | person_reference_date | Quarterly population snapshot: demographics, municipality, marital status. `kom` (municipality) is uniform by default; pass `constraints = "weighted_municipality"` to weight it by real 2026 municipality population instead (Copenhagen far more often than Læsø) |
| `cancer` | Cancerregisteret | event_from_person | One row per incident cancer diagnosis. Under `constraints = "valid_diagnosis_sex_age"`, never assigns a diagnosis chapter impossible for the patient's sex/age (same rule as `lpr_diag`) |
| `dod` | Døde i Danmark (deaths) | event_from_person | One row per death; date of death |
| `dodsaars` | Dødsårssagsregistret | event_from_person | Cause of death 1970–2001. Closed |
| `dodsaasg` | Dødsårsagsregister | event_from_person | Cause of death 2002–2022. Closed |
| `dodsaarsager` | Dødsårsagsregister | event_from_person | Cause of death 2022–. Current |
| `faik` | Familieindkomster (family income) | household_year | Household-level income, keyed on household not person. `familie_id` comes from the population (`generate_background_population()`), the same as `bef`'s -- join `bef`/`faik` on `familie_id` + year, the standard household-income pattern, and it actually matches |
| `lab_dm_forsker` | Laboratoriedatabasens Forskertabel | event_from_person | Lab test results per request. `analysiscode` needs an NPU code catalogue; errors with a `SCHEMA GAP` otherwise rather than inventing codes. Fastest fix: `options(fiktive.labterm_fetch_ifcc = TRUE)` before generating -- downloads and caches the free, no-registration public IFCC C-NPU list. The complete Danish LabTerm catalogue instead requires SDS registration; point `FIKTIVE_LABTERM` (or option `fiktive.labterm`) at it if you have one. `value`/`unit`/reference interval are realistic for 30 common analytes; 25 of those (electrolytes, renal, liver enzymes, lipids, glucose, ...) use the actual reference interval from Rustad et al., *The Nordic Reference Interval Project 2000*, Scand J Clin Lab Invest 2004;64(4):271-284, [doi:10.1080/00365510410006324](https://doi.org/10.1080/00365510410006324) -- see `R/catalogue-labterm-analytes.R` for the full table and which 5 aren't NORIP-sourced. Any other NPU code still falls back to a bare placeholder value |
| `laboratorieproevesvar` | Laboratoriedatabasen | event_from_person | The lab table Sundhedsdatastyrelsen has delivered since October 2025 in place of `lab_dm_forsker`. Same generator and the same `analysiscode` catalogue requirement; three columns have new names (`cprnummer`, `samplevalue`, `rekvirent_id_type`), and `samplevalue` gets the per-analyte range that `value` gets |
| `labka` | LABKA-forskningsdatabasen | event_from_person | Regional lab register (Central/North Denmark regions only), held by Aarhus University Hospital, not DST/SDS. Same shape, `analysiscode` catalogue requirement, and per-analyte `value`/`unit`/reference interval as `lab_dm_forsker`; its own join key is `cpr`, mapped to `pnr` like `lab_dm_forsker`'s `patient_cpr` |
| `lmdb` | Lægemiddeldatabasen (prescription register) | event_from_person | One row per dispensed prescription |
| `lpr_adm` | Landspatientregistret (LPR2): admin/contact | event_from_person | Parent for `lpr_diag` / `lpr_sksopr` / `lpr_sksube` / `lpr_afl` / `lpr_bes` / `lpr_opr` / `lpr_pas` / `lpr_ulyk` / `lpr_vente` |
| `lpr_diag` | LPR2: diagnoser | expand_from_parent | Child of `lpr_adm` (join on `recnum`). Under `constraints = "valid_diagnosis_sex_age"`, diagnosis codes never assign a chapter that's impossible for the patient's sex or age (e.g. a pregnancy code to a man, a perinatal code to someone past infancy) |
| `lpr_sksopr` | LPR2: operationer | expand_from_parent | Child of `lpr_adm` (join on `recnum`) |
| `lpr_sksube` | LPR2: undersøgelser og behandlinger | expand_from_parent | Child of `lpr_adm` (join on `recnum`) |
| `lpr_afl` | LPR2: aflyste operationer (cancelled operations) | expand_from_parent | Child of `lpr_adm` (join on `recnum`) |
| `lpr_bes` | LPR2: ambulante besøgsdatoer (outpatient visit dates) | expand_from_parent | Child of `lpr_adm` (join on `recnum`) |
| `lpr_opr` | LPR2: operationer efter ICD8 klassifikationen | expand_from_parent | Child of `lpr_adm` (join on `recnum`). The pre-SKS historical operation coding, alongside `lpr_sksopr`'s modern SKS coding |
| `lpr_pas` | LPR2: passiv ventetid (passive waiting time) | expand_from_parent | Child of `lpr_adm` (join on `recnum`) |
| `lpr_ulyk` | LPR2: ulykkeskoder (accident codes) | expand_from_parent | Child of `lpr_adm` (join on `recnum`) |
| `lpr_vente` | LPR2: ventetid (waiting period tracking) | expand_from_parent | Child of `lpr_adm` (join on `recnum`) |
| `lpr_foedsler` | LPR2: fødsler (birth record attached to the mother's admission) | event_from_person | Newborn length/weight/parity and midwife/doctor/specialist visit counts are curated (realistic, not generic noise) |
| `lpr_udtilsgh` | LPR2: oplysninger om sygehus og afdeling (discharge destination) | event_from_person | |
| `lpr_a_kontakt` | LPR3: kontaktoplysninger | event_from_person | Parent for `lpr_a_diagnose` / `lpr_a_procregistrering` |
| `lpr_a_diagnose` | LPR3: diagnoseoplysning | expand_from_parent | Child of `lpr_a_kontakt` (join on `dw_ek_kontakt`). Under `constraints = "valid_diagnosis_sex_age"`, never assigns a diagnosis chapter impossible for the patient's sex/age (same rule as `lpr_diag`) |
| `lpr_a_procregistrering` | LPR3: procedureregistreringer | expand_from_parent | Child of `lpr_a_kontakt` (join on `dw_ek_kontakt`) |
| `smr` | Sygehusmedicinregisteret (hospital medication) | event_from_person | Held by Sundhedsdatastyrelsen. One row per medicine given or dispensed at a public hospital, from 15 May 2018. Person key `v_cpr`, mapped to `pnr`; `c_atc` drawn from the WHO ATC catalogue; `c_slettet` 0 or 1; dose 0 occurs |
| `t_psyk_adm` | LPR psykiatri: administrative oplysninger | event_from_person | Parent for `t_psyk_diag` / `t_psyk_afl` / `t_psyk_opr` / `t_psyk_pas` / `t_psyk_pers` / `t_psyk_sksopr` / `t_psyk_sksube` / `t_psyk_ulyk` / `t_psyk_vente`; separate from `lpr_adm` |
| `t_psyk_diag` | LPR psykiatri: diagnoser | expand_from_parent | Child of `t_psyk_adm`. Under `constraints = "valid_diagnosis_sex_age"`, never assigns a diagnosis chapter impossible for the patient's sex/age (same rule as `lpr_diag`) |
| `t_psyk_sksopr` | LPR psykiatri: operationer | expand_from_parent | Child of `t_psyk_adm` (join on `recnum`). Psychiatric parallel to `lpr_sksopr` -- same SKS surgical-code kind |
| `t_psyk_sksube` | LPR psykiatri: undersøgelser | expand_from_parent | Child of `t_psyk_adm` (join on `recnum`). Psychiatric parallel to `lpr_sksube` |
| `t_psyk_afl` | LPR psykiatri: aflyste procedurer (cancelled procedures) | expand_from_parent | Child of `t_psyk_adm` (join on `recnum`) |
| `t_psyk_opr` | LPR psykiatri: operationer efter ICD8 klassifikationen | expand_from_parent | Child of `t_psyk_adm` (join on `recnum`) |
| `t_psyk_pas` | LPR psykiatri: passiv ventetid | expand_from_parent | Child of `t_psyk_adm` (join on `recnum`) |
| `t_psyk_pers` | LPR psykiatri: ambulante besøg (outpatient visit/staff info) | expand_from_parent | Child of `t_psyk_adm` (join on `recnum`) |
| `t_psyk_ulyk` | LPR psykiatri: ulykkeskoder | expand_from_parent | Child of `t_psyk_adm` (join on `recnum`) |
| `t_psyk_vente` | LPR psykiatri: ventetid | expand_from_parent | Child of `t_psyk_adm` (join on `recnum`) |
| `t_psyk_psykio` | LPR psykiatri: særlige psykiatriske oplysninger (admission/discharge legal basis) | event_from_person | |
| `t_psyk_udtilsgh` | LPR psykiatri: oplysninger om sygehus og afdeling (discharge destination) | event_from_person | |
| `mfr` | MFR: levendefødte | event_from_person | One row per live birth (mother + child) |
| `sysi` | Sygesikring (6-cifret) | event_from_person | Primary-care fee settlements |
| `sssy` | Sygesikring (6-cifret) | event_from_person | Continuation of `sysi`; same shape |
| `udda` | Uddannelser (BUE, education) | person_reference_date | Completed-education code per person per year |
| `vnds` | Historiske vandringer (migrations) | event_from_person | One row per migration event (immigration or emigration) |
| `vnds_hist` | Historiske vandringer 1973–2004 | event_from_person | Frozen; closed, not updated |
| `vnds_ind` | Indvandringer (immigrations, 2005–) | event_from_person | One row per immigration |
| `vnds_ud` | Udvandringer (emigrations, 2005–) | event_from_person | One row per emigration |

`expand_from_parent` registers need their parent generated in the same
`registers=` call (or already generated); see [Hospital data needs two
tables](#hospital-data-needs-two-tables) above.

`labka` is external to DST/SDS -- registers-guide's own schema comment
notes there's no published variable list to check column names against, so
every column is sourced from the literature rather than a data dictionary:
Arendt JFH, Hansen AT, Ladefoged SA, Sørensen HT, Pedersen L, Adelborg K.
Existing Data Sources in Clinical Epidemiology: Laboratory Information
System Databases in Denmark. *Clinical Epidemiology.* 2020;12:469-475.
[doi:10.2147/CLEP.S245060](https://doi.org/10.2147/CLEP.S245060)

Bundled separately: **`dch` and `dchng`** (Diet, Cancer and Health / ...and
Next Generations), `one_row_per = person`, generated and joined the exact
same way as the DST registers above -- no separate function. That's the
complete list. See [Where the data model comes
from](#where-the-data-model-comes-from) and the
[vignette](vignettes/fiktive.Rmd#dch-and-dch-ng) for details.

**No RKKP (clinical quality database) registers are bundled here yet.**
If you need one, you can add it yourself as an external register with
[`generate_custom_register()`](vignettes/fiktive.Rmd) -- or open a
[GitHub issue](https://github.com/register-guide/fiktive/issues) or email
saras@clin.au.dk with which one, and I'll work on adding it.
