# SHP Care-Trajectory Curation Pipeline

A reproducible R pipeline that turns messy, multi-source home health and hospice
records into validated, sequence-analysis-ready care trajectories.

I built this as a working sample for the Data Curator role with Dr. Marc Scott.
Because the SHP data is proprietary, the repo ships with a seeded simulator that
reproduces the curation problems that actually show up in longitudinal
healthcare feeds — so the entire pipeline runs end-to-end on any machine and the
curation logic is the real point of interest, not the toy data.

## What it does

Five raw extracts (patients, service episodes, OASIS-style assessments, acute
transfers, deaths) arrive with the defects you'd expect from years of separate
EHR feeds:

- patient IDs formatted differently in every table (`P-00001`, ` 00001 `, `1`)
- dates in `ymd`, `mdy`, `dmy`, and Excel-serial form, mixed within one column
- sentinel values (`999`, `-1`, blanks) standing in for missing data
- duplicated patient rows, transposed admit/discharge dates, open episodes
- episodes that overlap each other and acute hospitalizations

The pipeline canonicalizes IDs across sources, parses every date form, recodes
categoricals, repairs or drops impossible records, then maps each patient's
episodes onto an aligned 24-month grid of mutually exclusive care states
(`DECEASED > INPATIENT > HOSPICE > HH > COMMUNITY`, resolved by clinical
priority). The result is a wide one-row-per-patient sequence matrix plus a
patient-level covariate table — exactly the input `TraMineR::seqdef()` expects.

## Run it

```bash
Rscript run_pipeline.R            # 1500 patients, seed 42
Rscript run_pipeline.R 5000 7     # custom size and seed
```

Outputs land in `data/curated/`:

| file | shape | contents |
|---|---|---|
| `sequences_sts.csv` | patient × month | wide state-sequence (STS) matrix |
| `state_grid_long.csv` | patient-month | tidy long form for modelling |
| `patient_covariates.csv` | patient | demographics + derived flags |

Then render the downstream analysis (requires `TraMineR` and `cluster`):

```bash
quarto render analysis/care_trajectories.qmd
```

## Layout

```
R/simulate_shp_data.R   seeded raw-data generator with injected defects
R/validate.R            check/validate/enforce — hard vs soft gates
R/clean.R               per-table cleaning (pure, testable functions)
R/episodes.R            spell assembly + monthly state grid (data.table)
R/sequences.R           wide STS reshape + covariate join
run_pipeline.R          orchestration with validation gates and logging
tests/test_curation.R   testthat suite
analysis/care_trajectories.qmd   sequence-analysis demonstration
```

## Design decisions

**tidyverse for readability, data.table where it earns its place.** Cleaning is
written in dplyr because the evaluation rewards readable, reviewable code. The
one performance-critical step — mapping thousands of episode spells onto a
month grid — uses `data.table::foverlaps`, an interval join that does in one
keyed pass what a row-wise approach would do in a slow loop. This is also the
step that decides state collisions, so correctness and speed both matter there.

**Validation is a gate, not a report you read later.** Every stage runs named
checks. Hard failures (duplicate keys, discharge-before-admit, out-of-range
births) stop the run with a specific message; soft failures (missing sex) warn
but continue. A bad upstream feed can't silently produce a corrupt dataset.

**Deterministic and reproducible.** A fixed seed means the simulated raw data,
the curated output, and every validation count are identical on every run, so
results are auditable and diffs are meaningful.

**Tested.** `tests/test_curation.R` covers ID canonicalization, multi-format
date parsing, sentinel handling, date-transposition repair, priority resolution
on overlaps, and the absorbing-death rule.

```bash
Rscript -e 'testthat::test_file("tests/test_curation.R")'
```

## Adapting to real SHP data

Swap `simulate_shp_data()` for a loader that reads the real extracts into the
same five tibbles. Every `clean_*()` function and the grid builder work
unchanged; the cleaning rules and validation checks become the documented
contract for what the curated dataset guarantees.
