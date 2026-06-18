# Unit tests for the curation logic. Run from project root:
#   Rscript -e 'testthat::test_file("tests/test_curation.R")'

library(testthat)
library(tibble)
library(dplyr)

root <- if (file.exists("R/clean.R")) "." else ".."
for (f in c("clean", "episodes", "sequences"))
  source(file.path(root, "R", paste0(f, ".R")))

test_that("patient IDs from every source feed collapse to one key", {
  expect_equal(canonical_id(c("P-00001", " 00001 ", "1", "00001")),
               rep("00001", 4))
  expect_true(is.na(canonical_id("")))
  expect_true(is.na(canonical_id("P-")))
})

test_that("mixed date formats parse to the same calendar date", {
  got <- parse_mixed_date(c("1955-03-15", "03/15/1955", "15-Mar-1955"))
  expect_equal(got, rep(as.Date("1955-03-15"), 3))
  # Excel serial for 2021-06-01
  serial <- as.character(as.integer(as.Date("2021-06-01") - as.Date("1899-12-30")))
  expect_equal(parse_mixed_date(serial), as.Date("2021-06-01"))
})

test_that("sentinel functional scores become NA", {
  raw <- tibble(patient_id = "1", episode_id = "E1-1",
                assessment_type = "SOC", assessment_date = "2021-01-01",
                functional_score = c("12", "999", "-1", ""))
  out <- clean_assessments(raw)
  expect_equal(out$functional_score, c(12L, NA, NA, NA))
})

test_that("transposed admit/discharge dates are repaired, open episodes imputed", {
  raw <- tibble(
    episode_id = c("E1-1", "E1-2"),
    patient_id = c("P-00001", "P-00001"),
    care_type  = c("HH", "HH"),
    admit_date = c("2021-03-31", "2021-05-01"),       # first row is transposed
    discharge_date = c("2021-01-10", NA)               # second row is open
  )
  out <- clean_episodes(raw)
  expect_true(all(out$discharge_date >= out$admit_date))
  expect_false(any(is.na(out$discharge_date)))         # open episode imputed
})

test_that("overlapping spells resolve by clinical priority", {
  episodes <- tibble(patient_id = "00001", care_type = "HH",
                     admit_date = as.Date("2021-01-05"),
                     discharge_date = as.Date("2021-03-20"))
  hosp <- tibble(patient_id = "00001", care_type = "INPATIENT",
                 admit_date = as.Date("2021-02-10"),
                 discharge_date = as.Date("2021-02-20"))
  deaths <- tibble(patient_id = character(), death_date = as.Date(character()))
  grid <- build_state_grid(episodes, hosp, deaths, horizon = 4L)
  states <- setNames(as.character(grid$state), grid$m)
  expect_equal(states[["1"]], "HH")
  expect_equal(states[["2"]], "INPATIENT")   # acute beats home health in Feb
  expect_equal(states[["3"]], "HH")
})

test_that("death is absorbing through the horizon", {
  episodes <- tibble(patient_id = "00001", care_type = "HH",
                     admit_date = as.Date("2021-01-05"),
                     discharge_date = as.Date("2021-02-20"))
  hosp <- tibble(patient_id = character(), care_type = character(),
                 admit_date = as.Date(character()), discharge_date = as.Date(character()))
  deaths <- tibble(patient_id = "00001", death_date = as.Date("2021-03-15"))
  grid <- build_state_grid(episodes, hosp, deaths, horizon = 6L)
  tail_states <- grid |> filter(m >= 3) |> pull(state) |> as.character()
  expect_true(all(tail_states == "DECEASED"))
})
