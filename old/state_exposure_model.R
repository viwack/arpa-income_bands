###############################################################################
# State x income band x year exposure-dose model
#
# Question: did plan selections in the bands above 400% FPL fall more in states
# where more of that band had been eligible for a credit only because of ARPA
# (benchmark premium above 8.5% of income)?
#
# Data
#   - CMS OEP State-Level PUFs 2024-2026, sheet "(8) by FPL"
#   - KFF average benchmark premiums by state (40-year-old, second-lowest-cost
#     silver, weighted by county plan selections), 2022-2026 CSVs
#
# Exposure
#   ceiling (% FPL) = 100 * 12 * benchmark / (0.085 * FPL dollars, single person)
#   dose, 400-500% band = clip((ceiling - 400) / 100, 0, 1)   # fraction of band exposed
#   dose, >500% band    = clip((ceiling - 500) / 100, 0, 1)   # exposed share of the 500-600% slice
#   dose, 300-400% band = 0   (comparison band)
#
# Model (OLS on log counts; fixest)
#   ln(count_{s,b,t}) = a_{s,b} + g_{b,t} + d_{s,t} + theta * post_t * dose_{s,b}
#   state x band, band x year, state x year fixed effects; SEs clustered by state.
#   theta = differential effect on a fully exposed band vs. an unexposed band,
#   relative to the 300-400% band. The 2025 x dose term is a pre-trend check.
#
# Inference: with ~30 states, also report permutation p-values (reassign
# ceilings across states) and leave-one-state-out estimates.
#
# Caveats: ceiling is for ONE reference household (age 40, single). Older
# reference ages push every state's ceiling above 500% and remove the variation
# in dose; results at ages >= 50 are not informative.
###############################################################################

library(readxl)
library(readr)
library(dplyr)
library(tidyr)
library(purrr)
library(stringr)
library(fixest)      # install.packages("fixest")

# ----------------------------------------------------------------------------
# 0. Settings
# ----------------------------------------------------------------------------
# Locate a data file by pattern in the working directory. Works whether the file
# name uses spaces or underscores (e.g. "2024 OEP State-Level Public Use File.xlsx").
find_file <- function(pattern, dir = ".") {
  f <- list.files(dir, pattern = pattern, ignore.case = TRUE, full.names = TRUE)
  if (length(f) == 0) {
    stop("No file matching '", pattern, "' in ", normalizePath(dir),
         ". Files here: ", paste(head(list.files(dir), 20), collapse = " | "), call. = FALSE)
  }
  if (length(f) > 1) warning("Multiple files match '", pattern, "'; using ", f[1])
  f[1]
}
PUF_PATHS <- c(
  `2024` = find_file("^2024[ _]OEP[ _]State-Level[ _]Public[ _]Use[ _]File\\.xlsx$"),
  `2025` = find_file("^2025[ _]OEP[ _]State-Level[ _]Public[ _]Use[ _]File\\.xlsx$"),
  `2026` = find_file("^2026[ _]OEP[ _]State-Level[ _]Public[ _]Use[ _]File\\.xlsx$")
)
BENCH_PATHS <- setNames(
  map_chr(2022:2026, ~ find_file(sprintf("^%d[ _]benchmark[ _]premiums\\.csv$", .x))),
  2022:2026)
OUT_DIR   <- "state_model_output"
EXPOSURE_AGE_FACTOR <- 1.0     # 1 = age-40 benchmark. Age 27 ~ 1.048/1.278 (verify age curve)
CEILING_YEAR <- 2026           # benchmark year used for the ceiling
N_PERM <- 5000
set.seed(3)
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

# Usable state exchanges (income band reported sensibly in all three years).
# NY, MN, CT, CO, KY report ~0 above 400% in 2026 with a jump in "unknown FPL";
# DC and RI are suppressed.
SBE_USABLE <- c("CA", "ID", "MA", "MD", "ME", "NJ", "NM", "NV", "PA", "VA", "VT", "WA")

# Federal poverty guidelines, single person. Plan year Y uses the Y-1 guideline.
# Verify AK and HI against HHS.
fpl_for <- function(state, plan_year) {
  tbl <- list(`2025` = c(d = 15060, AK = 18810, HI = 17310),
              `2026` = c(d = 15650, AK = 19550, HI = 17990))
  v <- tbl[[as.character(plan_year)]]
  ifelse(state == "AK", v["AK"], ifelse(state == "HI", v["HI"], v["d"]))
}

# ----------------------------------------------------------------------------
# 1. Benchmark premiums (KFF CSVs: 2 header lines, state rows, notes at bottom)
# ----------------------------------------------------------------------------
state_abb <- c(setNames(state.abb, state.name), "District of Columbia" = "DC")
read_bench <- function(path, yr) {
  lines <- readLines(path, encoding = "UTF-8", warn = FALSE)
  lines <- lines[str_starts(lines, '"') & !str_detect(lines, '^"(Title|Timeframe|Location)')]
  read_csv(I(c('"loc","bm"', lines)), show_col_types = FALSE) |>
    mutate(bm = parse_number(as.character(bm)), year = as.numeric(yr)) |>
    filter(loc %in% names(state_abb), !is.na(bm)) |>
    mutate(state = unname(state_abb[loc])) |>
    select(state, year, bm)
}
bench <- imap_dfr(BENCH_PATHS, ~ read_bench(.x, .y))

ceil_tbl <- bench |>
  filter(year %in% c(2025, 2026)) |>
  mutate(fpl = fpl_for(state, year),
         ceiling_fpl = 100 * 12 * bm * EXPOSURE_AGE_FACTOR / (0.085 * fpl)) |>
  select(state, year, bm, ceiling_fpl) |>
  pivot_wider(names_from = year, values_from = c(bm, ceiling_fpl)) |>
  mutate(dln_bm = log(bm_2026 / bm_2025))
write_csv(ceil_tbl, file.path(OUT_DIR, "01_state_ceilings.csv"))

# ----------------------------------------------------------------------------
# 2. State-level PUF: income bands
# ----------------------------------------------------------------------------
to_num <- function(x) parse_number(as.character(x), na = c("", "NA", "*", "+", "NR"))
# Find the FPL sheet by pattern instead of exact name (sheet titles and numbering
# can differ slightly across downloads). Prints the sheet names it sees if none match.
find_fpl_sheet <- function(path) {
  sh  <- excel_sheets(path)
  hit <- sh[str_detect(str_trim(sh), regex("FPL", ignore_case = TRUE)) &
              !str_detect(sh, regex("dental|BHP", ignore_case = TRUE))]
  if (length(hit) == 0) {
    stop("No sheet containing 'FPL' in ", path, ". Sheets found: ", paste(sh, collapse = " | "))
  }
  if (length(hit) > 1) message("Multiple FPL sheets in ", path, "; using: ", hit[1])
  hit[1]
}

load_fpl <- function(path, yr) {
  read_excel(path, sheet = find_fpl_sheet(path), col_types = "text") |>
    setNames(c("name", "state", "plat", "tot", "lt100", "f100_138", "f100_150",
               "f150_200", "f200_250", "f250_300", "f300_400", "f400_500", "gt500", "oth")) |>
    filter(state != "Total", plat != "All") |>
    mutate(across(tot:oth, to_num), plat = if_else(plat == "SBM", "SBE", plat),
           year = as.numeric(yr))
}
puf <- imap_dfr(PUF_PATHS, ~ load_fpl(.x, .y))

# States on HealthCare.gov in all three years
hc_states <- puf |> group_by(state) |> filter(n() == 3, all(plat == "HC.gov")) |>
  pull(state) |> unique()
message("HealthCare.gov states in all years: ", length(hc_states))

# ----------------------------------------------------------------------------
# 3. Stacked panel: state x band x year, with dose
# ----------------------------------------------------------------------------
build_panel <- function(states) {
  puf |>
    filter(state %in% states) |>
    select(state, year, f300_400, f400_500, gt500) |>
    pivot_longer(c(f300_400, f400_500, gt500), names_to = "band", values_to = "count") |>
    mutate(band = recode(band, f300_400 = "300-400", f400_500 = "400-500", gt500 = ">500")) |>
    left_join(ceil_tbl |> select(state, ceiling = paste0("ceiling_fpl_", CEILING_YEAR), dln_bm),
              by = "state") |>
    mutate(
      dose = case_when(band == "400-500" ~ pmin(pmax((ceiling - 400) / 100, 0), 1),
                       band == ">500"    ~ pmin(pmax((ceiling - 500) / 100, 0), 1),
                       TRUE ~ 0),
      ln_count  = log(count),
      post      = as.numeric(year == 2026),
      y25       = as.numeric(year == 2025),
      post_dose = post * dose,
      y25_dose  = y25 * dose,
      post_rate = post * as.numeric(band != "300-400") * dln_bm
    ) |>
    filter(is.finite(ln_count))
}

fe_formula <- "| state^band + band^year + state^year"
fit <- function(d, rhs) feols(as.formula(paste("ln_count ~", rhs, fe_formula)),
                              data = d, cluster = ~state, notes = FALSE)

tidy_pp <- function(m, label) {
  ct <- coeftable(m)
  tibble(model = label, term = rownames(ct), est_pct = 100 * ct[, 1], se_pct = 100 * ct[, 2],
         n_obs = nobs(m))
}

# ----------------------------------------------------------------------------
# 4. Main results
# ----------------------------------------------------------------------------
samples <- list(`HealthCare.gov states` = hc_states,
                `HC.gov + usable exchanges` = c(hc_states, SBE_USABLE),
                `Usable exchanges only` = SBE_USABLE)

results <- imap_dfr(samples, function(sts, nm) {
  d <- build_panel(sts)
  bind_rows(
    tidy_pp(fit(d, "post_dose"),                     "post x dose"),
    tidy_pp(fit(d, "post_dose + y25_dose"),          "+ 2025 x dose (pre-trend)"),
    tidy_pp(fit(d, "post_dose + post_rate"),         "+ rate-increase control")
  ) |> mutate(sample = nm, n_states = length(sts))
})
print(results, n = Inf)
write_csv(results, file.path(OUT_DIR, "02_main_results.csv"))

# ----------------------------------------------------------------------------
# 5. Randomization inference: reassign ceilings across HealthCare.gov states
# ----------------------------------------------------------------------------
d_hc <- build_panel(hc_states)
theta_obs <- unname(coef(fit(d_hc, "post_dose"))["post_dose"])

theta_perm <- function() {
  perm <- ceil_tbl |> filter(state %in% hc_states) |>
    mutate(ceiling_p = sample(.data[[paste0("ceiling_fpl_", CEILING_YEAR)]]))
  d <- d_hc |>
    select(-dose, -post_dose) |>
    left_join(perm |> select(state, ceiling_p), by = "state") |>
    mutate(dose = case_when(band == "400-500" ~ pmin(pmax((ceiling_p - 400) / 100, 0), 1),
                            band == ">500"    ~ pmin(pmax((ceiling_p - 500) / 100, 0), 1),
                            TRUE ~ 0),
           post_dose = post * dose)
  unname(coef(fit(d, "post_dose"))["post_dose"])
}
perm_draws <- map_dbl(seq_len(N_PERM), ~ theta_perm())
ri <- tibble(theta_obs = theta_obs, p_two_sided = mean(abs(perm_draws) >= abs(theta_obs)),
             placebo_sd = sd(perm_draws))
print(ri); write_csv(ri, file.path(OUT_DIR, "03_randomization_inference.csv"))

# ----------------------------------------------------------------------------
# 6. Leave-one-state-out
# ----------------------------------------------------------------------------
loo <- map_dfr(hc_states, function(s) {
  m <- fit(d_hc |> filter(state != s), "post_dose")
  tibble(dropped = s, theta = unname(coef(m)["post_dose"]))
})
print(loo |> arrange(theta), n = 5); print(range(loo$theta))
write_csv(loo, file.path(OUT_DIR, "04_leave_one_out.csv"))

# ----------------------------------------------------------------------------
# 7. Descriptive: change in each band by exposure group (HealthCare.gov states)
# ----------------------------------------------------------------------------
desc <- puf |>
  filter(state %in% hc_states, year %in% c(2025, 2026)) |>
  select(state, year, f300_400, f400_500, gt500) |>
  pivot_wider(names_from = year, values_from = c(f300_400, f400_500, gt500)) |>
  left_join(ceil_tbl |> select(state, ceiling_fpl_2026), by = "state") |>
  mutate(group = cut(ceiling_fpl_2026, c(0, 450, 550, Inf), labels = c("<450", "450-550", ">550")),
         chg_300_400 = 100 * (f300_400_2026 / f300_400_2025 - 1),
         chg_400_500 = 100 * (f400_500_2026 / f400_500_2025 - 1),
         chg_gt500   = 100 * (gt500_2026 / gt500_2025 - 1)) |>
  group_by(group) |>
  summarise(n_states = n(), across(starts_with("chg_"), mean))
print(desc)
write_csv(desc, file.path(OUT_DIR, "05_descriptive_by_exposure_group.csv"))

message("Done. Output in: ", normalizePath(OUT_DIR))
