###############################################################################
# State x income band x year exposure-dose model, v2
#
# Question: did plan selections in the bands above 400% FPL move more in states
# where more of that band was eligible for a credit only because of the ARPA
# cap (benchmark premium above 8.5% of income)?
#
# Changes from v1
#   - Poisson fixed effects (fixest::fepois) as the main estimator; OLS on logs
#     kept as a robustness check (and for the optional wild-cluster bootstrap)
#   - ONSET module: the mirror-image test for ARPA onset (2020 -> 2022),
#     run only if you supply 2020-2022 state-level PUFs
#   - Optional take-up outcome if you supply state x band population counts
#   - Permutation inference and leave-one-state-out retained
#
# Data
#   - CMS OEP State-Level PUFs, FPL sheet (income bands)
#   - KFF average benchmark premiums by state (40-year-old, second-lowest-cost
#     silver, weighted by county plan selections), 2022-2026 CSVs
#
# Exposure
#   ceiling (% FPL) = 100 * 12 * benchmark * age_factor / (0.085 * FPL dollars)
#   dose, 400-500% band = clip((ceiling - 400) / 100, 0, 1)  # fraction of band exposed
#   dose, >500% band    = clip((ceiling - 500) / 100, 0, 1)  # exposed share of 500-600% slice
#   dose, 300-400% band = 0   (comparison band)
#
# Model (Poisson, log link)
#   E[count_{s,b,t}] = exp( a_{s,b} + g_{b,t} + d_{s,t} + theta * post_t * dose_{s,b} )
#   theta < 0 at EXPIRY (more exposed bands fall more); theta > 0 at ONSET.
#   The pre-period interaction (pre_t * dose) is a pre-trend check.
#   exp(theta) - 1 = proportional change in a fully exposed band relative to an
#   unexposed band, net of the 300-400% comparison band.
#
# Inference: state-clustered SEs with t critical values (G - 1 df), permutation
# p-values (reassigning ceilings across states), leave-one-state-out, and an
# optional wild-cluster bootstrap on the OLS-on-logs version.
#
# Caveats
#  - Ceiling is for ONE reference household (single adult, default age 40).
#    Older reference ages push every state's ceiling above the bands and remove
#    variation in dose: only ages ~27-40 are informative.
#  - Several exchange states report income poorly in 2026 (see SBE_USABLE).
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

# OPTIONAL, for the onset test: state-level PUFs for 2020, 2021, 2022
# e.g. c(`2020` = find_file("^2020[ _]OEP[ _]State-Level.*\\.xlsx$"), `2021` = ..., `2022` = ...)
PUF_PATHS_ONSET <- c()

# OPTIONAL take-up denominators: CSV with columns state, year, band, pop
# where band is one of "300-400", "400-500", ">500". Leave NULL to skip.
DENOM_PATH <- NULL

BENCH_PATHS <- setNames(
  map_chr(2022:2026, ~ find_file(sprintf("^%d[ _]benchmark[ _]premiums\\.csv$", .x))),
  2022:2026)
OUT_DIR   <- "state_model_output_v2"
EXPOSURE_AGE_FACTOR <- 1.0   # 1 = age-40 benchmark; age 27 ~ 1.048/1.278 (verify age curve)
N_PERM    <- 2000
set.seed(3)
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

# Usable exchanges (income band reported sensibly in 2024-2026). NY, MN, CT, CO,
# KY show ~0 above 400% in 2026 with a jump in "unknown FPL"; DC and RI are suppressed.
SBE_USABLE <- c("CA", "ID", "MA", "MD", "ME", "NJ", "NM", "NV", "PA", "VA", "VT", "WA")

# Federal poverty guidelines, single person, by PLAN YEAR (plan year Y uses the
# Y-1 guideline). Please verify against HHS, especially AK and HI.
fpl_tbl <- tribble(
  ~year, ~d,    ~AK,   ~HI,
  2022, 12880, 16090, 14820,   # 2021 guideline
  2023, 13590, 16990, 15630,   # 2022 guideline
  2024, 14580, 18210, 16770,   # 2023 guideline
  2025, 15060, 18810, 17310,   # 2024 guideline
  2026, 15650, 19550, 17990    # 2025 guideline
)
fpl_for <- function(state, plan_year) {
  r <- fpl_tbl[match(plan_year, fpl_tbl$year), ]
  ifelse(state == "AK", r$AK, ifelse(state == "HI", r$HI, r$d))
}

# ----------------------------------------------------------------------------
# 1. Benchmark premiums and exposure ceilings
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
  arrange(state, year) |>
  group_by(state) |>
  mutate(dln_bm = log(bm / lag(bm))) |>
  ungroup() |>
  mutate(ceiling_fpl = 100 * 12 * bm * EXPOSURE_AGE_FACTOR / (0.085 * fpl_for(state, year)))
write_csv(ceil_tbl, file.path(OUT_DIR, "01_state_ceilings.csv"))

# ----------------------------------------------------------------------------
# 2. State-level PUF loaders
# ----------------------------------------------------------------------------
to_num <- function(x) parse_number(as.character(x), na = c("", "NA", "*", "+", "NR"))

find_fpl_sheet <- function(path) {
  sh  <- excel_sheets(path)
  hit <- sh[str_detect(str_trim(sh), regex("FPL", ignore_case = TRUE)) &
              !str_detect(sh, regex("dental|BHP", ignore_case = TRUE))]
  if (length(hit) == 0) stop("No FPL sheet in ", path, ". Sheets: ", paste(sh, collapse = " | "))
  hit[1]
}

# 2024-2026 layout: fixed 14 columns
load_fpl <- function(path, yr) {
  read_excel(path, sheet = find_fpl_sheet(path), col_types = "text") |>
    setNames(c("name", "state", "plat", "tot", "lt100", "f100_138", "f100_150",
               "f150_200", "f200_250", "f250_300", "f300_400", "f400_500", "gt500", "oth")) |>
    filter(state != "Total", plat != "All") |>
    mutate(across(tot:oth, to_num), plat = if_else(plat == "SBM", "SBE", plat),
           year = as.numeric(yr)) |>
    select(state, plat, year, tot, f300_400, f400_500, gt500)
}

# Flexible loader for earlier files: finds columns by header text. Stops with the
# headers it saw if the needed bands are not found.
load_fpl_flex <- function(path, yr) {
  x  <- read_excel(path, sheet = find_fpl_sheet(path), col_types = "text")
  nm <- names(x)
  pick <- function(pat, not = NULL) {
    i <- which(str_detect(nm, regex(pat, ignore_case = TRUE)))
    if (!is.null(not)) i <- i[!str_detect(nm[i], regex(not, ignore_case = TRUE))]
    if (length(i) == 0) NA_integer_ else i[1]
  }
  c300 <- pick("300.*400"); c400 <- pick("400.*500"); c500 <- pick("500", not = "400")
  if (anyNA(c(c300, c400, c500))) {
    stop("Could not find 300-400 / 400-500 / >500 columns in ", path,
         ". Headers: ", paste(nm, collapse = " | "))
  }
  tibble(state = x[[2]], plat = x[[3]], year = as.numeric(yr),
         tot = to_num(x[[4]]), f300_400 = to_num(x[[c300]]),
         f400_500 = to_num(x[[c400]]), gt500 = to_num(x[[c500]])) |>
    filter(state != "Total", plat != "All") |>
    mutate(plat = if_else(plat == "SBM", "SBE", plat))
}

puf <- imap_dfr(PUF_PATHS, ~ load_fpl(.x, .y))
hc_states <- puf |> group_by(state) |> filter(n() == length(PUF_PATHS), all(plat == "HC.gov")) |>
  pull(state) |> unique()
message("HealthCare.gov states in all expiry-window years: ", length(hc_states))

# ----------------------------------------------------------------------------
# 3. Panel builder (generic: works for expiry and onset)
#    years      : vector of years in the window, first = baseline
#    dose_year  : benchmark year used for the ceiling (the year ARPA status changes)
#    post_year, pre_year : post and pre-trend years
# ----------------------------------------------------------------------------
build_panel <- function(puf_df, states, years, dose_year, post_year, pre_year) {
  ceilings <- ceil_tbl |> filter(year == dose_year) |>
    select(state, ceiling = ceiling_fpl, dln_bm)
  puf_df |>
    filter(state %in% states, year %in% years) |>
    select(state, year, f300_400, f400_500, gt500) |>
    pivot_longer(c(f300_400, f400_500, gt500), names_to = "band", values_to = "count") |>
    mutate(band = recode(band, f300_400 = "300-400", f400_500 = "400-500", gt500 = ">500")) |>
    left_join(ceilings, by = "state") |>
    mutate(
      dose = case_when(band == "400-500" ~ pmin(pmax((ceiling - 400) / 100, 0), 1),
                       band == ">500"    ~ pmin(pmax((ceiling - 500) / 100, 0), 1),
                       TRUE ~ 0),
      post_dose = as.numeric(year == post_year) * dose,
      pre_dose  = as.numeric(year == pre_year)  * dose,
      post_rate = as.numeric(year == post_year) * as.numeric(band != "300-400") * dln_bm,
      ln_count  = log(count)
    ) |>
    filter(!is.na(count), !is.na(dose))
}

FE <- "| state^band + band^year + state^year"
fit_pois <- function(d, rhs, offset = NULL) {
  f <- as.formula(paste("count ~", rhs, FE))
  if (is.null(offset)) fepois(f, data = d, cluster = ~state, notes = FALSE)
  else fepois(f, data = d, cluster = ~state, offset = offset, notes = FALSE)
}
fit_ols <- function(d, rhs) feols(as.formula(paste("ln_count ~", rhs, FE)),
                                  data = d, cluster = ~state, notes = FALSE)

# Coefficient table with t-based CI (G - 1 df) and the percent effect exp(b) - 1
tidy_fx <- function(m, label, G) {
  ct <- coeftable(m); crit <- qt(0.975, G - 1)
  tibble(model = label, term = rownames(ct), coef = ct[, 1], se = ct[, 2],
         pct_effect = 100 * (exp(ct[, 1]) - 1),
         pct_lo = 100 * (exp(ct[, 1] - crit * ct[, 2]) - 1),
         pct_hi = 100 * (exp(ct[, 1] + crit * ct[, 2]) - 1),
         p = 2 * pt(abs(ct[, 1] / ct[, 2]), G - 1, lower.tail = FALSE), n_obs = nobs(m))
}

# ----------------------------------------------------------------------------
# 4. EXPIRY: main results (2024 baseline, 2025 pre-trend, 2026 post)
# ----------------------------------------------------------------------------
samples <- list(`HealthCare.gov states`        = hc_states,
                `HC.gov + usable exchanges`    = c(hc_states, SBE_USABLE),
                `Usable exchanges only`        = SBE_USABLE)

expiry <- imap_dfr(samples, function(sts, nm) {
  d <- build_panel(puf, sts, 2024:2026, dose_year = 2026, post_year = 2026, pre_year = 2025)
  G <- n_distinct(d$state)
  bind_rows(
    tidy_fx(fit_pois(d, "post_dose"),                 "Poisson: post x dose", G),
    tidy_fx(fit_pois(d, "post_dose + pre_dose"),      "Poisson: + pre-trend (2025 x dose)", G),
    tidy_fx(fit_pois(d, "post_dose + post_rate"),     "Poisson: + rate-increase control", G),
    tidy_fx(fit_ols(d,  "post_dose"),                 "OLS on logs: post x dose (robustness)", G)
  ) |> mutate(sample = nm, n_states = G)
})
print(expiry |> filter(str_detect(term, "dose|rate")) |>
        select(sample, model, term, pct_effect, pct_lo, pct_hi, p), n = Inf)
write_csv(expiry, file.path(OUT_DIR, "02_expiry_results.csv"))

# ----------------------------------------------------------------------------
# 5. EXPIRY inference: permutation, leave-one-out, optional wild-cluster bootstrap
# ----------------------------------------------------------------------------
d_hc <- build_panel(puf, hc_states, 2024:2026, 2026, 2026, 2025)
theta_obs <- unname(coef(fit_pois(d_hc, "post_dose"))["post_dose"])
cs <- ceil_tbl |> filter(year == 2026, state %in% hc_states) |> select(state, ceiling_fpl)

theta_perm <- function() {
  perm <- cs |> mutate(ceiling_p = sample(ceiling_fpl))
  d <- d_hc |> select(-dose, -post_dose) |>
    left_join(perm |> select(state, ceiling_p), by = "state") |>
    mutate(dose = case_when(band == "400-500" ~ pmin(pmax((ceiling_p - 400) / 100, 0), 1),
                            band == ">500"    ~ pmin(pmax((ceiling_p - 500) / 100, 0), 1),
                            TRUE ~ 0),
           post_dose = as.numeric(year == 2026) * dose)
  unname(coef(fit_pois(d, "post_dose"))["post_dose"])
}
perm_draws <- map_dbl(seq_len(N_PERM), ~ theta_perm())
ri <- tibble(theta_obs = theta_obs, pct_effect = 100 * (exp(theta_obs) - 1),
             p_two_sided = mean(abs(perm_draws) >= abs(theta_obs)),
             placebo_sd = sd(perm_draws), n_perm = N_PERM)
print(ri); write_csv(ri, file.path(OUT_DIR, "03_expiry_permutation.csv"))

loo <- map_dfr(hc_states, function(s)
  tibble(dropped = s, theta = unname(coef(fit_pois(d_hc |> filter(state != s), "post_dose"))["post_dose"])))
print(range(loo$theta)); write_csv(loo, file.path(OUT_DIR, "04_expiry_leave_one_out.csv"))

if (requireNamespace("fwildclusterboot", quietly = TRUE)) {
  m_ols <- fit_ols(d_hc, "post_dose")
  bt <- tryCatch(fwildclusterboot::boottest(m_ols, param = "post_dose", clustid = "state", B = 9999),
                 error = function(e) { message("boottest failed: ", e$message); NULL })
  if (!is.null(bt)) { print(summary(bt)); capture.output(summary(bt), file = file.path(OUT_DIR, "05_wild_bootstrap.txt")) }
} else message("Install 'fwildclusterboot' for the wild-cluster bootstrap p-value (OLS version).")

# ----------------------------------------------------------------------------
# 6. Sensitivity: 2025 ceiling instead of 2026; reference age
# ----------------------------------------------------------------------------
d_alt <- build_panel(puf, hc_states, 2024:2026, dose_year = 2025, post_year = 2026, pre_year = 2025)
sens <- bind_rows(tidy_fx(fit_pois(d_alt, "post_dose"), "Ceiling from 2025 benchmark", length(hc_states)))
print(sens |> filter(term == "post_dose") |> select(model, pct_effect, pct_lo, pct_hi, p))
write_csv(sens, file.path(OUT_DIR, "06_expiry_sensitivity.csv"))

# ----------------------------------------------------------------------------
# 7. ONSET (optional): 2020 baseline, 2021 pre-trend, 2022 post
#    Uses the 2022 benchmark for the ceiling. Expect theta > 0.
#    The 2021 open enrollment preceded ARPA (April 2021), apart from a later
#    special enrollment period; confirm what your 2021 file covers.
# ----------------------------------------------------------------------------
if (length(PUF_PATHS_ONSET) == 3) {
  puf_on <- imap_dfr(PUF_PATHS_ONSET, ~ load_fpl_flex(.x, .y))
  hc_on <- puf_on |> group_by(state) |> filter(n() == 3, all(plat == "HC.gov")) |>
    pull(state) |> unique()
  d_on <- build_panel(puf_on, hc_on, 2020:2022, dose_year = 2022, post_year = 2022, pre_year = 2021)
  G_on <- n_distinct(d_on$state)
  onset <- bind_rows(
    tidy_fx(fit_pois(d_on, "post_dose"),            "Onset Poisson: post x dose", G_on),
    tidy_fx(fit_pois(d_on, "post_dose + pre_dose"), "Onset Poisson: + pre-trend (2021 x dose)", G_on)
  )
  print(onset |> filter(str_detect(term, "dose")) |>
          select(model, term, pct_effect, pct_lo, pct_hi, p))
  write_csv(onset, file.path(OUT_DIR, "07_onset_results.csv"))

  # Symmetry: is the expiry effect the mirror image of the onset effect?
  th_on <- unname(coef(fit_pois(d_on, "post_dose"))["post_dose"])
  cat("\nOnset theta:", round(th_on, 3), " Expiry theta:", round(theta_obs, 3),
      " Sum (0 = perfect mirror):", round(th_on + theta_obs, 3), "\n")
} else message("Onset module skipped: set PUF_PATHS_ONSET to three state-level PUF files (2020-2022).")

# ----------------------------------------------------------------------------
# 8. TAKE-UP outcome (optional): band selections relative to the population in
#    that state and income band (e.g., ACS counts of non-elderly people in the
#    band who are Marketplace-eligible or uninsured). Offset = log(pop).
# ----------------------------------------------------------------------------
if (!is.null(DENOM_PATH)) {
  denom <- read_csv(DENOM_PATH, show_col_types = FALSE) |>
    mutate(year = as.numeric(year), band = as.character(band))
  d_tu <- d_hc |> left_join(denom, by = c("state", "year", "band")) |>
    filter(!is.na(pop), pop > 0)
  m_tu <- fit_pois(d_tu, "post_dose", offset = ~ log(pop))
  tu <- tidy_fx(m_tu, "Take-up (count / population) Poisson", n_distinct(d_tu$state))
  print(tu |> filter(term == "post_dose")); write_csv(tu, file.path(OUT_DIR, "08_takeup.csv"))
} else message("Take-up module skipped: set DENOM_PATH (state, year, band, pop).")

# ----------------------------------------------------------------------------
# 9. Descriptive: change in each band by exposure group (HealthCare.gov states)
# ----------------------------------------------------------------------------
desc <- puf |>
  filter(state %in% hc_states, year %in% c(2025, 2026)) |>
  select(state, year, f300_400, f400_500, gt500) |>
  pivot_wider(names_from = year, values_from = c(f300_400, f400_500, gt500)) |>
  left_join(ceil_tbl |> filter(year == 2026) |> select(state, ceiling_fpl), by = "state") |>
  mutate(group = cut(ceiling_fpl, c(0, 450, 550, Inf), labels = c("<450", "450-550", ">550")),
         chg_300_400 = 100 * (f300_400_2026 / f300_400_2025 - 1),
         chg_400_500 = 100 * (f400_500_2026 / f400_500_2025 - 1),
         chg_gt500   = 100 * (gt500_2026 / gt500_2025 - 1)) |>
  group_by(group) |>
  summarise(n_states = n(), across(starts_with("chg_"), mean))
print(desc); write_csv(desc, file.path(OUT_DIR, "09_descriptive_by_exposure_group.csv"))

message("Done. Output in: ", normalizePath(OUT_DIR))
