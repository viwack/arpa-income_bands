###############################################################################
# Descriptive comparison: >400% FPL group vs. <=400% FPL group, with 95% CIs
# Purely descriptive. No regression, no DiD, no causal claims.
#
# What "characteristics of a group" means here
#   The county PUFs do NOT cross-tabulate income band with age, metal level,
#   premium, etc. So each group's characteristics are BAND-COUNT-WEIGHTED
#   COUNTY MEANS: for a variable x (e.g., % bronze in the county), the group
#   mean is  sum_c( band_count_c * x_c ) / sum_c( band_count_c ).
#   Read it as "the typical county where this group's members live," not
#   "the traits of the group's members."
#
# Confidence intervals
#   95% percentile CIs from a state-cluster bootstrap (resample whole states),
#   which respects the fact that counties within a state are not independent.
#   With only ~30 states and a few very large ones, treat the CIs as rough.
#
# Optional: supply a county benchmark-premium file (BENCH_PATH) to add the
#   "400%+ AND benchmark > 8.5% of income" exposure ceiling as a descriptor.
###############################################################################

library(readxl)
library(readr)
library(dplyr)
library(tidyr)
library(purrr)
library(stringr)

options(dplyr.summarise.inform = FALSE)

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
PATHS <- c(
  `2024` = find_file("^2024[ _]OEP[ _]County-Level[ _]Public[ _]Use[ _]File\\.xlsx$"),
  `2025` = find_file("^2025[ _]OEP[ _]County-Level[ _]Public[ _]Use[ _]File\\.xlsx$"),
  `2026` = find_file("^2026[ _]OEP[ _]County-Level[ _]Public[ _]Use[ _]File\\.xlsx$")
)
OUT_DIR <- "descriptive_output"
N_BOOT  <- 2000
set.seed(5)

# Optional county benchmark file with columns: fips, slcsp_2026
# (monthly second-lowest-cost silver premium for BENCH_REF_AGE, 2026 plan year)
BENCH_PATH    <- NULL
BENCH_REF_AGE <- 40
FPL_2026  <- c(default = 15650, AK = 19550, HI = 17990)   # verify AK/HI against HHS
AGE_CURVE <- c(`21` = 1.000, `27` = 1.048, `30` = 1.135, `40` = 1.278,
               `50` = 1.786, `60` = 2.714, `64` = 3.000)  # verify against CMS

dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

# ----------------------------------------------------------------------------
# 1. Load and harmonize (same loader as the other scripts)
# ----------------------------------------------------------------------------
to_num <- function(x) parse_number(as.character(x), na = c("", "NA", "*", "+"))
find_sheet <- function(path, n) {
  sh <- excel_sheets(path); hit <- sh[str_detect(sh, paste0("^\\(", n, "\\)"))]
  if (length(hit) == 0) stop("No sheet starting with '(", n, ")' in ", path)
  hit[1]
}
read_sheet <- function(path, n, new_names) {
  x <- read_excel(path, sheet = find_sheet(path, n), col_types = "text")
  x <- x[, seq_along(new_names)]; names(x) <- new_names
  x |> filter(state != "Total", !is.na(fips), str_detect(fips, "^[0-9]{5}$"))
}
load_year <- function(path, yr) {
  s1 <- read_sheet(path, 1, c("state", "fips", "county", "cnsmr", "new_cnsmr",
                              "tot_renrl", "actv_renrl", "auto_renrl"))
  s4 <- read_sheet(path, 4, c("state", "fips", "county", "cnsmr", "avg_prm",
                              "avg_prm_aftr_aptc", "prm_le10", "aptc_or_csr",
                              "csr_cnsmr", "csr73", "csr87", "csr94", "csr_aian",
                              "aptc_cnsmr", "avg_aptc", "avg_prm_aftr_aptc_aptc"))
  s5 <- read_sheet(path, 5, c("state", "fips", "county", "cnsmr", "age_0_17",
                              "age_18_25", "age_26_34", "age_35_44", "age_45_54",
                              "age_55_64", "age_ge65", "male", "female"))
  s6 <- read_sheet(path, 6, c("state", "fips", "county", "cnsmr", "catastrophic",
                              "bronze", "silver", "gold", "platinum"))
  s7 <- read_sheet(path, 7, c("state", "fips", "county", "cnsmr", "fpl_lt100",
                              "fpl_100_138", "fpl_100_150", "fpl_150_200",
                              "fpl_200_250", "fpl_250_300", "fpl_300_400",
                              "fpl_gt400", "fpl_othr"))
  s1 |>
    select(state, fips, cnsmr, new_cnsmr, auto_renrl) |>
    left_join(s4 |> select(fips, avg_prm, avg_prm_aftr_aptc, aptc_cnsmr), by = "fips") |>
    left_join(s5 |> select(fips, age_0_17, age_55_64), by = "fips") |>
    left_join(s6 |> select(fips, bronze, gold), by = "fips") |>
    left_join(s7 |> select(fips, fpl_gt400, fpl_othr), by = "fips") |>
    mutate(across(-c(state, fips), to_num), year = as.numeric(yr))
}
dat <- imap_dfr(PATHS, ~ load_year(.x, .y))

# Balanced panel: counties present in EVERY year listed in PATHS (so listing only
# 2024 and 2025 gives a 2024-2025 panel); drop counties with a suppressed >400% count
keep <- dat |> count(fips) |> filter(n == length(PATHS)) |> pull(fips)
dat <- dat |>
  filter(fips %in% keep, cnsmr > 0, !is.na(fpl_gt400)) |>
  mutate(
    gt400 = fpl_gt400,
    # <=400% group = everyone not above 400% and not "other/unknown FPL"
    le400 = pmax(cnsmr - fpl_gt400 - coalesce(fpl_othr, 0), 0),
    pct_auto = 100 * auto_renrl / cnsmr, pct_new = 100 * new_cnsmr / cnsmr,
    pct_age55_64 = 100 * age_55_64 / cnsmr, pct_age0_17 = 100 * age_0_17 / cnsmr,
    pct_bronze = 100 * bronze / cnsmr, pct_gold = 100 * gold / cnsmr,
    pct_aptc = 100 * aptc_cnsmr / cnsmr,
    net_prm = avg_prm_aftr_aptc
  )

# Optional: exposure ceiling = 12 * SLCSP / (0.085 * FPL$) as % of FPL
if (!is.null(BENCH_PATH)) {
  age_factor <- unname(AGE_CURVE[as.character(BENCH_REF_AGE)] / AGE_CURVE["40"])
  bench <- read_csv(BENCH_PATH, col_types = cols(.default = col_character())) |>
    transmute(fips = str_pad(fips, 5, pad = "0"), slcsp = to_num(slcsp_2026))
  dat <- dat |>
    left_join(bench, by = "fips") |>
    mutate(fpl_guide = ifelse(state %in% c("AK", "HI"), FPL_2026[state], FPL_2026["default"]),
           ceiling_fpl = 100 * 12 * slcsp / (0.085 * fpl_guide),   # age-40 household
           ceil_lt500 = 100 * (ceiling_fpl < 500),
           ceil_500_600 = 100 * (ceiling_fpl >= 500 & ceiling_fpl < 600),
           ceil_ge600 = 100 * (ceiling_fpl >= 600))
}

VARS <- c(
  avg_prm      = "Avg gross premium ($/mo)",
  net_prm      = "Avg premium after APTC ($/mo) [mechanical]",
  pct_aptc     = "Receives APTC (%) [mechanical]",
  pct_auto     = "Auto-renewed (% of consumers)",
  pct_new      = "New consumers (%)",
  pct_age55_64 = "Age 55-64 (%)",
  pct_age0_17  = "Age 0-17 (%)",
  pct_bronze   = "Bronze plan (%)",
  pct_gold     = "Gold plan (%)"
)
if (!is.null(BENCH_PATH)) {
  VARS <- c(VARS,
    ceiling_fpl  = "Exposure ceiling, % FPL (benchmark = 8.5% of income)",
    ceil_lt500   = "In counties with ceiling < 500% FPL (%)",
    ceil_500_600 = "In counties with ceiling 500-600% FPL (%)",
    ceil_ge600   = "In counties with ceiling >= 600% FPL (%)")
}

# ----------------------------------------------------------------------------
# 2. Bootstrap machinery
#    For each state, store the numerator and denominator of the weighted mean;
#    a bootstrap replicate = resample states, re-sum, divide.
# ----------------------------------------------------------------------------
state_parts <- function(d, var, band, states) {
  ok <- !is.na(d[[var]]) & !is.na(d[[band]])
  d[ok, ] |>
    group_by(state) |>
    summarise(num = sum(.data[[band]] * .data[[var]]), den = sum(.data[[band]])) |>
    right_join(tibble(state = states), by = "state") |>
    mutate(num = coalesce(num, 0), den = coalesce(den, 0))
}

boot_idx <- function(n_states) {
  matrix(sample.int(n_states, n_states * N_BOOT, replace = TRUE), nrow = N_BOOT)
}
rep_ratio <- function(p, idx) {
  rowSums(matrix(p$num[idx], nrow = nrow(idx))) / rowSums(matrix(p$den[idx], nrow = nrow(idx)))
}
pct_ci <- function(x) quantile(x, c(0.025, 0.975), na.rm = TRUE, names = FALSE)

compare_one <- function(d, var, idx, states) {
  a <- state_parts(d, var, "gt400", states)
  b <- state_parts(d, var, "le400", states)
  est_a <- sum(a$num) / sum(a$den); est_b <- sum(b$num) / sum(b$den)
  ra <- rep_ratio(a, idx); rb <- rep_ratio(b, idx)
  ca <- pct_ci(ra); cb <- pct_ci(rb); cd <- pct_ci(ra - rb)
  tibble(gt400 = est_a, gt400_lo = ca[1], gt400_hi = ca[2],
         le400 = est_b, le400_lo = cb[1], le400_hi = cb[2],
         diff = est_a - est_b, diff_lo = cd[1], diff_hi = cd[2])
}

describe_year <- function(d) {
  states <- sort(unique(d$state)); idx <- boot_idx(length(states))

  # Band sizes: share of all plan selections that are in each group
  share_row <- function(band, label) {
    p <- d |> group_by(state) |>
      summarise(num = sum(.data[[band]]), den = sum(cnsmr)) |>
      right_join(tibble(state = states), by = "state") |>
      mutate(num = coalesce(num, 0), den = coalesce(den, 0))
    est <- 100 * sum(p$num) / sum(p$den); ci <- 100 * pct_ci(rep_ratio(p, idx))
    tibble(measure = label, gt400 = if (band == "gt400") est else NA_real_,
           gt400_lo = if (band == "gt400") ci[1] else NA_real_,
           gt400_hi = if (band == "gt400") ci[2] else NA_real_,
           le400 = if (band == "le400") est else NA_real_,
           le400_lo = if (band == "le400") ci[1] else NA_real_,
           le400_hi = if (band == "le400") ci[2] else NA_real_)
  }
  sizes <- bind_rows(share_row("gt400", "Group size: >400% FPL (% of all selections)"),
                     share_row("le400", "Group size: <=400% FPL (% of all selections)"))

  chars <- imap_dfr(VARS, function(lab, v) {
    compare_one(d, v, idx, states) |> mutate(measure = lab)
  })

  bind_rows(sizes, chars) |>
    mutate(n_counties = nrow(d), n_states = length(states),
           consumers_gt400 = sum(d$gt400), consumers_le400 = sum(d$le400))
}

# ----------------------------------------------------------------------------
# 3. Run for each year, print, and save
# ----------------------------------------------------------------------------
results <- dat |> group_split(year) |>
  map_dfr(~ describe_year(.x) |> mutate(year = .x$year[1]))

fmt <- function(est, lo, hi, d = 1) ifelse(is.na(est), "",
  sprintf(paste0("%.", d, "f [%.", d, "f, %.", d, "f]"), est, lo, hi))
fmt_diff <- function(est, lo, hi) ifelse(is.na(est), "",
  sprintf("%+.1f [%+.1f, %+.1f]", est, lo, hi))

pretty <- results |>
  transmute(year, measure,
            `>400% FPL [95% CI]`  = fmt(gt400, gt400_lo, gt400_hi),
            `<=400% FPL [95% CI]` = fmt(le400, le400_lo, le400_hi),
            `Difference [95% CI]` = fmt_diff(diff, diff_lo, diff_hi),
            n_counties, n_states)

for (y in sort(unique(pretty$year))) {
  cat("\n=====", y, "=====\n")
  print(pretty |> filter(year == y) |> select(-year, -n_counties, -n_states), n = Inf)
}
write_csv(results, file.path(OUT_DIR, "band_descriptives_numeric.csv"))
write_csv(pretty,  file.path(OUT_DIR, "band_descriptives_formatted.csv"))

# Optional: RTF table for one year (requires the gt package)
if (requireNamespace("gt", quietly = TRUE)) {
  library(gt)
  tab <- pretty |> filter(year == max(year)) |> select(-year, -n_counties, -n_states) |>
    gt() |>
    tab_header(title = paste0("Characteristics of the >400% FPL and <=400% FPL groups, ", max(pretty$year)),
               subtitle = "Band-count-weighted county means; 95% state-cluster bootstrap CIs") |>
    tab_source_note("Ecological: county averages weighted by each group's plan selections, not traits of individuals. [mechanical] rows are tied to subsidy eligibility.")
  gtsave(tab, file.path(OUT_DIR, "band_descriptives_latest_year.rtf"))
}

message("Done. Output in: ", normalizePath(OUT_DIR))
