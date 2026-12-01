###############################################################################
# Descriptive comparison of ACA Marketplace county-level Open Enrollment PUFs
# 2024 and 2025  vs.  2026
#
# Inputs (edit the paths below):
#   2024 OEP County-Level Public Use File.xlsx
#   2025 OEP County-Level Public Use File.xlsx
#   2026 OEP County-Level Public Use File.xlsx
#   (all three are multi-sheet workbooks with the same sheet layout)
#
# Outputs (written to OUT_DIR):
#   01_coverage.csv            counties / states per year
#   02_suppression.csv         share of counties with a suppressed (*, +) cell
#   03_national_summary.csv    long table of national descriptive stats by year
#   04_national_summary_wide.csv  same, wide, with 2026-vs-2024 and 2026-vs-2025 changes
#   05_county_distributions.csv   median / IQR of county-level shares by year
#   06_state_fpl_shares.csv    share of consumers >400% FPL by state and year
#   07_county_changes.csv      county-level change 2025 -> 2026 (balanced panel)
#   fig_fpl_distribution.png, fig_over400_by_state.png
#
# NOTE ON SUPPRESSION: CMS masks small cells with "*" or "+". These are treated
# as NA. Shares are computed using only counties where the numerator is
# reported (denominator = consumers in those same counties), so suppression
# does not mechanically deflate subgroup shares. Counts (sums) will still
# understate true totals for heavily suppressed categories.
###############################################################################

library(readr)
library(readxl)
library(dplyr)
library(tidyr)
library(purrr)
library(stringr)
library(ggplot2)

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
OUT_DIR   <- "oep_output"

# TRUE  = restrict every year to counties present in all three years
#         (drops states that changed platform, e.g., GA and IL). Recommended
#         for any 2026-vs-earlier comparison.
# FALSE = use every county available in each year.
BALANCED <- TRUE

dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

# ----------------------------------------------------------------------------
# 1. Helpers
# ----------------------------------------------------------------------------
# Convert "3,216", "$741", "*", "+" to numeric (suppressed -> NA)
to_num <- function(x) {
  parse_number(as.character(x), na = c("", "NA", "*", "+"))
}

# Shared canonical variable names used for all three years
count_vars <- c(
  "cnsmr", "new_cnsmr", "tot_renrl", "actv_renrl", "auto_renrl",
  "prm_le10", "csr_cnsmr", "aptc_cnsmr",
  "age_0_17", "age_18_25", "age_26_34", "age_35_44", "age_45_54",
  "age_55_64", "age_ge65", "male", "female",
  "catastrophic", "bronze", "silver", "gold", "platinum",
  "fpl_lt100", "fpl_100_150", "fpl_150_200", "fpl_200_250",
  "fpl_250_300", "fpl_300_400", "fpl_gt400", "fpl_othr"
)
mean_vars <- c("avg_prm", "avg_prm_aftr_aptc", "avg_aptc")

# ----------------------------------------------------------------------------
# 2. Load all years from the multi-sheet XLSX workbooks (one loader for all)
#    Columns are renamed by POSITION because the workbooks use long
#    descriptive headers. Sheets are found by their "(n)" prefix, so small
#    changes to the sheet titles are tolerated. If a workbook's column layout
#    differs from the one below, the checks at the end of this section
#    will warn you.
# ----------------------------------------------------------------------------
find_sheet <- function(path, n) {
  sh <- excel_sheets(path)
  hit <- sh[str_detect(sh, paste0("^\\(", n, "\\)"))]
  if (length(hit) == 0) stop("No sheet starting with '(", n, ")' in ", path)
  hit[1]
}

read_sheet <- function(path, n, new_names) {
  x <- read_excel(path, sheet = find_sheet(path, n), col_types = "text")
  if (ncol(x) < length(new_names)) {
    stop("Sheet (", n, ") in ", path, " has ", ncol(x), " columns; expected at least ",
         length(new_names))
  }
  x <- x[, seq_along(new_names)]
  names(x) <- new_names
  x |>
    filter(state != "Total", !is.na(fips), str_detect(fips, "^[0-9]{5}$"))
}

load_xlsx_year <- function(path, yr) {
  s1 <- read_sheet(path, 1,
    c("state", "fips", "county", "cnsmr", "new_cnsmr", "tot_renrl",
      "actv_renrl", "auto_renrl"))
  s4 <- read_sheet(path, 4,
    c("state", "fips", "county", "cnsmr", "avg_prm", "avg_prm_aftr_aptc",
      "prm_le10", "aptc_or_csr", "csr_cnsmr", "csr73", "csr87", "csr94",
      "csr_aian", "aptc_cnsmr", "avg_aptc", "avg_prm_aftr_aptc_aptc"))
  s5 <- read_sheet(path, 5,
    c("state", "fips", "county", "cnsmr", "age_0_17", "age_18_25",
      "age_26_34", "age_35_44", "age_45_54", "age_55_64", "age_ge65",
      "male", "female"))
  s6 <- read_sheet(path, 6,
    c("state", "fips", "county", "cnsmr", "catastrophic", "bronze",
      "silver", "gold", "platinum"))
  s7 <- read_sheet(path, 7,
    c("state", "fips", "county", "cnsmr", "fpl_lt100", "fpl_100_138",
      "fpl_100_150", "fpl_150_200", "fpl_200_250", "fpl_250_300",
      "fpl_300_400", "fpl_gt400", "fpl_othr"))

  s1 |>
    select(state, fips, cnsmr, new_cnsmr, tot_renrl, actv_renrl, auto_renrl) |>
    left_join(s4 |> select(fips, avg_prm, avg_prm_aftr_aptc, prm_le10,
                           csr_cnsmr, aptc_cnsmr, avg_aptc), by = "fips") |>
    left_join(s5 |> select(fips, starts_with("age_"), male, female), by = "fips") |>
    left_join(s6 |> select(fips, catastrophic, bronze, silver, gold, platinum),
              by = "fips") |>
    left_join(s7 |> select(fips, fpl_lt100, fpl_100_150, fpl_150_200,
                           fpl_200_250, fpl_250_300, fpl_300_400, fpl_gt400,
                           fpl_othr), by = "fips") |>
    mutate(across(-c(state, fips), to_num), year = as.numeric(yr)) |>
    select(year, state, fips, everything())
}

year_data <- imap(PATHS, ~ load_xlsx_year(.x, .y))
d2024 <- year_data[["2024"]]
d2025 <- year_data[["2025"]]
d2026 <- year_data[["2026"]]

# 2a. Layout checks: catch a shifted column layout before it silently
#     produces wrong numbers.
for (yr in names(PATHS)) {
  hdr <- names(read_excel(PATHS[[yr]], sheet = find_sheet(PATHS[[yr]], 7),
                          n_max = 0))
  if (!str_detect(hdr[12], "400")) {
    warning(yr, ": column 12 of the FPL sheet is '", hdr[12],
            "', expected the >400% FPL column. Check positional names.")
  }
  d <- year_data[[yr]]
  band_sum <- d$fpl_lt100 + d$fpl_100_150 + d$fpl_150_200 + d$fpl_200_250 +
              d$fpl_250_300 + d$fpl_300_400 + d$fpl_gt400 + d$fpl_othr
  full <- !is.na(band_sum) & !is.na(d$cnsmr)
  mismatch <- mean(abs(band_sum[full] - d$cnsmr[full]) > 2)
  message(yr, ": ", nrow(d), " counties; FPL bands sum to consumers in ",
          round(100 * (1 - mismatch), 1), "% of unsuppressed counties")
  if (mismatch > 0.05) {
    warning(yr, ": FPL bands do not sum to total consumers in >5% of counties. ",
            "Check that the FPL sheet layout matches the positional names.")
  }
}

# ----------------------------------------------------------------------------
# 4. Combine; optionally restrict to a balanced panel of counties
# ----------------------------------------------------------------------------
all_years <- bind_rows(d2024, d2025, d2026)

if (BALANCED) {
  keep <- all_years |>
    count(fips) |>
    filter(n == 3) |>
    pull(fips)
  dat <- all_years |> filter(fips %in% keep)
} else {
  dat <- all_years
}

# 4a. Coverage table
coverage <- all_years |>
  group_by(year) |>
  summarise(counties_all = n_distinct(fips),
            states_all   = n_distinct(state), .groups = "drop") |>
  left_join(dat |> group_by(year) |>
              summarise(counties_analyzed = n_distinct(fips),
                        states_analyzed   = n_distinct(state),
                        .groups = "drop"), by = "year")
print(coverage)
write_csv(coverage, file.path(OUT_DIR, "01_coverage.csv"))

# Which states are in some years but not others?
state_presence <- all_years |>
  distinct(year, state) |>
  mutate(present = 1) |>
  pivot_wider(names_from = year, values_from = present, values_fill = 0) |>
  filter(!(`2024` == 1 & `2025` == 1 & `2026` == 1))
if (nrow(state_presence) > 0) {
  message("States not present in all three years:")
  print(state_presence)
}

# 4b. Suppression table (share of counties with a masked cell)
suppression <- dat |>
  group_by(year) |>
  summarise(across(all_of(c(count_vars, mean_vars)),
                   ~ mean(is.na(.x)), .names = "{.col}"),
            .groups = "drop") |>
  pivot_longer(-year, names_to = "variable", values_to = "share_na") |>
  pivot_wider(names_from = year, values_from = share_na)
write_csv(suppression, file.path(OUT_DIR, "02_suppression.csv"))

# ----------------------------------------------------------------------------
# 5. National descriptive statistics by year
# ----------------------------------------------------------------------------
# Share of consumers in category x, using only counties where x is reported
share_of_cnsmr <- function(df, num) {
  ok <- !is.na(df[[num]]) & !is.na(df$cnsmr)
  sum(df[[num]][ok]) / sum(df$cnsmr[ok])
}
# Weighted mean ignoring NA in either value or weight
wmean <- function(x, w) {
  ok <- !is.na(x) & !is.na(w)
  sum(x[ok] * w[ok]) / sum(w[ok])
}

summarise_year <- function(df) {
  share_vars <- c(
    "new_cnsmr", "tot_renrl", "actv_renrl", "auto_renrl",
    "aptc_cnsmr", "csr_cnsmr", "prm_le10",
    "age_0_17", "age_18_25", "age_26_34", "age_35_44", "age_45_54",
    "age_55_64", "age_ge65", "male", "female",
    "catastrophic", "bronze", "silver", "gold", "platinum",
    "fpl_lt100", "fpl_100_150", "fpl_150_200", "fpl_200_250",
    "fpl_250_300", "fpl_300_400", "fpl_gt400", "fpl_othr"
  )
  shares <- map_dbl(share_vars, ~ share_of_cnsmr(df, .x)) * 100
  names(shares) <- paste0("pct_", share_vars)

  # Share of ALL renrollees who were auto-renewed (re-enrollees as denominator)
  ok <- !is.na(df$auto_renrl) & !is.na(df$tot_renrl)
  pct_auto_of_renrl <- 100 * sum(df$auto_renrl[ok]) / sum(df$tot_renrl[ok])

  c(
    n_counties           = nrow(df),
    total_consumers      = sum(df$cnsmr, na.rm = TRUE),
    avg_premium          = wmean(df$avg_prm, df$cnsmr),
    avg_premium_after_aptc = wmean(df$avg_prm_aftr_aptc, df$cnsmr),
    avg_aptc_among_recipients = wmean(df$avg_aptc, df$aptc_cnsmr),
    pct_auto_of_reenrollees = pct_auto_of_renrl,
    shares
  )
}

nat_long <- dat |>
  group_split(year) |>
  map_dfr(function(g) {
    v <- summarise_year(g)
    tibble(year = g$year[1], variable = names(v), value = unname(v))
  })
write_csv(nat_long, file.path(OUT_DIR, "03_national_summary.csv"))

nat_wide <- nat_long |>
  pivot_wider(names_from = year, values_from = value,
              names_prefix = "y") |>
  mutate(
    # Counts / dollar amounts -> percent change; shares -> percentage-point change
    is_share = str_starts(variable, "pct_"),
    chg_26_vs_25 = if_else(is_share, y2026 - y2025,
                           100 * (y2026 / y2025 - 1)),
    chg_26_vs_24 = if_else(is_share, y2026 - y2024,
                           100 * (y2026 / y2024 - 1)),
    chg_type = if_else(is_share, "percentage points", "percent")
  ) |>
  select(-is_share)
write_csv(nat_wide, file.path(OUT_DIR, "04_national_summary_wide.csv"))
print(nat_wide, n = Inf, width = Inf)

# ----------------------------------------------------------------------------
# 6. County-level distributions (median and IQR of key shares)
# ----------------------------------------------------------------------------
county_shares <- dat |>
  mutate(
    pct_gt400   = 100 * fpl_gt400   / cnsmr,
    pct_300_400 = 100 * fpl_300_400 / cnsmr,
    pct_lt150   = 100 * (fpl_lt100 + fpl_100_150) / cnsmr,
    pct_auto    = 100 * auto_renrl  / cnsmr,
    pct_new     = 100 * new_cnsmr   / cnsmr,
    pct_aptc    = 100 * aptc_cnsmr  / cnsmr,
    pct_bronze  = 100 * bronze      / cnsmr,
    pct_silver  = 100 * silver      / cnsmr
  )

county_dist <- county_shares |>
  group_by(year) |>
  summarise(across(
    c(pct_gt400, pct_300_400, pct_lt150, pct_auto, pct_new, pct_aptc,
      pct_bronze, pct_silver, avg_prm, avg_prm_aftr_aptc),
    list(p25 = ~ quantile(.x, .25, na.rm = TRUE),
         median = ~ median(.x, na.rm = TRUE),
         p75 = ~ quantile(.x, .75, na.rm = TRUE)),
    .names = "{.col}__{.fn}"), .groups = "drop") |>
  pivot_longer(-year, names_to = c("variable", "stat"),
               names_sep = "__", values_to = "value") |>
  pivot_wider(names_from = c(year, stat), values_from = value)
write_csv(county_dist, file.path(OUT_DIR, "05_county_distributions.csv"))

# ----------------------------------------------------------------------------
# 7. State-level share >400% FPL, by year
# ----------------------------------------------------------------------------
state_fpl <- dat |>
  group_by(year, state) |>
  summarise(
    consumers   = sum(cnsmr, na.rm = TRUE),
    pct_gt400   = 100 * sum(fpl_gt400[!is.na(fpl_gt400)]) /
                        sum(cnsmr[!is.na(fpl_gt400)]),
    pct_300_400 = 100 * sum(fpl_300_400[!is.na(fpl_300_400)]) /
                        sum(cnsmr[!is.na(fpl_300_400)]),
    .groups = "drop"
  ) |>
  pivot_wider(names_from = year, values_from = c(consumers, pct_gt400, pct_300_400)) |>
  mutate(
    chg_consumers_pct_25_26 = 100 * (consumers_2026 / consumers_2025 - 1),
    chg_gt400_pp_25_26      = pct_gt400_2026 - pct_gt400_2025
  ) |>
  arrange(chg_gt400_pp_25_26)
write_csv(state_fpl, file.path(OUT_DIR, "06_state_fpl_shares.csv"))

# ----------------------------------------------------------------------------
# 8. County-level change 2025 -> 2026 (requires the balanced panel)
# ----------------------------------------------------------------------------
county_wide <- dat |>
  select(year, state, fips, cnsmr, fpl_gt400, fpl_300_400, auto_renrl) |>
  pivot_wider(names_from = year,
              values_from = c(cnsmr, fpl_gt400, fpl_300_400, auto_renrl)) |>
  mutate(
    pct_chg_cnsmr    = 100 * (cnsmr_2026 / cnsmr_2025 - 1),
    pct_chg_gt400    = 100 * (fpl_gt400_2026 / fpl_gt400_2025 - 1),
    pct_chg_300_400  = 100 * (fpl_300_400_2026 / fpl_300_400_2025 - 1),
    share_gt400_2025 = 100 * fpl_gt400_2025 / cnsmr_2025
  )
write_csv(county_wide, file.path(OUT_DIR, "07_county_changes.csv"))

cat("\nCounty-level % change 2025 -> 2026 (unweighted quantiles):\n")
county_wide |>
  summarise(across(c(pct_chg_cnsmr, pct_chg_gt400, pct_chg_300_400),
                   list(p10 = ~ quantile(.x, .1, na.rm = TRUE),
                        median = ~ median(.x, na.rm = TRUE),
                        p90 = ~ quantile(.x, .9, na.rm = TRUE)))) |>
  print(width = Inf)

# ----------------------------------------------------------------------------
# 9. Figures
# ----------------------------------------------------------------------------
fpl_levels <- c("fpl_lt100", "fpl_100_150", "fpl_150_200", "fpl_200_250",
                "fpl_250_300", "fpl_300_400", "fpl_gt400")
fpl_labels <- c("<100%", "100-150%", "150-200%", "200-250%", "250-300%",
                "300-400%", ">400%")

fpl_plot_df <- nat_long |>
  filter(variable %in% paste0("pct_", fpl_levels)) |>
  mutate(band = factor(str_remove(variable, "^pct_"),
                       levels = fpl_levels, labels = fpl_labels),
         year = factor(year))

p1 <- ggplot(fpl_plot_df, aes(band, value, fill = year)) +
  geom_col(position = "dodge") +
  labs(title = "Share of plan selections by income band (% of FPL)",
       subtitle = "County-level PUFs, HealthCare.gov states",
       x = NULL, y = "% of consumers", fill = "Year") +
  theme_minimal(base_size = 12)
ggsave(file.path(OUT_DIR, "fig_fpl_distribution.png"), p1,
       width = 9, height = 5, dpi = 200)

p2 <- state_fpl |>
  mutate(state = reorder(state, chg_gt400_pp_25_26)) |>
  ggplot(aes(state, chg_gt400_pp_25_26)) +
  geom_col() +
  coord_flip() +
  labs(title = "Change in share of consumers above 400% FPL, 2025 to 2026",
       x = NULL, y = "Percentage-point change") +
  theme_minimal(base_size = 12)
ggsave(file.path(OUT_DIR, "fig_over400_by_state.png"), p2,
       width = 7, height = 8, dpi = 200)

message("Done. Output written to: ", normalizePath(OUT_DIR))
