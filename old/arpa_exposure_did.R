###############################################################################
# Who was exposed to the cliff? "400%+ FPL AND benchmark silver > 8.5% of income"
#
# Under ARPA / the enhanced credit, a household above 400% FPL still got a
# credit whenever the benchmark silver premium (SLCSP) exceeded 8.5% of its
# income. For a given county that means exposure is NOT "everyone above 400%":
# it is the income range
#
#       400% FPL  <  income  <  ceiling,   ceiling = 12 * SLCSP / (0.085 * FPL$)
#
# Households above the ceiling got no credit even under ARPA, so they lost
# nothing when ARPA expired. The width of the exposed range varies by county
# because benchmark premiums vary (and by age and household size).
#
# WHAT THE PUFs CAN AND CANNOT DO
#  - The PUFs report income only as a band (>400% FPL). They do NOT show
#    household dollars or benchmark premiums, so the exposed sub-group cannot
#    be observed directly.
#  - What we can do: build a county-level exposure ceiling from benchmark
#    premiums (supplied by you) and use its WIDTH as a dose. Counties with a
#    narrow exposed range have many >400% enrollees who were never exposed,
#    which gives a within-band comparison.
#
# DESIGN (county x income band x year, Poisson fixed effects)
#   count_{c,b,t} = exp( a_{c,b} + g_{b,t} + d_{c,t} + beta_t * 1[b = >400%] * dose_c )
#   - a_{c,b}: county-by-band FE      (baseline mix of bands in each county)
#   - g_{b,t}: band-by-year FE        (national shocks that hit one band)
#   - d_{c,t}: county-by-year FE      (anything that hit the whole county)
#   - beta_2025: pre-trend check (2024 is the baseline year)
#   - beta_2026: effect of ARPA expiration per unit of dose
#   beta_2026 > 0 would mean: >400% enrollment fell MORE (IRR < 1) where
#   more of the band was exposed. Read exp(beta) as a rate ratio per unit dose.
#
# INPUT YOU MUST SUPPLY: a county benchmark premium file (see BENCH_PATH).
###############################################################################

library(readxl)
library(readr)
library(dplyr)
library(tidyr)
library(purrr)
library(stringr)
library(ggplot2)
library(fixest)      # install.packages("fixest")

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
OUT_DIR <- "arpa_output"

# County benchmark file: CSV with columns
#     fips       5-digit county FIPS (text, keep leading zeros)
#     slcsp_2026 monthly second-lowest-cost silver premium, 2026 plan year,
#                for ONE reference age (below), before tax credits
# Where to get it: CMS "Health Plan Datasets: Individuals & Families"
# (Plan Attributes, Rate and Service Area PUFs) on healthcare.gov, from which
# the SLCSP by rating area is computed and mapped to counties. KFF and
# HIX Compare publish county/rating-area benchmarks built from the same data.
# I could not verify a ready-made county file that can be downloaded directly.
BENCH_PATH    <- NULL     # e.g. "county_slcsp_2026.csv"
BENCH_REF_AGE <- 40       # age the benchmark premium refers to
EXPOSURE_AGE  <- 40       # age of the reference household used for the ceiling

# Federal poverty guidelines used for 2026 plan-year subsidies (2025 guidelines),
# single-person household. Please verify AK and HI against HHS.
FPL_2026 <- c(default = 15650, AK = 19550, HI = 17990)

# Federal default age curve (relative premium factors). Verify against CMS.
AGE_CURVE <- c(`21` = 1.000, `27` = 1.048, `30` = 1.135, `40` = 1.278,
               `50` = 1.786, `60` = 2.714, `64` = 3.000)

COMPARISON_BAND <- "fpl_300_400"   # or "le400" (everyone at/below 400%)
N_GROUPS <- 3                       # exposure groups for the binned model
set.seed(1)
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

# ----------------------------------------------------------------------------
# 1. Load county PUFs (same loader as the other scripts)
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
  s7 <- read_sheet(path, 7, c("state", "fips", "county", "cnsmr", "fpl_lt100",
                              "fpl_100_138", "fpl_100_150", "fpl_150_200",
                              "fpl_200_250", "fpl_250_300", "fpl_300_400",
                              "fpl_gt400", "fpl_othr"))
  s1 |>
    select(state, fips, cnsmr) |>
    left_join(s4 |> select(fips, avg_prm), by = "fips") |>
    left_join(s7 |> select(fips, fpl_300_400, fpl_gt400, fpl_othr), by = "fips") |>
    mutate(across(-c(state, fips), to_num), year = as.numeric(yr))
}
dat <- imap_dfr(PATHS, ~ load_year(.x, .y))

# Balanced panel of counties present in all three years
keep <- dat |> count(fips) |> filter(n == 3) |> pull(fips)
dat <- dat |> filter(fips %in% keep) |>
  mutate(le400 = pmax(cnsmr - fpl_gt400 - coalesce(fpl_othr, 0), 0))

# ----------------------------------------------------------------------------
# 2. Exposure ceiling and dose
# ----------------------------------------------------------------------------
fpl_for <- function(state) ifelse(state %in% c("AK", "HI"), FPL_2026[state], FPL_2026["default"])

age_factor <- unname(AGE_CURVE[as.character(EXPOSURE_AGE)] / AGE_CURVE[as.character(BENCH_REF_AGE)])
if (is.na(age_factor)) stop("EXPOSURE_AGE and BENCH_REF_AGE must be in AGE_CURVE")

county_ref <- dat |> filter(year == 2026) |> select(state, fips, avg_prm_2026 = avg_prm)

if (!is.null(BENCH_PATH)) {
  bench <- read_csv(BENCH_PATH, col_types = cols(.default = col_character())) |>
    transmute(fips = str_pad(fips, 5, pad = "0"), slcsp = to_num(slcsp_2026))
  expo <- county_ref |> left_join(bench, by = "fips") |>
    mutate(exposure_source = "benchmark file")
} else {
  warning("BENCH_PATH is NULL: using the county AVERAGE GROSS PREMIUM of selected ",
          "plans as a crude stand-in for the benchmark. It is not the benchmark ",
          "(it reflects metal mix and age mix), so use the RANK/TERCILE results ",
          "only, not the absolute ceiling values.")
  expo <- county_ref |> mutate(slcsp = avg_prm_2026, exposure_source = "PUF avg premium (proxy)")
}

expo <- expo |>
  mutate(
    ceiling_fpl = 100 * (12 * slcsp * age_factor) / (0.085 * fpl_for(state)),
    exposed_width = pmax(ceiling_fpl - 400, 0),   # FPL points above the cliff that were exposed
    dose100 = exposed_width / 100,                # units of 100 FPL points
    exposure_group = cut(ceiling_fpl, breaks = quantile(ceiling_fpl, seq(0, 1, length.out = N_GROUPS + 1), na.rm = TRUE),
                         include.lowest = TRUE, labels = paste0("G", seq_len(N_GROUPS)))
  )
cat("\nExposure ceiling (% FPL) across counties, source:", unique(expo$exposure_source), "\n")
print(summary(expo$ceiling_fpl))
write_csv(expo, file.path(OUT_DIR, "01_county_exposure.csv"))

# ----------------------------------------------------------------------------
# 3. Long panel: county x band x year (>400% vs. comparison band)
# ----------------------------------------------------------------------------
long <- dat |>
  select(state, fips, year, gt400 = fpl_gt400, comp = all_of(COMPARISON_BAND)) |>
  pivot_longer(c(gt400, comp), names_to = "band", values_to = "count") |>
  inner_join(expo |> select(fips, dose100, exposure_group, ceiling_fpl), by = "fips") |>
  mutate(is_gt = as.numeric(band == "gt400"),
         dose_gt = dose100 * is_gt,
         y25_dose = as.numeric(year == 2025) * dose_gt,
         y26_dose = as.numeric(year == 2026) * dose_gt) |>
  group_by(fips) |>
  filter(!anyNA(count), !anyNA(dose100)) |>     # complete county across all cells
  ungroup()
cat("\nCounties in model:", n_distinct(long$fips), " states:", n_distinct(long$state), "\n")

# ----------------------------------------------------------------------------
# 4. Descriptives by exposure group
# ----------------------------------------------------------------------------
desc <- long |>
  group_by(exposure_group, band, year) |>
  summarise(n_counties = n_distinct(fips), count = sum(count), .groups = "drop") |>
  pivot_wider(names_from = year, values_from = count, names_prefix = "y") |>
  mutate(pct_chg_24_25 = 100 * (y2025 / y2024 - 1),
         pct_chg_25_26 = 100 * (y2026 / y2025 - 1))
print(desc, width = Inf)
write_csv(desc, file.path(OUT_DIR, "02_descriptives_by_exposure_group.csv"))

# ----------------------------------------------------------------------------
# 5. Model 1: continuous dose (triple difference), Poisson FE
#    y25_dose is a pre-trend test; y26_dose is the effect of interest.
# ----------------------------------------------------------------------------
m_dose <- fepois(count ~ y25_dose + y26_dose | fips^band + band^year + fips^year,
                 data = long, cluster = ~state)
print(summary(m_dose))

# ----------------------------------------------------------------------------
# 6. Model 2: binned exposure groups (reference = lowest-ceiling group)
#    Low-ceiling counties are those where the exposed range above 400% is
#    narrow, i.e., where much of the >400% band was never exposed.
# ----------------------------------------------------------------------------
grp_levels <- levels(long$exposure_group)[-1]          # G1 is the reference group
for (g in grp_levels) {
  in_grp <- long$band == "gt400" & long$exposure_group == g
  long[[paste0("gt_", g, "_p25")]]  <- as.numeric(in_grp & long$year == 2025)  # pre-trend
  long[[paste0("gt_", g, "_post")]] <- as.numeric(in_grp & long$year == 2026)  # effect
}
rhs_bins <- paste(c(paste0("gt_", grp_levels, "_p25"), paste0("gt_", grp_levels, "_post")),
                  collapse = " + ")
m_bins <- fepois(as.formula(paste0("count ~ ", rhs_bins,
                                   " | fips^band + band^year + fips^year")),
                 data = long, cluster = ~state)
print(summary(m_bins))

# ----------------------------------------------------------------------------
# 7. Output: rate ratios with 95% CIs (t critical values, G - 1 df)
# ----------------------------------------------------------------------------
tidy_irr <- function(m, label) {
  ct <- coeftable(m); G <- n_distinct(long$state); crit <- qt(0.975, G - 1)
  tibble(model = label, term = rownames(ct), irr = exp(ct[, 1]),
         lo = exp(ct[, 1] - crit * ct[, 2]), hi = exp(ct[, 1] + crit * ct[, 2]),
         p = ct[, 4])
}
irr_tab <- bind_rows(tidy_irr(m_dose, "Continuous dose (per 100 FPL points of exposed range)"),
                     tidy_irr(m_bins, "Binned exposure groups (ref = G1, lowest ceiling)"))
print(irr_tab, n = Inf)
write_csv(irr_tab, file.path(OUT_DIR, "03_rate_ratios.csv"))

# Plot: group-level change in the >400% band relative to the comparison band
plot_df <- long |>
  group_by(exposure_group, year, band) |>
  summarise(count = sum(count), .groups = "drop") |>
  group_by(exposure_group, band) |>
  mutate(index = 100 * count / count[year == 2025]) |> ungroup()
p <- ggplot(plot_df, aes(year, index, colour = band)) +
  geom_line() + geom_point() + facet_wrap(~ exposure_group) +
  scale_colour_discrete(labels = c(comp = "Comparison band", gt400 = ">400% FPL")) +
  labs(title = "Plan selections by band, indexed to 2025 = 100",
       subtitle = "G1 = narrowest exposed range above 400% FPL, G3 = widest",
       x = NULL, y = "Index (2025 = 100)", colour = NULL) +
  theme_minimal(base_size = 12)
ggsave(file.path(OUT_DIR, "fig_index_by_exposure_group.png"), p, width = 10, height = 4.5, dpi = 200)

message("Done. Output in: ", normalizePath(OUT_DIR))
