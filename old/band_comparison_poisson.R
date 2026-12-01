###############################################################################
# Above-cliff (>400% FPL) vs. at-or-below-400% FPL: descriptives, correlations
# and Poisson rate ratios with 95% confidence intervals
#
# Data: county-level Marketplace Open Enrollment PUFs, 2024, 2025, 2026 (xlsx)
#
# READ THIS FIRST - two limits of the county PUFs:
#  1. The county files report ONE band above 400% FPL (">400%"). They do not
#     split 400-500% from >500%. The 400-500% band exists only in the
#     STATE-level PUF (FPL_400_500, FPL_GT500). Section 8 runs the same
#     comparison on a state-level file if you supply one.
#  2. Characteristics (age, metal level, auto-renewal, premium) are NOT
#     cross-tabulated by income band. So "characteristics of the >400% band"
#     cannot be observed directly. Every comparison below is ECOLOGICAL: it
#     asks how the county-level share of consumers above 400% FPL (and, for
#     comparison, at/below 400%) varies with county characteristics.
#
# Methods:
#  - "Poisson correlation": there is no standard statistic by that name, so
#    this script reports (a) Pearson and Spearman correlations of the county
#    band share with county characteristics, and (b) Poisson regression rate
#    ratios (IRRs) of the band count with a log(consumers) offset, which is
#    the count-data analogue of a correlation. Rate ratios are per 1 SD
#    increase in a characteristic.
#  - All CIs account for clustering of counties within states: correlations
#    and group differences use a state-cluster bootstrap; Poisson models use
#    state-clustered robust SEs with t critical values (G - 1 df).
###############################################################################

library(readxl)
library(readr)
library(dplyr)
library(tidyr)
library(purrr)
library(stringr)
library(ggplot2)
library(sandwich)    # install.packages("sandwich")
library(lmtest)      # install.packages("lmtest")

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
OUT_DIR   <- "band_output"
N_BOOT    <- 1000     # state-cluster bootstrap replications
BALANCED  <- TRUE     # TRUE: only counties present in all three years
STATE_PUF_PATH <- NULL  # optional: path to a STATE-level PUF csv (see Section 8)
set.seed(42)
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

# ----------------------------------------------------------------------------
# 1. Load and harmonize (same loader as oep_descriptives_2024_2026.R)
# ----------------------------------------------------------------------------
to_num <- function(x) parse_number(as.character(x), na = c("", "NA", "*", "+"))

find_sheet <- function(path, n) {
  sh  <- excel_sheets(path)
  hit <- sh[str_detect(sh, paste0("^\\(", n, "\\)"))]
  if (length(hit) == 0) stop("No sheet starting with '(", n, ")' in ", path)
  hit[1]
}

read_sheet <- function(path, n, new_names) {
  x <- read_excel(path, sheet = find_sheet(path, n), col_types = "text")
  if (ncol(x) < length(new_names))
    stop("Sheet (", n, ") in ", path, " has fewer columns than expected")
  x <- x[, seq_along(new_names)]
  names(x) <- new_names
  x |> filter(state != "Total", !is.na(fips), str_detect(fips, "^[0-9]{5}$"))
}

load_xlsx_year <- function(path, yr) {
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
    select(state, fips, cnsmr, new_cnsmr, tot_renrl, actv_renrl, auto_renrl) |>
    left_join(s4 |> select(fips, avg_prm, avg_prm_aftr_aptc, aptc_cnsmr), by = "fips") |>
    left_join(s5 |> select(fips, age_0_17, age_55_64, male), by = "fips") |>
    left_join(s6 |> select(fips, bronze, silver, gold), by = "fips") |>
    left_join(s7 |> select(fips, fpl_gt400, fpl_othr), by = "fips") |>
    mutate(across(-c(state, fips), to_num), year = as.numeric(yr))
}

dat <- imap_dfr(PATHS, ~ load_xlsx_year(.x, .y))

if (BALANCED) {
  keep <- dat |> count(fips) |> filter(n == 3) |> pull(fips)
  dat  <- dat |> filter(fips %in% keep)
}

# ----------------------------------------------------------------------------
# 2. Band counts and county characteristics
#    le400 = everyone not above 400% and not "other/unknown FPL". Computed as
#    a residual (consumers - >400% - other/unknown) so that suppressed small
#    lower bands do not force us to drop counties. A suppressed "other/unknown"
#    cell is treated as 0 (it is normally a very small group).
# ----------------------------------------------------------------------------
dat <- dat |>
  mutate(
    gt400       = fpl_gt400,
    le400       = pmax(cnsmr - fpl_gt400 - coalesce(fpl_othr, 0), 0),
    share_gt400 = 100 * gt400 / cnsmr,
    share_le400 = 100 * le400 / cnsmr,
    pct_auto    = 100 * auto_renrl / cnsmr,
    pct_new     = 100 * new_cnsmr  / cnsmr,
    pct_age55_64 = 100 * age_55_64 / cnsmr,
    pct_age0_17  = 100 * age_0_17  / cnsmr,
    pct_male    = 100 * male   / cnsmr,
    pct_bronze  = 100 * bronze / cnsmr,
    pct_gold    = 100 * gold   / cnsmr,
    pct_aptc    = 100 * aptc_cnsmr / cnsmr,
    net_prm     = avg_prm_aftr_aptc
  ) |>
  filter(cnsmr > 0, !is.na(gt400))

# Characteristics used in the multivariable Poisson models (silver = reference
# metal level). Gross premium is used; net premium and APTC share are excluded
# from the models because they are mechanically tied to subsidy eligibility.
model_vars <- c("pct_auto", "pct_new", "pct_age55_64", "pct_age0_17",
                "pct_male", "pct_bronze", "pct_gold", "avg_prm")
# Extra variables shown in the bivariate correlation table only
corr_vars  <- c(model_vars, "pct_aptc", "net_prm")

var_labels <- c(
  pct_auto = "Auto-renewed (% of consumers)", pct_new = "New consumers (%)",
  pct_age55_64 = "Age 55-64 (%)", pct_age0_17 = "Age 0-17 (%)",
  pct_male = "Male (%)", pct_bronze = "Bronze plan (%)", pct_gold = "Gold plan (%)",
  avg_prm = "Avg gross premium ($/mo)",
  pct_aptc = "Receives APTC (%) [mechanical]",
  net_prm = "Avg premium after APTC ($/mo) [mechanical]"
)

# ----------------------------------------------------------------------------
# 3. Helpers
# ----------------------------------------------------------------------------
# State-cluster bootstrap: resample whole states with replacement
cluster_boot <- function(d, stat_fun, B = N_BOOT) {
  sp <- split(d, d$state); nm <- names(sp)
  reps <- replicate(B, stat_fun(do.call(rbind, sp[sample(nm, replace = TRUE)])),
                    simplify = FALSE)
  do.call(rbind, reps)
}
ci_from_boot <- function(M) {
  tibble(lo = apply(M, 2, quantile, 0.025, na.rm = TRUE),
         hi = apply(M, 2, quantile, 0.975, na.rm = TRUE))
}

# Poisson regression with state-clustered robust SEs; returns IRRs per 1 SD
fit_poisson <- function(d, outcome, xvars) {
  z <- d |> mutate(across(all_of(xvars), ~ as.numeric(scale(.x)))) |>
    drop_na(all_of(c(outcome, xvars)))
  f <- as.formula(paste0(outcome, " ~ ", paste(xvars, collapse = " + "),
                         " + offset(log(cnsmr))"))
  m <- glm(f, data = z, family = poisson())
  G <- n_distinct(z$state)
  V <- vcovCL(m, cluster = z$state, type = "HC1")
  se <- sqrt(diag(V)); b <- coef(m); crit <- qt(0.975, df = G - 1)
  tibble(term = names(b), irr = exp(b), lo = exp(b - crit * se),
         hi = exp(b + crit * se),
         p = 2 * pt(abs(b / se), df = G - 1, lower.tail = FALSE),
         n_counties = nrow(z), n_states = G) |>
    filter(term != "(Intercept)")
}

# ----------------------------------------------------------------------------
# 4. Table 1: band sizes by year, with state-cluster bootstrap CIs
# ----------------------------------------------------------------------------
band_sizes <- dat |>
  group_split(year) |>
  map_dfr(function(g) {
    stat <- function(dd) c(share_gt400 = 100 * sum(dd$gt400) / sum(dd$cnsmr),
                           share_le400 = 100 * sum(dd$le400) / sum(dd$cnsmr))
    pt_est <- stat(g); bt <- cluster_boot(g, stat); ci <- ci_from_boot(bt)
    tibble(year = g$year[1], n_counties = nrow(g), n_states = n_distinct(g$state),
           consumers = sum(g$cnsmr), gt400_n = sum(g$gt400), le400_n = sum(g$le400),
           share_gt400 = pt_est["share_gt400"], share_gt400_lo = ci$lo[1], share_gt400_hi = ci$hi[1],
           share_le400 = pt_est["share_le400"], share_le400_lo = ci$lo[2], share_le400_hi = ci$hi[2])
  })
print(band_sizes, width = Inf)
write_csv(band_sizes, file.path(OUT_DIR, "01_band_sizes.csv"))

# ----------------------------------------------------------------------------
# 5. Table 2: Poisson rate ratios for change over time (pooled, 2024 = ref)
#    IRR for year = ratio of band count per consumer vs. 2024
# ----------------------------------------------------------------------------
year_irr <- function(outcome) {
  m <- glm(as.formula(paste0(outcome, " ~ factor(year) + offset(log(cnsmr))")),
           data = dat, family = poisson())
  G <- n_distinct(dat$state)
  V <- vcovCL(m, cluster = dat$state, type = "HC1")
  se <- sqrt(diag(V)); b <- coef(m); crit <- qt(0.975, df = G - 1)
  tibble(band = outcome, term = names(b), irr = exp(b),
         lo = exp(b - crit * se), hi = exp(b + crit * se)) |>
    filter(str_detect(term, "year"))
}
year_irrs <- bind_rows(year_irr("gt400"), year_irr("le400")) |>
  mutate(term = str_remove(term, "factor\\(year\\)"))
print(year_irrs)
write_csv(year_irrs, file.path(OUT_DIR, "02_year_rate_ratios.csv"))

# ----------------------------------------------------------------------------
# 6. Table 3: correlations of county band share with characteristics
#    Pearson and Spearman, with state-cluster bootstrap 95% CIs
# ----------------------------------------------------------------------------
corr_table <- function(g, band_share) {
  g <- g |> drop_na(all_of(c(band_share, corr_vars)))
  cors <- function(dd, method) {
    sapply(corr_vars, function(v) suppressWarnings(
      cor(dd[[v]], dd[[band_share]], method = method, use = "complete.obs")))
  }
  out <- map_dfr(c("pearson", "spearman"), function(meth) {
    est <- cors(g, meth)
    ci  <- ci_from_boot(cluster_boot(g, function(dd) cors(dd, meth)))
    tibble(method = meth, variable = corr_vars, r = unname(est), lo = ci$lo, hi = ci$hi)
  })
  out |> mutate(band = band_share, year = g$year[1], n = nrow(g))
}
corrs <- dat |> group_split(year) |>
  map_dfr(~ bind_rows(corr_table(.x, "share_gt400"), corr_table(.x, "share_le400"))) |>
  mutate(label = var_labels[variable])
print(corrs |> filter(method == "spearman", year == 2026, band == "share_gt400"), width = Inf)
write_csv(corrs, file.path(OUT_DIR, "03_correlations.csv"))

# ----------------------------------------------------------------------------
# 7. Table 4: Poisson regressions - rate ratios per 1 SD, >400% vs <=400%
#    Same predictors, two outcomes, so IRRs are directly comparable.
# ----------------------------------------------------------------------------
poisson_results <- dat |> group_split(year) |>
  map_dfr(function(g) {
    bind_rows(fit_poisson(g, "gt400", model_vars) |> mutate(band = ">400% FPL"),
              fit_poisson(g, "le400", model_vars) |> mutate(band = "<=400% FPL")) |>
      mutate(year = g$year[1])
  }) |>
  mutate(label = var_labels[term])
print(poisson_results |> filter(year == 2026) |>
        select(band, label, irr, lo, hi, p), n = Inf)
write_csv(poisson_results, file.path(OUT_DIR, "04_poisson_irr.csv"))

# Same model with state fixed effects (within-state variation only)
poisson_fe <- dat |> group_split(year) |>
  map_dfr(function(g) {
    fe_vars <- c(model_vars, "factor(state)")
    bind_rows(fit_poisson(g |> mutate(state_f = state), "gt400", model_vars) |> mutate(band = ">400% FPL (no FE)"),
              {
                z <- g |> mutate(across(all_of(model_vars), ~ as.numeric(scale(.x)))) |>
                  drop_na(all_of(c("gt400", model_vars)))
                f <- as.formula(paste0("gt400 ~ ", paste(model_vars, collapse = " + "),
                                       " + factor(state) + offset(log(cnsmr))"))
                m <- glm(f, data = z, family = poisson())
                G <- n_distinct(z$state); V <- vcovCL(m, cluster = z$state, type = "HC1")
                se <- sqrt(diag(V)); b <- coef(m); crit <- qt(0.975, G - 1)
                tibble(term = names(b), irr = exp(b), lo = exp(b - crit * se),
                       hi = exp(b + crit * se), p = 2 * pt(abs(b / se), G - 1, lower.tail = FALSE),
                       n_counties = nrow(z), n_states = G, band = ">400% FPL (state FE)") |>
                  filter(term %in% model_vars)
              }) |>
      mutate(year = g$year[1])
  }) |>
  mutate(label = var_labels[term])
write_csv(poisson_fe, file.path(OUT_DIR, "05_poisson_irr_state_fe.csv"))

# Forest plot of IRRs (>400% vs <=400%), one panel per year
p_forest <- poisson_results |>
  mutate(label = factor(label, levels = rev(unname(var_labels[model_vars])))) |>
  ggplot(aes(x = irr, y = label, colour = band, xmin = lo, xmax = hi)) +
  geom_vline(xintercept = 1, linetype = 2) +
  geom_pointrange(position = position_dodge(width = 0.6)) +
  scale_x_log10() +
  facet_wrap(~ year) +
  labs(title = "Poisson rate ratios per 1 SD of county characteristic",
       subtitle = "Outcome: count in income band, offset = log(consumers); 95% CI, state-clustered",
       x = "Rate ratio (log scale)", y = NULL, colour = NULL) +
  theme_minimal(base_size = 11) + theme(legend.position = "bottom")
ggsave(file.path(OUT_DIR, "fig_poisson_irr.png"), p_forest, width = 12, height = 5.5, dpi = 200)

# ----------------------------------------------------------------------------
# 8. OPTIONAL: 400-500% band from the STATE-level PUF
#    The state-level PUF has FPL_400_500 and FPL_GT500 as separate columns.
#    Point STATE_PUF_PATH at that file (csv, header as in the CMS release).
#    Column names below follow the header you showed me; I have not seen the
#    full file, so check them. Only ~30 HealthCare.gov states have full detail,
#    so this runs with few units: SEs are plain robust (HC1), not clustered.
# ----------------------------------------------------------------------------
if (!is.null(STATE_PUF_PATH)) {
  sp <- read_csv(STATE_PUF_PATH, col_types = cols(.default = col_character()),
                 show_col_types = FALSE) |>
    mutate(across(-c(State_Abrvtn, Pltfrm), to_num)) |>
    filter(!is.na(FPL_400_500), Cnsmr > 0) |>
    transmute(state = State_Abrvtn, cnsmr = Cnsmr,
              band_400_500 = FPL_400_500,
              le400 = pmax(Cnsmr - FPL_400_500 - coalesce(FPL_GT500, 0) - coalesce(FPL_OTHR, 0), 0),
              pct_auto = 100 * Auto_Renrl / Cnsmr, pct_new = 100 * New_Cnsmr / Cnsmr,
              pct_age55_64 = 100 * Age_55_64 / Cnsmr, pct_bronze = 100 * Brnz / Cnsmr,
              pct_gold = 100 * Gld / Cnsmr, avg_prm = Avg_Prm)
  sv <- c("pct_auto", "pct_new", "pct_age55_64", "pct_bronze", "pct_gold", "avg_prm")
  fit_state <- function(outcome) {
    z <- sp |> mutate(across(all_of(sv), ~ as.numeric(scale(.x)))) |> drop_na()
    m <- glm(as.formula(paste0(outcome, " ~ ", paste(sv, collapse = " + "),
                               " + offset(log(cnsmr))")), data = z, family = poisson())
    ct <- coeftest(m, vcov = vcovHC(m, type = "HC1")); b <- ct[, 1]; se <- ct[, 2]
    tibble(term = rownames(ct), irr = exp(b), lo = exp(b - 1.96 * se),
           hi = exp(b + 1.96 * se), outcome = outcome, n_states = nrow(z)) |>
      filter(term != "(Intercept)")
  }
  state_res <- bind_rows(fit_state("band_400_500"), fit_state("le400"))
  print(state_res)
  write_csv(state_res, file.path(OUT_DIR, "06_state_level_400_500.csv"))
}

message("Done. Output in: ", normalizePath(OUT_DIR))
