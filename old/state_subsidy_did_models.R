###############################################################################
# State subsidies above 400% FPL and effectuated ACA enrollment: DiD models
#
# MODEL 1 (binary):   any 400%+ help vs. none
# MODEL 2 (3 levels): full replacement vs. partial vs. none
#
# Data: CMS monthly effectuated enrollment by state (CSV), 2023-01 to 2026-02
#
# Treatment coding (edit if your reading of the sources differs):
#   FULL     = New Mexico (caps benchmark premium at 8.5% of income above 400% FPL)
#   PARTIAL  = Colorado, Connecticut (replace about half of lost credit at 400-500% FPL)
#   AMBIGUOUS= Massachusetts, Washington, New Jersey (pre-existing or narrower
#              help that touches 400%+). Dropped from the main models; recoded as
#              PARTIAL in the robustness block.
#   NONE     = every other state (includes CA, MD, NY, VT, which help only
#              below 400% FPL)
#
# Specifications (all: treatment x post, post = Jan-Feb 2026, SEs clustered by state)
#   A. LEVELS      log enrollment, state-by-calendar-month FE + year-month FE
#   B. DIFFERENCED yoy log growth, state FE + year-month FE, window 2024+
#   C. DIFFERENCED same, window 2025+ (2025 is the only pre-year)
#
# IMPORTANT: with only 1-3 treated states, cluster-robust SEs are unreliable.
# Use the randomization-inference p-values (placebo assignments among
# never-treated states) as the primary measure of uncertainty.
###############################################################################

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
PATH_EFF <- find_file("^Health[ _]Insurance[ _]Exchanges[ _]Monthly[ _]Effectuated[ _]Enrollment[ _]Data.*\\.csv$")
OUT_DIR  <- "did_output"
N_DRAWS  <- 1000        # random 3-state placebo draws for Model 1
set.seed(11)
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

FULL      <- c("NM")
PARTIAL   <- c("CO", "CT")
AMBIGUOUS <- c("MA", "WA", "NJ")

# ----------------------------------------------------------------------------
# 1. Build the state-month panel
# ----------------------------------------------------------------------------
month_levels <- month.name

raw <- read_csv(PATH_EFF, show_col_types = FALSE) |>
  filter(State != "Total", Platform != "All") |>
  mutate(m = match(Month, month_levels))

# Keep 2023-01 through 2026-02 (the file ends in Feb 2026)
panel <- raw |>
  filter(Year >= 2023, Year < 2026 | m <= 2) |>
  group_by(state = State, year = Year, m) |>
  summarise(enr = sum(Effectuated_Enr, na.rm = TRUE), .groups = "drop") |>
  mutate(y_lvl = log(enr), ym = year * 100 + m, post = as.integer(year == 2026)) |>
  arrange(state, m, year) |>
  group_by(state, m) |>
  mutate(y_yoy = y_lvl - lag(y_lvl)) |>   # year-over-year log growth
  ungroup()

# States that were on a state-based exchange (SBE) in every month of the window
sbe_states <- raw |>
  filter(Year >= 2023, Year < 2026 | m <= 2) |>
  group_by(State) |>
  summarise(all_sbe = all(Platform == "SBE"), .groups = "drop") |>
  filter(all_sbe) |>
  pull(State)

all_states <- sort(unique(panel$state))
NONE       <- setdiff(all_states, c(FULL, PARTIAL, AMBIGUOUS))

message("SBE states: ", paste(sbe_states, collapse = ", "))
message("Never-treated 'none' states (all-state sample): ", length(NONE))

# ----------------------------------------------------------------------------
# 2. Estimation helpers
# ----------------------------------------------------------------------------
specs <- tribble(
  ~spec, ~label,                                          ~outcome, ~start, ~fe,
  "A",   "Levels (log enrollment), window 2023+",         "y_lvl",  2023,   "state^m + ym",
  "B",   "Differenced (yoy growth), window 2024+",        "y_yoy",  2024,   "state + ym",
  "C",   "Differenced (yoy growth), window 2025+",        "y_yoy",  2025,   "state + ym"
)

make_data <- function(states, full, partial, start, outcome) {
  panel |>
    filter(state %in% states, year >= start, !is.na(.data[[outcome]])) |>
    mutate(
      full    = as.integer(state %in% full)    * post,
      partial = as.integer(state %in% partial) * post,
      any400  = full + partial
    )
}

fit_model <- function(d, rhs, outcome, fe) {
  feols(as.formula(paste0(outcome, " ~ ", rhs, " | ", fe)),
        data = d, cluster = ~state, warn = FALSE, notes = FALSE)
}

tidy_fx <- function(m, keep) {
  ct <- coeftable(m)
  tibble(term = rownames(ct), est_pp = 100 * ct[, 1], se_pp = 100 * ct[, 2]) |>
    filter(term %in% keep)
}

samples <- list(
  `All states` = c(NONE, FULL, PARTIAL),
  `SBE only`   = intersect(c(NONE, FULL, PARTIAL), sbe_states)
)

# ----------------------------------------------------------------------------
# 3. Main results: Model 1 and Model 2 for every spec x sample
# ----------------------------------------------------------------------------
main_results <- pmap_dfr(specs, function(spec, label, outcome, start, fe) {
  imap_dfr(samples, function(sts, sname) {
    d  <- make_data(sts, FULL, PARTIAL, start, outcome)
    m1 <- fit_model(d, "any400", outcome, fe)
    m2 <- fit_model(d, "full + partial", outcome, fe)
    bind_rows(
      tidy_fx(m1, "any400")  |> mutate(model = "Model 1 (any 400%+ help)"),
      tidy_fx(m2, c("full", "partial")) |> mutate(model = "Model 2 (full / partial / none)")
    ) |>
      mutate(spec = spec, spec_label = label, sample = sname,
             n_states = n_distinct(d$state), n_obs = nrow(d))
  })
})
print(main_results |> arrange(spec, sample, model, term), n = Inf)
write_csv(main_results, file.path(OUT_DIR, "01_main_results.csv"))

# ----------------------------------------------------------------------------
# 4. Robustness: recode MA, WA, NJ as PARTIAL
# ----------------------------------------------------------------------------
robust <- pmap_dfr(specs, function(spec, label, outcome, start, fe) {
  d  <- make_data(c(NONE, FULL, PARTIAL, AMBIGUOUS), FULL,
                  c(PARTIAL, AMBIGUOUS), start, outcome)
  m1 <- fit_model(d, "any400", outcome, fe)
  m2 <- fit_model(d, "full + partial", outcome, fe)
  bind_rows(tidy_fx(m1, "any400") |> mutate(model = "Model 1"),
            tidy_fx(m2, c("full", "partial")) |> mutate(model = "Model 2")) |>
    mutate(spec = spec, sample = "All states, MA/WA/NJ as partial")
})
print(robust, n = Inf)
write_csv(robust, file.path(OUT_DIR, "02_robustness_ambiguous_as_partial.csv"))

# ----------------------------------------------------------------------------
# 5. Event studies (the parallel-trends check)
#    A: treat x year, baseline 2023.   B: treat x year, baseline 2024
#    (the 2025 coefficient is a pre-trend test; 2026 is the post effect)
# ----------------------------------------------------------------------------
es_data <- function(start, outcome) {
  make_data(c(NONE, FULL, PARTIAL), FULL, PARTIAL, start, outcome) |>
    mutate(grp = case_when(state %in% FULL ~ "full",
                           state %in% PARTIAL ~ "partial",
                           TRUE ~ "none"),
           any_grp = if_else(grp == "none", "none", "any"))
}

d_a <- es_data(2023, "y_lvl")
es_a_full    <- feols(y_lvl ~ i(year, grp == "full",    ref = 2023) | state^m + ym,
                      data = d_a |> filter(grp != "partial"), cluster = ~state, notes = FALSE)
es_a_partial <- feols(y_lvl ~ i(year, grp == "partial", ref = 2023) | state^m + ym,
                      data = d_a |> filter(grp != "full"),    cluster = ~state, notes = FALSE)
es_a_any     <- feols(y_lvl ~ i(year, any_grp == "any", ref = 2023) | state^m + ym,
                      data = d_a, cluster = ~state, notes = FALSE)

d_b <- es_data(2024, "y_yoy")
es_b_full    <- feols(y_yoy ~ i(year, grp == "full",    ref = 2024) | state + ym,
                      data = d_b |> filter(grp != "partial"), cluster = ~state, notes = FALSE)
es_b_partial <- feols(y_yoy ~ i(year, grp == "partial", ref = 2024) | state + ym,
                      data = d_b |> filter(grp != "full"),    cluster = ~state, notes = FALSE)
es_b_any     <- feols(y_yoy ~ i(year, any_grp == "any", ref = 2024) | state + ym,
                      data = d_b, cluster = ~state, notes = FALSE)

es_results <- bind_rows(
  tidy_fx(es_a_full,    rownames(coeftable(es_a_full)))    |> mutate(spec = "A", group = "full"),
  tidy_fx(es_a_partial, rownames(coeftable(es_a_partial))) |> mutate(spec = "A", group = "partial"),
  tidy_fx(es_a_any,     rownames(coeftable(es_a_any)))     |> mutate(spec = "A", group = "any"),
  tidy_fx(es_b_full,    rownames(coeftable(es_b_full)))    |> mutate(spec = "B", group = "full"),
  tidy_fx(es_b_partial, rownames(coeftable(es_b_partial))) |> mutate(spec = "B", group = "partial"),
  tidy_fx(es_b_any,     rownames(coeftable(es_b_any)))     |> mutate(spec = "B", group = "any")
)
print(es_results, n = Inf)
write_csv(es_results, file.path(OUT_DIR, "03_event_studies.csv"))

# ----------------------------------------------------------------------------
# 6. Randomization inference (placebo assignment among never-treated states)
#    Primary inference tool: few treated units make cluster SEs unreliable.
# ----------------------------------------------------------------------------
ri_one <- function(sts, sname, spec, outcome, start, fe) {
  pool <- intersect(NONE, sts)

  est <- function(treated, extra = character()) {
    d <- make_data(c(pool, extra), treated, character(), start, outcome)
    unname(coef(fit_model(d, "any400", outcome, fe))["any400"])
  }

  obs_m1 <- est(c(FULL, PARTIAL), c(FULL, PARTIAL))
  obs_nm <- est(FULL, FULL)
  obs_p  <- est(PARTIAL, PARTIAL)

  # Model 1: random 3-state placebo "treated" sets
  draws <- map_dbl(seq_len(N_DRAWS), ~ est(sample(pool, 3)))
  # Model 2: every single never-treated state as a placebo for NM
  single <- map_dbl(pool, ~ est(.x))
  # Model 2: every pair of never-treated states as a placebo for CO+CT
  pair_est <- combn(pool, 2, FUN = function(p) est(p), simplify = TRUE)

  tibble(
    spec = spec, sample = sname,
    m1_est_pp         = 100 * obs_m1,
    m1_p_two_sided    = mean(abs(draws) >= abs(obs_m1)),
    nm_est_pp         = 100 * obs_nm,
    nm_rank           = 1 + sum(single >= obs_nm),
    nm_n              = length(single) + 1,
    nm_p_one_sided    = (1 + sum(single >= obs_nm)) / (length(single) + 1),
    coct_est_pp       = 100 * obs_p,
    coct_p_one_sided  = mean(pair_est >= obs_p)
  )
}

ri_results <- pmap_dfr(specs |> filter(spec != "A"), function(spec, label, outcome, start, fe) {
  imap_dfr(samples, ~ ri_one(.x, .y, spec, outcome, start, fe))
})
print(ri_results, width = Inf)
write_csv(ri_results, file.path(OUT_DIR, "04_randomization_inference.csv"))

message("Done. Output in: ", normalizePath(OUT_DIR))
