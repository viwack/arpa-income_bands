# ==============================================================================
# Return of the Cap? Exposure to the expired ARPA subsidies above 400% FPL
# Triple-difference with continuous exposure:  county x income band x year
#
# Estimand (beta): change in log plan selections above 400% FPL, relative to the
# adjacent 300-400% band within the same county, per +100 FPL points of
# county "cliff-only" exposure width, after expiration (2026) vs. before.
# ==============================================================================

# -------------------------------------------------------------------------
# Assignment: EFOP Extended Abstract
# Date: 2026-11-11
# Author: Vicky Wang
# -------------------------------------------------------------------------

# 1. Setup ----------------------------------------------------------------
library(efop3472)   # Configures environment, data, & helper functions
library(conflicted) # Ensures explicit package management

# Load Main Data Management Packages
library(janitor)
library(tidyverse)
library(readxl)
library(fixest)
library(gt)

# Load Main Estimation Packages
library(fixest)
library(modelsummary)

# 2. Load Paths -----------------------------------------------------------
load_paths()

# ------------------------------------------------------------------------------
# 0. Paths and constants
# ------------------------------------------------------------------------------
data_dir <- "data"
years    <- 2022:2026

fpl_single <- c(`2022` = 12880,          # 2021 guideline
                `2023` = 13590,          # 2022 guideline
                `2024` = 14580,          # 2023 guideline
                `2025` = 15060,          # 2024 guideline
                `2026` = 15650)          # 2025 guideline

cap_rate   <- 0.085                      # ARPA/IRA applicable % at the 400% FPL cap
event_year <- 2026                       # first year without enhanced credits
ref_year   <- 2025                       # reference year
B_ri       <- 9999                       # permutations for randomization inference
set.seed(2026)

# ------------------------------------------------------------------------------
# 1. County-level plan selections by FPL band (CMS OEP public-use files)
# ------------------------------------------------------------------------------
read_county_fpl <- function(y) {
  f <- file.path(data_dir, sprintf("%d OEP County-Level Public Use File.xlsx", y))
  sheets <- excel_sheets(f)
  sheet  <- sheets[str_detect(sheets, regex("fpl", ignore_case = TRUE))][1]
  if (is.na(sheet)) stop(sprintf("[%d] no sheet containing 'FPL'. Sheets: %s", y, paste(sheets, collapse = " | ")))
  raw <- read_excel(f, sheet = sheet, col_names = FALSE, .name_repair = "minimal")
  
  h <- which(apply(raw, 1, function(r) any(str_detect(as.character(r), regex("^\\s*state", ignore_case = TRUE)), na.rm = TRUE)))[1]
  nm <- str_squish(as.character(unlist(raw[h, ])))
  d <- raw[(h + 1):nrow(raw), ]; names(d) <- make.unique(nm)
  
  pick <- function(pattern, what) {
    hit <- names(d)[str_detect(names(d), regex(pattern, ignore_case = TRUE))]
    if (length(hit) == 0) stop(sprintf("[%d] could not find a column for %s.\nColumns are:\n  %s",
                                       y, what, paste(names(d), collapse = "\n  ")))
    hit[1]
  }
  c_state <- pick("^state( abbr)?\\.?$|^state$", "state abbreviation")
  c_fips  <- pick("fips", "county FIPS")
  c_total <- pick("number of consumers|plan selection|consumers with", "total plan selections")
  c_200   <- pick("200.*250", "200-250% FPL band")           # NEW: needed for placebo (7)
  c_250   <- pick("250.*300", "250-300% FPL band")
  c_300   <- pick("300.*400", "300-400% FPL band")
  c_400   <- pick("(>|greater|over|above)\\s*400|^>?\\s*400", "above-400% FPL band")
  message(sprintf("[%d] sheet '%s' | total='%s' | 300-400='%s' | >400='%s'", y, sheet, c_total, c_300, c_400))
  
  num <- function(x) suppressWarnings(as.numeric(gsub("[^0-9.]", "", as.character(x))))  # "*" -> NA
  tibble(
    year = y,
    state = as.character(d[[c_state]]),
    fips  = str_pad(as.character(d[[c_fips]]), 5, pad = "0"),
    total = num(d[[c_total]]),
    b_200_250 = num(d[[c_200]]),
    b_250_300 = num(d[[c_250]]),
    b_300_400 = num(d[[c_300]]),
    b_gt400   = num(d[[c_400]])
  ) %>% filter(!is.na(state), state != "Total", str_detect(fips, "^[0-9]{5}$"))
}
cty <- map_dfr(years, read_county_fpl)

keep <- cty %>% count(fips) %>% filter(n == length(years)) %>% pull(fips)
cty  <- cty %>% filter(fips %in% keep)

long <- cty %>%
  pivot_longer(c(b_200_250, b_250_300, b_300_400, b_gt400), names_to = "band", values_to = "n") %>%
  mutate(above = as.integer(band == "b_gt400"),
         post  = as.integer(year >= event_year))

# ------------------------------------------------------------------------------
# 2. Exposure: width of the "cliff-only" band, in FPL points
#    Threshold income = benchmark*12 / 0.085.
#    Width = threshold / FPL * 100 - 400 (floored at 0).
# ------------------------------------------------------------------------------
read_bench <- function(y) {
  f <- file.path(data_dir, sprintf("%d_benchmark_premiums.csv", y))
  read_csv(f, skip = 2, show_col_types = FALSE, name_repair = "minimal") %>%
    setNames(c("location", "bp")) %>%
    mutate(bp = parse_number(bp), year = y) %>%
    filter(!is.na(bp), location != "United States")
}
bench <- map_dfr(intersect(years, 2025:2026), read_bench)

st_lookup <- tibble(location = c(state.name, "District of Columbia"),
                    state    = c(state.abb,  "DC"))
bench <- bench %>% inner_join(st_lookup, by = "location")

exposure <- bench %>%
  mutate(fpl = fpl_single[as.character(year)],
         width = pmax(bp * 12 / cap_rate / fpl * 100 - 400, 0)) %>%
  select(state, year, bp, width)

expo_fixed <- exposure %>% filter(year == ref_year)   %>% transmute(state, expo_pre  = width / 100)
expo_post  <- exposure %>% filter(year == event_year) %>% transmute(state, expo_post = width / 100)

expo_pre_v  <- setNames(expo_fixed$expo_pre,  expo_fixed$state)
expo_post_v <- setNames(expo_post$expo_post,  expo_post$state)

w25 <- cty %>% filter(year == ref_year) %>% transmute(fips, w25 = b_gt400 + b_300_400)

dat <- long %>%
  left_join(expo_fixed, by = "state") %>%
  left_join(expo_post,  by = "state") %>%
  left_join(w25,        by = "fips") %>%
  mutate(cb = paste(fips, band), cy = paste(fips, year), by_ = paste(band, year),
         ln_n = if_else(n > 0, log(n), NA_real_))

# ------------------------------------------------------------------------------
# 3. Helpers for reporting
# ------------------------------------------------------------------------------
fx_row <- function(m, term = NULL) {
  ct <- coeftable(m); if (is.null(term)) term <- rownames(ct)[1]
  b <- ct[term, 1]; se <- ct[term, 2]; p <- ct[term, 4]
  dfree <- degrees_freedom(m, type = "t")
  tibble(coef = b, se = se, p_t = p,
         ci_lo = b - qt(.975, dfree) * se, ci_hi = b + qt(.975, dfree) * se)
}

two_period <- function(band_a, band_b = NULL) {
  w <- dat %>%
    filter(year %in% c(ref_year, event_year), band %in% c(band_a, band_b), !is.na(ln_n)) %>%
    select(fips, state, year, band, ln_n) %>%
    pivot_wider(names_from = c(band, year), values_from = ln_n, names_sep = "_Y") %>%
    drop_na()
  d <- w[[paste0(band_a, "_Y", event_year)]] - w[[paste0(band_a, "_Y", ref_year)]]
  if (!is.null(band_b)) d <- d - (w[[paste0(band_b, "_Y", event_year)]] - w[[paste0(band_b, "_Y", ref_year)]])
  tibble(fips = w$fips, state = w$state, dln = d)
}

ri_slope <- function(df, expo, B = B_ri) {
  expo <- expo[unique(df$state)]
  stopifnot(!anyNA(expo))
  idx <- match(df$state, names(expo)); ev <- unname(expo)
  zc  <- df$dln - mean(df$dln)
  sl  <- function(e) { x <- e[idx]; xc <- x - mean(x); sum(xc * zc) / sum(xc^2) }
  obs  <- sl(ev)
  perm <- replicate(B, sl(sample(ev)))
  tibble(coef_ri = obs, p_ri = mean(abs(perm) >= abs(obs) - 1e-12))
}

# ------------------------------------------------------------------------------
# 4. TABLE 2: two-period triple difference (2025 vs 2026)
# ------------------------------------------------------------------------------
sel   <- dat %>% filter(year %in% c(ref_year, event_year))
main2 <- sel %>% filter(band %in% c("b_300_400", "b_gt400"), !is.na(ln_n), !is.na(expo_post))

m1 <- feols(ln_n ~ I(expo_post * above * post) | cb + cy + by_, data = main2, cluster = ~state)
m2 <- feols(ln_n ~ I(expo_post * above * post) | cb + cy + by_, data = main2,
            weights = ~ w25, cluster = ~state)
m3 <- feols(ln_n ~ I(expo_pre  * above * post) | cb + cy + by_, data = main2, cluster = ~state)

hi_only  <- sel %>% filter(band == "b_gt400",   !is.na(ln_n), !is.na(expo_post))
mid_only <- sel %>% filter(band == "b_300_400", !is.na(ln_n), !is.na(expo_post))
m4 <- feols(ln_n ~ I(expo_post * post) | fips + year, data = hi_only,  cluster = ~state)
m5 <- feols(ln_n ~ I(expo_post * post) | fips + year, data = mid_only, cluster = ~state)

plc1 <- sel %>% filter(band %in% c("b_250_300", "b_300_400"), !is.na(ln_n), !is.na(expo_post)) %>%
  mutate(above = as.integer(band == "b_300_400"))
m6 <- feols(ln_n ~ I(expo_post * above * post) | cb + cy + by_, data = plc1, cluster = ~state)
plc2 <- sel %>% filter(band %in% c("b_200_250", "b_250_300"), !is.na(ln_n), !is.na(expo_post)) %>%
  mutate(above = as.integer(band == "b_250_300"))
m7 <- feols(ln_n ~ I(expo_post * above * post) | cb + cy + by_, data = plc2, cluster = ~state)

table2 <- etable(m1, m2, m3, m4, m5, m6, m7,
       signif.code = c("***" = 0.001, "**" = 0.01, "*" = 0.05),
       headers = c("(1)", "(2) wtd", "(3) 2025 prem", "(4) >400", "(5) 300-400", "(6) plc", "(7) plc"))

tab2_t <- bind_rows(
  `(1) >400 vs 300-400, 2026 exposure` = fx_row(m1),
  `(2) weighted by 2025 selections`    = fx_row(m2),
  `(3) 2025 (lagged) premium exposure` = fx_row(m3),
  `(4) >400 band alone`                = fx_row(m4),
  `(5) 300-400 band alone`             = fx_row(m5),
  `(6) placebo 300-400 vs 250-300`     = fx_row(m6),
  `(7) placebo 250-300 vs 200-250`     = fx_row(m7),
  .id = "spec")

tab2_ri <- bind_rows(
  `(1) >400 vs 300-400, 2026 exposure` = ri_slope(two_period("b_gt400", "b_300_400"), expo_post_v),
  `(3) 2025 (lagged) premium exposure` = ri_slope(two_period("b_gt400", "b_300_400"), expo_pre_v),
  `(4) >400 band alone`                = ri_slope(two_period("b_gt400"),               expo_post_v),
  `(5) 300-400 band alone`             = ri_slope(two_period("b_300_400"),             expo_post_v),
  `(6) placebo 300-400 vs 250-300`     = ri_slope(two_period("b_300_400", "b_250_300"), expo_post_v),
  `(7) placebo 250-300 vs 200-250`     = ri_slope(two_period("b_250_300", "b_200_250"), expo_post_v),
  .id = "spec")

tab2 <- tab2_t %>% left_join(tab2_ri %>% select(spec, p_ri), by = "spec") %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))
print(as.data.frame(tab2))

as.data.frame(tab2) |> 
  gt() |> 
  gtsave(file.path(path_tables_folder, "tab2.rtf"))

# Report: coefficient (SE); stars from p_t; mention p_ri in the text or a note.

# ------------------------------------------------------------------------------
# 5. PPML and pooled 2022-2026 versions (robustness; not Table 2)
# ------------------------------------------------------------------------------
main_all <- dat %>% filter(band %in% c("b_300_400", "b_gt400"), !is.na(ln_n), !is.na(expo_post))
m_pool <- feols(ln_n ~ I(expo_post * above * post) | cb + cy + by_, data = main_all, cluster = ~state)
m_ppml <- fepois(n ~ I(expo_pre * above * post) | cb + cy + by_,
                 data = dat %>% filter(band %in% c("b_300_400", "b_gt400"), !is.na(n)),
                 cluster = ~state)
etable(m_pool, m_ppml, headers = c("Pooled 2022-26 (log)", "PPML"))

# ------------------------------------------------------------------------------
# 6. EVENT STUDY (reference = 2025) with exposure fixed at the 2025 benchmark
# ------------------------------------------------------------------------------
main_es <- main_all %>% filter(!is.na(expo_pre))
es <- feols(ln_n ~ i(year, expo_pre * above, ref = ref_year) | cb + cy + by_,
            data = main_es, cluster = ~state)
etable(es, signif.code = c("***" = 0.001, "**" = 0.01, "*" = 0.05))
iplot(es, main = "Event study: exposure x (>400% vs 300-400%)",
      xlab = "Plan year", ylab = "Coefficient (log pts per +100 FPL pts exposure)")
abline(v = event_year - 0.5, lty = 2)

# Conventional joint pre-trend Wald test. With ~30 clusters and 3 restrictions it
# over-rejects; use the randomization-inference version below as the main test.
print(wald(es, keep = "year::(2022|2023|2024)"))

# --- Randomization-inference version on the balanced county panel --------------
# y_ct = ln(>400) - ln(300-400); z_ct = y_ct - y_c,2025; slope of z on state exposure.
wide5 <- main_es %>%
  select(fips, state, year, band, ln_n) %>%
  pivot_wider(names_from = band, values_from = ln_n) %>%
  mutate(y = b_gt400 - b_300_400) %>%
  select(fips, state, year, y) %>%
  pivot_wider(names_from = year, values_from = y, names_prefix = "y") %>%
  drop_na()
zdat <- wide5 %>% transmute(fips, state,
                            z2022 = y2022 - y2025, z2023 = y2023 - y2025,
                            z2024 = y2024 - y2025, z2026 = y2026 - y2025)
cat("Balanced counties:", nrow(zdat), " states:", n_distinct(zdat$state), "\n")

es_ri <- bind_rows(
  `2022` = ri_slope(transmute(zdat, state, dln = z2022), expo_pre_v),
  `2023` = ri_slope(transmute(zdat, state, dln = z2023), expo_pre_v),
  `2024` = ri_slope(transmute(zdat, state, dln = z2024), expo_pre_v),
  `2026` = ri_slope(transmute(zdat, state, dln = z2026), expo_pre_v),
  .id = "year")
print(as.data.frame(es_ri))

# Joint test that all three pre-period slopes are zero (statistic = sum of squared
# slopes, each standardized by its own permutation SD)
ri_joint <- function(df, zcols, expo, B = B_ri) {
  expo <- expo[unique(df$state)]
  idx <- match(df$state, names(expo)); ev <- unname(expo)
  Z <- as.matrix(df[, zcols]); Zc <- sweep(Z, 2, colMeans(Z))
  sl <- function(e) { x <- e[idx]; xc <- x - mean(x); as.numeric(crossprod(xc, Zc)) / sum(xc^2) }
  obs  <- sl(ev)
  perm <- t(replicate(B, sl(sample(ev))))
  s <- apply(perm, 2, sd)
  stat <- function(v) sum((v / s)^2)
  mean(apply(perm, 1, stat) >= stat(obs))
}
p_joint_pre <- ri_joint(zdat, c("z2022", "z2023", "z2024"), expo_pre_v)
cat("Randomization-inference joint pre-trend p-value:", p_joint_pre, "\n")

# Leave-one-state-out sensitivity for the 2026 coefficient
loo <- map_dfr(c("AK", "NH", "WV", "WY"), function(s) {
  d <- zdat %>% filter(state != s) %>% transmute(state, dln = z2026)
  e <- expo_pre_v[unique(d$state)]
  idx <- match(d$state, names(e)); x <- e[idx]; xc <- x - mean(x)
  tibble(dropped = s, slope = sum(xc * (d$dln - mean(d$dln))) / sum(xc^2))
})
print(loo)

# ------------------------------------------------------------------------------
# 7. Suppression by exposure tercile (selection concern)
# ------------------------------------------------------------------------------
supp <- cty %>% left_join(expo_post, by = "state") %>%
  filter(year == event_year, !is.na(expo_post)) %>%
  mutate(terc = ntile(expo_post, 3)) %>%
  group_by(terc) %>% summarise(share_suppressed_gt400 = mean(is.na(b_gt400)), n = n())
print(supp)

# ------------------------------------------------------------------------------
# 8. STATE-LEVEL SUPPLEMENT: effectuated enrollment (all platforms, incl. SBMs)
# ------------------------------------------------------------------------------
eff <- read_csv(file.path(data_dir,
                          "Health Insurance Exchanges Monthly Effectuated Enrollment Data_asof_20260505.csv"),
                show_col_types = FALSE) %>%
  filter(State != "Total", Platform != "All", Month == "February", Year %in% years) %>%
  group_by(state = State, year = Year) %>%
  summarise(eff = sum(Effectuated_Enr), .groups = "drop") %>%
  left_join(expo_fixed, by = "state") %>%
  filter(!is.na(expo_pre)) %>%
  mutate(ln_eff = log(eff), post = as.integer(year >= event_year))

es_state <- feols(ln_eff ~ i(year, expo_pre, ref = ref_year) | state + year,
                  data = eff, cluster = ~state)
etable(es_state, signif.code = c("***" = 0.001, "**" = 0.01, "*" = 0.05))
iplot(es_state, main = "State effectuated enrollment x exposure (bundled effect)")

# ==============================================================================
# 9. EXHIBITS FOR THE PAPER (Table 1, Figure 1, Appendix Table A1, Appendix Figure A1)
# ==============================================================================
dir.create("output", showWarnings = FALSE)

# ------------------------------------------------------------------------------
# Table 1: county sample by tercile of state exposure (2026 benchmark exposure)
# Sample: counties present in both 2025 and 2026 (HealthCare.gov states).
# ------------------------------------------------------------------------------
terc <- expo_post %>%
  filter(state %in% unique(cty$state)) %>%
  mutate(tercile = factor(ntile(expo_post, 3), levels = 1:3,
                          labels = c("Low exposure", "Middle", "High exposure")))

t1_wide <- cty %>%
  filter(year %in% c(ref_year, event_year)) %>%
  inner_join(terc, by = "state") %>%
  select(fips, state, year, total, b_gt400, b_300_400, expo_post, tercile) %>%
  pivot_wider(names_from = year, values_from = c(total, b_gt400, b_300_400))

table1 <- t1_wide %>%
  group_by(tercile) %>%
  summarise(
    states_counties       = sprintf("%d / %s", n_distinct(state), format(n(), big.mark = ",")),
    mean_width_fpl_pts    = mean(expo_post * 100),                    # county-weighted mean width
    mean_cty_selections25 = mean(total_2025, na.rm = TRUE),
    share_gt400_2025      = sum(b_gt400_2025,   na.rm = TRUE) / sum(total_2025, na.rm = TRUE),
    share_300_400_2025    = sum(b_300_400_2025, na.rm = TRUE) / sum(total_2025, na.rm = TRUE),
    chg_total_2025_26     = sum(total_2026, na.rm = TRUE) / sum(total_2025, na.rm = TRUE) - 1,
    .groups = "drop")

# Display version (rows = statistics, columns = terciles), as in the paper
table1_display <- table1 %>%
  mutate(mean_width_fpl_pts    = sprintf("%.0f", mean_width_fpl_pts),
         mean_cty_selections25 = format(round(mean_cty_selections25), big.mark = ","),
         share_gt400_2025      = sprintf("%.1f%%", 100 * share_gt400_2025),
         share_300_400_2025    = sprintf("%.1f%%", 100 * share_300_400_2025),
         chg_total_2025_26     = sprintf("%.1f%%", 100 * chg_total_2025_26)) %>%
  pivot_longer(-tercile, names_to = "statistic", values_to = "value") %>%
  pivot_wider(names_from = tercile, values_from = value) %>%
  mutate(statistic = recode(statistic,
                            states_counties       = "States / counties",
                            mean_width_fpl_pts    = "Mean exposure width (FPL points)",
                            mean_cty_selections25 = "Mean county selections, 2025",
                            share_gt400_2025      = ">400% FPL share of selections, 2025",
                            share_300_400_2025    = "300-400% FPL share, 2025",
                            chg_total_2025_26     = "Change in total selections, 2025-26"))
print(table1_display)
write_csv(table1_display, "output/table1_balance.csv")

# ------------------------------------------------------------------------------
# Figure 1: county event study (saves a PNG)
# ------------------------------------------------------------------------------
png("output/figure1_event_study.png", width = 1600, height = 1000, res = 200)
iplot(es, main = "", xlab = "Plan year",
      ylab = "Coefficient on exposure x (>400% vs 300-400% FPL)\n(log points per +100 FPL points)")
abline(v = event_year - 0.5, lty = 2)
dev.off()

# ------------------------------------------------------------------------------
# Appendix Figure A1: state effectuated enrollment event study (saves a PNG)
# ------------------------------------------------------------------------------
png("output/appendix_figureA1_state_effectuated.png", width = 1600, height = 1000, res = 200)
iplot(es_state, main = "", xlab = "Plan year",
      ylab = "Coefficient on exposure\n(log effectuated enrollment, relative to 2025)")
abline(v = event_year - 0.5, lty = 2)
dev.off()

# ------------------------------------------------------------------------------
# Appendix Table A1: event-study coefficients, county and state, coef (SE)
# ------------------------------------------------------------------------------
es_coefs <- function(m, label) {
  ct <- coeftable(m)
  tibble(year = as.integer(str_extract(rownames(ct), "20\\d\\d")),
         coef = ct[, 1], se = ct[, 2]) %>%
    bind_rows(tibble(year = ref_year, coef = NA_real_, se = NA_real_)) %>%
    arrange(year) %>%
    transmute(year,
              !!label := ifelse(is.na(coef), "0 (reference)", sprintf("%.3f (%.3f)", coef, se)))
}
tableA1 <- es_coefs(es, "County triple difference (>400% vs 300-400%)") %>%
  left_join(es_coefs(es_state, "State effectuated enrollment (all platforms)"), by = "year")
print(tableA1)
write_csv(tableA1, "output/appendix_tableA1_event_study.csv")

