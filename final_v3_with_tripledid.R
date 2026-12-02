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
  c_unk   <- pick("other.*unknown|unknown", "Other/Unknown FPL")   # NEW: income-reporting check (3b)
  # Remaining bands of the partition (needed only for the residual suppression bounds, 4b);
  # optional so a header change in one year does not stop the read.
  pick_opt <- function(pattern) {
    hit <- names(d)[str_detect(names(d), regex(pattern, ignore_case = TRUE))]
    if (length(hit) == 0) NA_character_ else hit[1]
  }
  c_lt100   <- pick_opt("^<\\s*100")
  c_100_150 <- pick_opt("100.*150")
  c_150_200 <- pick_opt("150.*200")
  getcol    <- function(cn) if (is.na(cn)) rep(NA, nrow(d)) else d[[cn]]
  message(sprintf("[%d] sheet '%s' | total='%s' | 300-400='%s' | >400='%s'", y, sheet, c_total, c_300, c_400))
  message(sprintf("[%d] unknown='%s'", y, c_unk))
  
  num <- function(x) suppressWarnings(as.numeric(gsub("[^0-9.]", "", as.character(x))))  # "*" -> NA
  sflag <- function(x) !is.na(x) & is.na(num(x))       # TRUE where the cell is suppressed text, e.g. "*"
  tibble(
    year = y,
    state = as.character(d[[c_state]]),
    fips  = str_pad(as.character(d[[c_fips]]), 5, pad = "0"),
    total = num(d[[c_total]]),
    b_200_250 = num(d[[c_200]]),
    b_250_300 = num(d[[c_250]]),
    b_300_400 = num(d[[c_300]]),
    b_gt400   = num(d[[c_400]]),
    b_unk     = num(d[[c_unk]]),
    unk_supp  = sflag(d[[c_unk]]),                    # non-numeric text, e.g. "*"
    s_200_250 = sflag(d[[c_200]]),
    s_250_300 = sflag(d[[c_250]]),
    s_300_400 = sflag(d[[c_300]]),
    s_gt400   = sflag(d[[c_400]]),
    s_unk     = sflag(d[[c_unk]]),
    b_lt100   = num(getcol(c_lt100)),   s_lt100   = sflag(getcol(c_lt100)),
    b_100_150 = num(getcol(c_100_150)), s_100_150 = sflag(getcol(c_100_150)),
    b_150_200 = num(getcol(c_150_200)), s_150_200 = sflag(getcol(c_150_200))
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
# 3b. INCOME-REPORTING CHECK  (run this BEFORE interpreting Table 2)
#
#     Threat: enrollees above 400% FPL who lose credits stop reporting income, so
#     they leave the >400% band without leaving the Marketplace. If so,
#     "Other/Unknown FPL" should GROW with exposure in 2026, and part of beta is
#     relabeling. NOTE: a DECLINE in unknown is not evidence of relabeling, so
#     every test below is two-sided and reports direction.
#
#     Part A  paired county-by-county comparison of unknown across years, including
#             cells that flip between reported and suppressed ("*")
#     Part B  does the change in unknown line up with state exposure?
#     Part C  the triple difference re-run on unknown and on >400% + unknown
# ------------------------------------------------------------------------------
dir.create("output", showWarnings = FALSE)

# "*" is a censored cell, not a zero. Infer the smallest reportable (positive)
# unknown count and assume "*" hides 1 ... (that minimum - 1).
# VERIFY against the CMS PUF notes; secondary suppression can also hide larger cells.
min_reported <- cty %>% filter(!is.na(b_unk), b_unk > 0) %>% pull(b_unk) %>% min()
supp_lo <- 1
supp_hi <- max(min_reported - 1, supp_lo)
cat(sprintf("Smallest reportable unknown cell: %.0f -> '*' treated as %.0f..%.0f\n",
            min_reported, supp_lo, supp_hi))
cat(sprintf("Suppressed unknown cells by year:\n")); print(table(cty$year, cty$unk_supp))

unk <- cty %>%
  transmute(fips, state, year, total,
            unk      = b_unk,                           # NA when suppressed
            unk_star = coalesce(unk_supp, FALSE),
            unk_lo   = if_else(unk_star, supp_lo, b_unk),
            unk_hi   = if_else(unk_star, supp_hi, b_unk),
            unk_mid  = (unk_lo + unk_hi) / 2,
            sh_rep   = 100 * b_unk   / total,           # share (pp), reported cells only
            sh_lo    = 100 * unk_lo  / total,
            sh_hi    = 100 * unk_hi  / total,
            sh_mid   = 100 * unk_mid / total,
            status   = case_when(unk_star        ~ "suppressed (*)",
                                 !is.na(b_unk)   ~ "reported",
                                 TRUE            ~ "missing/blank"))

# ---- Part A: matched-county comparisons across years ---------------------------
unk_pairs <- list(c(2022, 2023), c(2023, 2024), c(2024, 2025), c(2025, 2026), c(2024, 2026))
pair_join <- function(p) {
  inner_join(unk %>% filter(year == p[1]), unk %>% filter(year == p[2]),
             by = c("fips", "state"), suffix = c("_0", "_1"))
}
pair_lab <- function(p) sprintf("%d vs %d", p[1], p[2])

paired_test <- function(x0, x1) {                      # two-sided; change = x1 - x0
  ok <- is.finite(x0) & is.finite(x1)
  dx <- x1[ok] - x0[ok]
  tibble(n = length(dx),
         mean_chg   = mean(dx),
         median_chg = median(dx),
         share_up   = mean(dx > 0),
         share_down = mean(dx < 0),
         p_t        = if (length(dx) > 2 && sd(dx) > 0) t.test(dx)$p.value else NA_real_,
         p_wilcox   = if (any(dx != 0)) suppressWarnings(wilcox.test(dx, exact = FALSE)$p.value) else NA_real_)
}

# Counts fall mechanically if county totals fall, so test shares (pp of county
# selections) as well as counts. "Lowest/highest possible" use the bounds on "*".
unk_paired <- map_dfr(unk_pairs, function(p) {
  w <- pair_join(p)
  bind_rows(
    `count, reported in both years`      = paired_test(w$unk_0,    w$unk_1),
    `count, * at midpoint`               = paired_test(w$unk_mid_0, w$unk_mid_1),
    `count, lowest possible change`      = paired_test(w$unk_hi_0,  w$unk_lo_1),
    `count, highest possible change`     = paired_test(w$unk_lo_0,  w$unk_hi_1),
    `share pp, reported in both years`   = paired_test(w$sh_rep_0,  w$sh_rep_1),
    `share pp, * at midpoint`            = paired_test(w$sh_mid_0,  w$sh_mid_1),
    `share pp, lowest possible change`   = paired_test(w$sh_hi_0,   w$sh_lo_1),
    `share pp, highest possible change`  = paired_test(w$sh_lo_0,   w$sh_hi_1),
    .id = "measure") %>%
    mutate(pair = pair_lab(p), .before = 1)
})
cat("\n--- Unknown FPL: paired county comparisons (change = later - earlier; two-sided) ---\n")
print(unk_paired %>% mutate(across(where(is.numeric), ~ round(.x, 4))), n = Inf, width = Inf)
cat("County-level p-values treat counties as independent; exposure varies by STATE, so\n",
    "rely on the state-clustered / randomization-inference results in Part B for inference.\n")

# Reportable <-> suppressed flips
unk_trans <- map_dfr(unk_pairs, function(p) {
  pair_join(p) %>%
    count(from = status_0, to = status_1, name = "counties") %>%
    mutate(pair = pair_lab(p), .before = 1)
})
cat("\n--- Unknown FPL: reporting status transitions (rows = earlier year) ---\n")
print(unk_trans, n = Inf)

unk_flip <- map_dfr(unk_pairs, function(p) {
  w <- pair_join(p)
  r2s <- w$status_0 == "reported"       & w$status_1 == "suppressed (*)"
  s2r <- w$status_0 == "suppressed (*)" & w$status_1 == "reported"
  tibble(pair = pair_lab(p),
         reported_to_suppressed = sum(r2s),
         median_prior_count     = median(w$unk_0[r2s]),
         suppressed_to_reported = sum(s2r),
         median_new_count       = median(w$unk_1[s2r]),
         p_flip_sign = if (sum(r2s) + sum(s2r) > 0)
           binom.test(sum(r2s), sum(r2s) + sum(s2r), 0.5)$p.value else NA_real_)
})
cat("\n--- Flips: reported -> '*' vs '*' -> reported (sign test of equal flows) ---\n")
print(unk_flip, n = Inf, width = Inf)

# By tercile of state exposure (same terciles as Table 1)
st_terc <- expo_post %>%
  filter(state %in% unique(cty$state)) %>%
  mutate(tercile = factor(ntile(expo_post, 3), levels = 1:3,
                          labels = c("Low exposure", "Middle", "High exposure")))
unk_by_terc <- unk %>%
  inner_join(st_terc, by = "state") %>%
  group_by(tercile, year) %>%
  summarise(pct_unknown      = 100 * sum(unk_mid[!is.na(unk_mid)]) / sum(total[!is.na(unk_mid)]),
            share_suppressed = mean(unk_star), .groups = "drop") %>%
  pivot_wider(names_from = year, values_from = c(pct_unknown, share_suppressed))
cat("\n--- Unknown as % of county selections, and share of counties with '*', by exposure tercile ---\n")
print(unk_by_terc, width = Inf)

# ---- Part B: does the change in unknown track exposure? --------------------------
# Slope of county change in unknown share (pp) on state exposure (per +100 FPL points),
# state-clustered SE plus randomization inference. POSITIVE slope in 2025->26 is the
# relabeling signature; earlier pairs serve as placebos.
grad_df <- function(y0, y1, v0, v1) {
  a <- unk %>% filter(year == y0) %>% select(fips, state, x0 = all_of(v0))
  b <- unk %>% filter(year == y1) %>% select(fips, x1 = all_of(v1))
  inner_join(a, b, by = "fips") %>%
    transmute(fips, state, dln = x1 - x0) %>%      # "dln" = name ri_slope() expects
    inner_join(expo_post, by = "state") %>%
    filter(is.finite(dln), !is.na(expo_post))
}
grad_specs <- tribble(
  ~label,                               ~v0,      ~v1,
  "share pp, reported in both years",   "sh_rep", "sh_rep",
  "share pp, * at midpoint",            "sh_mid", "sh_mid",
  "share pp, lowest possible change",   "sh_hi",  "sh_lo",
  "share pp, highest possible change",  "sh_lo",  "sh_hi")

unk_grad <- map_dfr(unk_pairs, function(p) {
  pmap_dfr(grad_specs, function(label, v0, v1) {
    g  <- grad_df(p[1], p[2], v0, v1)
    m  <- feols(dln ~ expo_post, data = g, cluster = ~state)
    ct <- coeftable(m)
    tibble(pair = pair_lab(p), measure = label,
           counties = nrow(g), states = n_distinct(g$state),
           slope_per_100fpl = ct["expo_post", 1], se = ct["expo_post", 2],
           p_cluster = ct["expo_post", 4],
           p_ri = ri_slope(g, expo_post_v)$p_ri)
  })
})
cat("\n--- Gradient of change in unknown share on state exposure ---\n")
print(unk_grad %>% mutate(across(where(is.numeric), ~ round(.x, 4))), n = Inf, width = Inf)

# ---- Export the gradient table as .rtf -----------------------------------------
fmt_p <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
unk_grad_gt <- unk_grad %>%
  transmute(Pair     = pair,
            Measure  = measure,
            Counties = format(counties, big.mark = ","),
            States   = states,
            `Slope (pp per +100 FPL pts)` = sprintf("%+.3f", slope_per_100fpl),
            SE       = sprintf("%.3f", se),
            `p (state-clustered)`         = fmt_p(p_cluster),
            `p (randomization inference)` = fmt_p(p_ri)) %>%
  gt(groupname_col = "Pair") %>%
  tab_header(title = "Change in Other/Unknown FPL share on state exposure, by year pair") %>%
  tab_source_note("Slope of each county's change in unknown share (pp of county selections) on state exposure. Positive 2025 vs 2026 slopes would indicate relabeling. * cells set to 1 to (smallest reportable count - 1); 'lowest'/'highest' apply the extreme to every suppressed cell.")
gtsave(unk_grad_gt, "output/unknown_exposure_gradient.rtf")

# Event study for the unknown share (exposure fixed at 2025 benchmark, ref = 2025)
unk_es <- feols(sh_mid ~ i(year, expo_pre, ref = ref_year) | fips + year,
                data = unk %>% inner_join(expo_fixed, by = "state") %>% filter(is.finite(sh_mid)),
                cluster = ~state)
etable(unk_es, signif.code = c("***" = 0.001, "**" = 0.01, "*" = 0.05))

# ---- Part C: triple difference on unknown and on >400% + unknown ----------------
# Same design as Table 2 column (1), with the "above" band swapped.
bands2 <- cty %>%
  filter(year %in% c(ref_year, event_year)) %>%
  inner_join(unk %>% select(fips, year, unk_mid), by = c("fips", "year")) %>%
  inner_join(expo_post, by = "state") %>%
  transmute(fips, state, year, expo_post, total,
            post       = as.integer(year >= event_year),
            ref        = b_300_400,
            gt400      = b_gt400,
            unk_strict = b_unk,                    # drops "*" cells
            unk_mid    = unk_mid,                  # "*" at midpoint
            cmb        = b_gt400 + unk_mid)        # >400% plus unknown

ddd <- function(hi_col) {
  bands2 %>%
    select(fips, state, year, expo_post, post, ref, hi = all_of(hi_col)) %>%
    pivot_longer(c(ref, hi), names_to = "g", values_to = "n") %>%
    mutate(above = as.integer(g == "hi"),
           ln_n  = if_else(n > 0, log(n), NA_real_),
           cb = paste(fips, g), cy = paste(fips, year), by_ = paste(g, year)) %>%
    filter(!is.na(ln_n)) %>%
    feols(ln_n ~ I(expo_post * above * post) | cb + cy + by_, data = ., cluster = ~state)
}
ddd_ri <- function(hi_col) {
  w <- bands2 %>%
    select(fips, state, year, ref, hi = all_of(hi_col)) %>%
    mutate(across(c(ref, hi), ~ if_else(.x > 0, log(.x), NA_real_))) %>%
    pivot_wider(names_from = year, values_from = c(ref, hi)) %>%
    drop_na()
  ri_slope(tibble(fips = w$fips, state = w$state,
                  dln = (w[[paste0("hi_",  event_year)]] - w[[paste0("hi_",  ref_year)]]) -
                    (w[[paste0("ref_", event_year)]] - w[[paste0("ref_", ref_year)]])),
           expo_post_v)
}
ddd_specs  <- c(`>400%` = "gt400", `Unknown (drop *)` = "unk_strict",
                `Unknown (* = midpoint)` = "unk_mid", `>400% + Unknown` = "cmb")
ddd_models <- map(ddd_specs, ddd)
etable(ddd_models, signif.code = c("***" = 0.001, "**" = 0.01, "*" = 0.05))

unk_ddd <- imap_dfr(ddd_models, ~ fx_row(.x) %>% mutate(spec = .y, .before = 1)) %>%
  left_join(imap_dfr(ddd_specs, ~ ddd_ri(.x) %>% mutate(spec = .y)) %>% select(spec, p_ri),
            by = "spec") %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))
cat("\n--- Triple difference (exposure x above x post), log points per +100 FPL points ---\n")
print(as.data.frame(unk_ddd))

# Levels check: does the >400% share fall by about what the unknown share gains?
shr <- bands2 %>%
  filter(total > 0) %>%
  mutate(s_unk = 100 * unk_mid / total, s_gt400 = 100 * gt400 / total)
etable(feols(c(s_unk, s_gt400) ~ I(expo_post * post) | fips + year, data = shr, cluster = ~state),
       signif.code = c("***" = 0.001, "**" = 0.01, "*" = 0.05))

write_csv(unk_paired, "output/unknown_paired_tests.csv")
write_csv(unk_trans,  "output/unknown_status_transitions.csv")
write_csv(unk_flip,   "output/unknown_flips.csv")
write_csv(unk_grad,   "output/unknown_exposure_gradient.csv")
write_csv(unk_ddd,    "output/unknown_triple_difference.csv")

# HOW TO READ:
#  * Relabeling signature: positive 2025->26 gradient in unknown share, unknown DDD > 0,
#    >400% + Unknown DDD closer to zero than the >400% DDD, and total selections flat.
#  * No relabeling: unknown gradient ~ 0 (and flat in 2022-24 placebos), combined DDD ~ >400% DDD.
#  * If unknown FALLS with exposure, relabeling into unknown is not the story; see caveat in
#    the write-up about stale-income carryforward (biases beta toward zero).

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

# (8) Alternative comparison band: >400% vs 250-300%. This band sits away from both
# reclassification at the cliff and any contamination of the 300-400% band, and the
# county-by-year effects (cy) absorb state-level shocks that line up with exposure.
# Exposure uses the 2025 premium (expo_pre), matching row (3).
alt8 <- sel %>% filter(band %in% c("b_250_300", "b_gt400"), !is.na(ln_n), !is.na(expo_post))
m8 <- feols(ln_n ~ I(expo_pre * above * post) | cb + cy + by_, data = alt8, cluster = ~state)   # 2025 (lagged) premium exposure, as in (3)

table2 <- etable(m1, m2, m3, m4, m5, m6, m7, m8,
                 signif.code = c("***" = 0.001, "**" = 0.01, "*" = 0.05),
                 headers = c("(1)", "(2) wtd", "(3) 2025 prem", "(4) >400", "(5) 300-400", "(6) plc", "(7) plc", "(8) alt band"))

tab2_t <- bind_rows(
  `(1) >400 vs 300-400, 2026 exposure` = fx_row(m1),
  `(2) weighted by 2025 selections`    = fx_row(m2),
  `(3) 2025 (lagged) premium exposure` = fx_row(m3),
  `(4) >400 band alone`                = fx_row(m4),
  `(5) 300-400 band alone`             = fx_row(m5),
  `(6) placebo 300-400 vs 250-300`     = fx_row(m6),
  `(7) placebo 250-300 vs 200-250`     = fx_row(m7),
  `(8) >400 vs 250-300, 2025 premium`  = fx_row(m8),
  .id = "spec")

tab2_ri <- bind_rows(
  `(1) >400 vs 300-400, 2026 exposure` = ri_slope(two_period("b_gt400", "b_300_400"), expo_post_v),
  `(3) 2025 (lagged) premium exposure` = ri_slope(two_period("b_gt400", "b_300_400"), expo_pre_v),
  `(4) >400 band alone`                = ri_slope(two_period("b_gt400"),               expo_post_v),
  `(5) 300-400 band alone`             = ri_slope(two_period("b_300_400"),             expo_post_v),
  `(6) placebo 300-400 vs 250-300`     = ri_slope(two_period("b_300_400", "b_250_300"), expo_post_v),
  `(7) placebo 250-300 vs 200-250`     = ri_slope(two_period("b_250_300", "b_200_250"), expo_post_v),
  `(8) >400 vs 250-300, 2025 premium`  = ri_slope(two_period("b_gt400", "b_250_300"),   expo_pre_v),
  .id = "spec")

tab2 <- tab2_t %>% left_join(tab2_ri %>% select(spec, p_ri), by = "spec") %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))
print(as.data.frame(tab2))

# ---- Table 2 for the paper: formatted layout, exported as .rtf ----------------
# Counties = counties in each model's estimation sample (same samples as the RI tests).
n_cty <- function(a, b = NULL, wtd = FALSE) {
  w <- two_period(a, b)
  if (wtd) w <- w %>% inner_join(w25 %>% filter(!is.na(w25)), by = "fips")
  nrow(w)
}
n_c <- c(n_cty("b_gt400", "b_300_400"),
         n_cty("b_gt400", "b_300_400", wtd = TRUE),
         n_cty("b_gt400", "b_300_400"),
         n_cty("b_gt400"),
         n_cty("b_300_400"),
         n_cty("b_300_400", "b_250_300"),
         n_cty("b_250_300", "b_200_250"),
         n_cty("b_gt400", "b_250_300"))

t2_row <- function(i, label) {
  fx <- tab2_t[i, ]
  tibble(Model       = label,
         `Coef. (SE)` = sprintf("%+.3f%s (%.3f)", fx$coef, ifelse(fx$p_t < 0.05, "*", ""), fx$se),
         `95% C.I.`   = sprintf("(%.3f, %.3f)", fx$ci_lo, fx$ci_hi),
         Counties     = format(n_c[i], big.mark = ","))
}
t2_hdr <- function(x) tibble(Model = x, `Coef. (SE)` = "", `95% C.I.` = "", Counties = "")

tab2_fmt <- bind_rows(
  t2_hdr("Primary Comparison"),
  t2_row(1, "(1) >400% vs. 300\u2013400%, unweighted (2026 premium)"),
  t2_row(2, "(2) Same, weighted by 2025 selections"),
  t2_row(3, "(3) Same, using the 2025 premium for exposure"),
  t2_hdr("Main Estimation Built"),
  t2_row(4, "(4) > 400% band alone"),
  t2_row(5, "(5) 300\u2013400% band alone"),
  t2_hdr("Placebo Comparisons (Null Coef. Expected)"),
  t2_row(6, "(6) 300\u2013400% vs. 250\u2013300%"),
  t2_row(7, "(7) 250\u2013300% vs. 200\u2013250%"),
  t2_hdr("Alternative Comparison Band (Away from the Cliff)"),
  t2_row(8, "(8) >400% vs. 250\u2013300%, using the 2025 premium for exposure"))
print(as.data.frame(tab2_fmt))
write_csv(tab2_fmt, "output/table2_formatted.csv")

tab2_gt <- tab2_fmt %>%
  gt() %>%
  tab_header(title = sprintf(
    "Table 2. Triple diff-in-diff estimates in %d HealthCare.gov states, 2025\u20132026 (per +100 FPL points of exposure)",
    n_distinct(cty$state))) %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_body(rows = which(tab2_fmt$`Coef. (SE)` == "")))
gtsave(tab2_gt, "output/tab2.rtf")

# Report: coefficient (SE); stars from p_t; mention p_ri in the text or a note.

# ------------------------------------------------------------------------------
# 4b. SUPPRESSION BOUNDS  (appendix table; reported alongside the main estimates)
#
#     CMS rule (2026 PUF FAQs, county-level file): values of 1-10 are suppressed to
#     "*", and complementary cells are ALSO suppressed so users cannot back out a
#     1-10 value. So a "*" can hide a value ABOVE 10, and 10 is not a strict upper
#     bound. The main estimates drop any county whose >400% or comparison-band cell is
#     "*" in 2025 or 2026. Here the model is re-estimated with each "*" filled in.
#
#     Two sets of fills:
#       (i)  global range 1..10 (the primary rule): lo / hi / mid / adverse / favorable
#       (ii) county-residual bounds: the bands partition the county total, so
#            total - (sum of reported bands) = sum of that county's suppressed cells (R).
#            With k suppressed cells, each is between 1 and R-(k-1); if k = 1 it equals R.
#            This also covers complementary cells. Scenarios r_even / r_adverse /
#            r_favorable use these county-specific bounds and are jointly feasible.
#
#     Scenarios:
#       drop       main estimate (suppressed cells dropped) -- must reproduce rows (3), (8)
#       lo/hi/mid  every "*" at 1 / 10 / 5.5 (hi is NOT a strict bound; see above)
#       adverse    ">400%" "*" low in 2025, high in 2026; comparison band the reverse
#                  (pushes the relative decline toward zero); favorable = the opposite
#       r_*        same ideas using the county-residual bounds
#     Adverse/favorable are extreme-assignment sensitivity checks, not sharp bounds on
#     beta: which counties' cells flip is what matters for the slope.
# ------------------------------------------------------------------------------
band_cols <- c("b_200_250", "b_250_300", "b_300_400", "b_gt400", "b_unk")
min_rep_by_band <- map_dbl(band_cols, ~ min(cty[[.x]][!is.na(cty[[.x]]) & cty[[.x]] > 0]))
names(min_rep_by_band) <- band_cols
cat("\nSmallest positive reported cell, by band:\n"); print(min_rep_by_band)
supp_hi_all <- 10                                           # CMS-stated rule (primary suppression)
cat(sprintf("Inferred maximum hidden value: %.0f (CMS-stated rule: %.0f)\n",
            min(min_rep_by_band) - 1, supp_hi_all))
cat(sprintf("'*' treated as %.0f..%.0f in the global-range scenarios\n", supp_lo, supp_hi_all))

# ---- County-residual bounds -------------------------------------------------------
part_cols  <- c("b_lt100", "b_100_150", "b_150_200", "b_200_250", "b_250_300", "b_300_400", "b_gt400", "b_unk")
part_flags <- c("s_lt100", "s_100_150", "s_150_200", "s_200_250", "s_250_300", "s_300_400", "s_gt400", "s_unk")
vals <- as.matrix(cty[part_cols]); flg <- as.matrix(cty[part_flags])
k_s      <- rowSums(flg)                                    # suppressed cells per county-year
rsum     <- rowSums(ifelse(flg, NA_real_, vals), na.rm = TRUE)
complete <- rowSums(is.na(vals) & !flg) == 0                # every cell is a number or a "*"
R_s      <- cty$total - rsum                                # sum of the suppressed cells
cty$res_k  <- k_s
cty$res_R  <- R_s
cty$res_ok <- complete & !is.na(R_s) & (k_s == 0 | R_s >= k_s)
cty$res_lo <- ifelse(cty$res_ok & k_s >= 1, ifelse(k_s == 1, R_s, supp_lo), NA_real_)
cty$res_hi <- ifelse(cty$res_ok & k_s >= 1, R_s - (k_s - 1), NA_real_)

# Validity check: with nothing suppressed, the bands must add up to the county total
chk_rows <- k_s == 0 & complete & !is.na(cty$total)
pct_sum_ok <- 100 * mean(rsum[chk_rows] == cty$total[chk_rows])
cat(sprintf("Partition check: reported bands sum to the total in %.1f%% of %d county-years with no '*'\n",
            pct_sum_ok, sum(chk_rows)))
if (pct_sum_ok < 99) warning("Bands do not sum to the total; residual bounds are NOT valid. Inspect before using r_* rows.")
res_diag <- cty %>%
  filter(year %in% c(ref_year, event_year), res_k > 0) %>%
  summarise(county_years_with_star   = n(),
            share_usable_residual    = mean(res_ok),
            exactly_one_star_exact   = sum(res_k == 1 & res_ok),
            median_stars_per_row     = median(res_k),
            share_resid_allows_gt10  = mean(res_hi > supp_hi_all, na.rm = TRUE))
cat("County-year residual diagnostics (2025 and 2026):\n"); print(res_diag, width = Inf)
cat("Suppressed cells in 2025/2026, by band:\n")
print(cty %>% filter(year %in% c(ref_year, event_year)) %>%
        group_by(year) %>% summarise(across(starts_with("s_"), sum)))

# County size groups and weights (2025 total plan selections) for the diagnostics below
size_tbl <- cty %>%
  filter(year == ref_year) %>%
  transmute(fips, wt = total,
            size_grp = factor(ntile(total, 3),
                              labels = c("Small counties", "Medium counties", "Large counties")))

fill_val <- function(role, yr, scen, lo, hi, even) {
  switch(scen,
         drop      = rep(NA_real_, length(yr)),
         lo        = lo,
         hi        = hi,
         mid       = (lo + hi) / 2,
         even      = even,
         adverse   = if (role == "hi") ifelse(yr == ref_year, lo, hi) else ifelse(yr == ref_year, hi, lo),
         favorable = if (role == "hi") ifelse(yr == ref_year, hi, lo) else ifelse(yr == ref_year, lo, hi))
}

supp_est <- function(ref_band, expo_col, expo_vec, scen, wtd = FALSE, size = NULL, within = FALSE) {
  s_ref    <- sub("^b_", "s_", ref_band)
  use_res  <- startsWith(scen, "r_")                  # county-residual bounds vs global 1..10
  scen_b   <- sub("^r_", "", scen)
  mid_glob <- (supp_lo + supp_hi_all) / 2
  d <- cty %>%
    filter(year %in% c(ref_year, event_year)) %>%
    left_join(expo_fixed, by = "state") %>%
    left_join(expo_post,  by = "state") %>%
    filter(!is.na(expo_post)) %>%
    mutate(post   = as.integer(year >= event_year),
           lo_v   = if (use_res) coalesce(res_lo, supp_lo)      else supp_lo,
           hi_v   = if (use_res) coalesce(res_hi, supp_hi_all)  else supp_hi_all,
           even_v = if (use_res) coalesce(res_R / res_k, mid_glob) else mid_glob,
           hi_n   = if_else(s_gt400,        fill_val("hi",  year, scen_b, lo_v, hi_v, even_v), b_gt400),
           ref_n  = if_else(.data[[s_ref]], fill_val("ref", year, scen_b, lo_v, hi_v, even_v), .data[[ref_band]]))
  d <- d %>% left_join(size_tbl, by = "fips")
  if (!is.null(size)) d <- d %>% filter(size_grp == size)
  if (within) d <- d %>% left_join(cexp %>% select(fips, ra, expo_c), by = "fips") %>%   # county exposure (section 4c)
    filter(!is.na(expo_c))
  n_supp <- sum(d$s_gt400) + sum(d[[s_ref]])
  
  long_d <- d %>%
    select(fips, state, year, post, wt, expo = all_of(expo_col), hi_n, ref_n) %>%
    pivot_longer(c(ref_n, hi_n), names_to = "g", values_to = "n") %>%
    mutate(above = as.integer(g == "hi_n"),
           ln_n  = if_else(n > 0, log(n), NA_real_),
           cb = paste(fips, g), cy = paste(fips, year), by_ = paste(g, year),
           sby = paste(state, g, year)) %>%                            # state x band x year (within-state design)
    filter(!is.na(ln_n))
  fml <- as.formula(paste0("ln_n ~ I(expo * above * post) | cb + cy + ", if (within) "sby" else "by_"))
  m <- feols(fml, data = long_d, weights = if (wtd) ~wt else NULL, cluster = ~state)
  
  w <- long_d %>% select(fips, state, year, g, ln_n) %>%
    pivot_wider(names_from = c(g, year), values_from = ln_n) %>% drop_na()
  dln <- (w[[paste0("hi_n_",  event_year)]] - w[[paste0("hi_n_",  ref_year)]]) -
    (w[[paste0("ref_n_", event_year)]] - w[[paste0("ref_n_", ref_year)]])
  p_ri_val <- if (wtd) NA_real_ else if (within) {                  # RI is unweighted
    ri_within(tibble(fips = w$fips, state = w$state, dln = dln) %>%
                inner_join(d %>% distinct(fips, ra, expo_c), by = "fips"))$p_ri
  } else ri_slope(tibble(state = w$state, dln = dln), expo_vec)$p_ri
  
  fx_row(m) %>% mutate(counties = nrow(w), suppressed_cells = n_supp, p_ri = p_ri_val)
}

scen_tbl <- tribble(
  ~scen,         ~label,
  "drop",        "Suppressed cells dropped (main estimate)",
  "lo",          sprintf("All suppressed cells at CMS minimum (%.0f)", supp_lo),
  "hi",          sprintf("All suppressed cells at CMS maximum (%.0f; not a strict bound)", supp_hi_all),
  "mid",         "All suppressed cells at midpoint of 1\u201310",
  "adverse",     "Adverse, 1\u201310 range: >400% low in 2025 / high in 2026, comparison band reversed",
  "favorable",   "Favorable, 1\u201310 range: >400% high in 2025 / low in 2026, comparison band reversed",
  "r_even",      "County-residual: suppressed cells split the county's unexplained remainder equally",
  "r_adverse",   "County-residual bounds, adverse (>400% low in 2025 / high in 2026, comparison reversed)",
  "r_favorable", "County-residual bounds, favorable (opposite assignment)")

run_scen <- function(spec_label, ref_band) {
  map_dfr(scen_tbl$scen, function(sc)
    supp_est(ref_band, "expo_pre", expo_pre_v, sc) %>% mutate(scen = sc)) %>%
    mutate(spec = spec_label, .before = 1)
}
supp_bounds <- bind_rows(
  run_scen("(3) >400% vs. 300\u2013400%, 2025 premium (primary)",  "b_300_400"),
  run_scen("(8) >400% vs. 250\u2013300%, 2025 premium (alt. band)", "b_250_300")) %>%
  left_join(scen_tbl, by = "scen")

# Built-in check: the "drop" rows must reproduce Table 2 rows (3) and (8)
chk <- supp_bounds %>% filter(scen == "drop") %>% pull(coef)
cat(sprintf("Check: 'drop' reproduces row (3): %s | row (8): %s\n",
            isTRUE(all.equal(chk[1], fx_row(m3)$coef)), isTRUE(all.equal(chk[2], fx_row(m8)$coef))))

supp_fmt <- supp_bounds %>%
  transmute(spec,
            Scenario = label,
            `Coef. (SE)` = sprintf("%+.3f%s (%.3f)", coef, ifelse(p_t < 0.05, "*", ""), se),
            `95% C.I.`   = sprintf("(%.3f, %.3f)", ci_lo, ci_hi),
            Counties     = format(counties, big.mark = ","),
            `Suppressed cells filled` = ifelse(scen == "drop", "0 (dropped)", format(suppressed_cells, big.mark = ",")),
            `p (RI)`     = sprintf("%.3f", p_ri))
print(as.data.frame(supp_fmt))
write_csv(supp_fmt, "output/suppression_bounds.csv")

supp_gt <- supp_fmt %>%
  gt(groupname_col = "spec") %>%
  tab_header(title = "Appendix Table. Primary estimates under suppression bounds (per +100 FPL points of exposure)") %>%
  tab_source_note(paste0(
    "CMS suppresses county-level values of 1\u201310 as '*' and also suppresses complementary cells, so a suppressed cell can exceed 10. ",
    "'CMS minimum/maximum/midpoint' and the first adverse/favorable rows fill every '*' using the 1\u201310 range; the maximum is therefore not a strict bound. ",
    "'County-residual' rows bound each suppressed cell using the county total minus its reported income bands. ",
    "* p < 0.05 (state-clustered). RI = randomization-inference p-value."))
gtsave(supp_gt, "output/tab_suppression_bounds.rtf")

# ---- 4b-i. Which counties are suppressed? Pattern of ">400%" "*" across 2025 and 2026 ----
# "Reported 2025, suppressed 2026" = the cell fell to 10 or fewer (a real, informative drop);
# "Suppressed both years" = small counties where filling a constant forces a zero change.
sup_pat <- cty %>%
  filter(year %in% c(ref_year, event_year)) %>%
  select(fips, state, year, b_gt400, s_gt400) %>%
  pivot_wider(names_from = year, values_from = c(b_gt400, s_gt400)) %>%
  mutate(b25 = .data[[paste0("b_gt400_", ref_year)]],
         s25 = .data[[paste0("s_gt400_", ref_year)]],
         s26 = .data[[paste0("s_gt400_", event_year)]]) %>%
  inner_join(st_terc %>% select(state, tercile), by = "state") %>%
  inner_join(size_tbl %>% select(fips, size_grp), by = "fips") %>%
  mutate(pattern = case_when(
    !s25 & !s26 ~ "Reported both years",
    s25 & s26   ~ "Suppressed both years",
    !s25 & s26  ~ "Reported 2025, suppressed 2026",
    TRUE        ~ "Suppressed 2025, reported 2026"))

pat_all <- sup_pat %>% count(pattern) %>% mutate(share_pct = round(100 * n / sum(n), 1))
pat_by  <- bind_rows(
  sup_pat %>% count(group = as.character(tercile),  pattern) %>% mutate(by = "State exposure tercile"),
  sup_pat %>% count(group = as.character(size_grp), pattern) %>% mutate(by = "County size tercile (2025 selections)")) %>%
  group_by(by, group) %>% mutate(share_pct = round(100 * n / sum(n), 1)) %>% ungroup()
flip_info <- sup_pat %>% filter(pattern == "Reported 2025, suppressed 2026") %>%
  summarise(counties = n(), median_2025_count = median(b25), share_2025_count_above_20 = mean(b25 > 20))
cat("\n--- >400% suppression pattern, 2025 vs 2026 ---\n"); print(pat_all)
cat("\nBy exposure tercile / county size:\n"); print(pat_by, n = Inf)
cat("\nCounties that went from reported (2025) to '*' (2026): size of the prior count\n"); print(flip_info)
write_csv(pat_by, "output/suppression_pattern.csv")

# ---- 4b-ii. Weighted and county-size estimates under three fills ------------------------
# If the estimate is clearly negative among medium/large counties and when weighting by
# size, the loss of significance above comes from tiny counties. If it is near zero
# everywhere once suppressed counties are included, the headline is fragile.
diag_variants <- tribble(
  ~variant,                                           ~wtd,  ~size,
  "Weighted by 2025 county selections",               TRUE,  NA_character_,
  "Small counties (bottom third by 2025 selections)", FALSE, "Small counties",
  "Medium counties (middle third)",                   FALSE, "Medium counties",
  "Large counties (top third)",                       FALSE, "Large counties")
diag_scens <- c(drop = "Suppressed cells dropped",
                mid  = "* at midpoint of 1\u201310",
                r_even = "* split from county residual")
na_row <- tibble(coef = NA_real_, se = NA_real_, p_t = NA_real_, ci_lo = NA_real_, ci_hi = NA_real_,
                 counties = NA_integer_, suppressed_cells = NA_integer_, p_ri = NA_real_)
run_diag <- function(spec_label, ref_band) {
  pmap_dfr(diag_variants, function(variant, wtd, size) {
    imap_dfr(diag_scens, function(lab, sc) {
      r <- tryCatch(supp_est(ref_band, "expo_pre", expo_pre_v, sc, wtd = wtd,
                             size = if (is.na(size)) NULL else size),
                    error = function(e) na_row)
      r %>% mutate(scen = lab, variant = variant)
    })
  }) %>% mutate(spec = spec_label, .before = 1)
}
supp_diag <- bind_rows(
  run_diag("(3) >400% vs. 300\u2013400%, 2025 premium (primary)",  "b_300_400"),
  run_diag("(8) >400% vs. 250\u2013300%, 2025 premium (alt. band)", "b_250_300"))

supp_diag_fmt <- supp_diag %>%
  transmute(spec, Sample = variant, Scenario = scen,
            `Coef. (SE)` = sprintf("%+.3f%s (%.3f)", coef, ifelse(!is.na(p_t) & p_t < 0.05, "*", ""), se),
            `95% C.I.`   = sprintf("(%.3f, %.3f)", ci_lo, ci_hi),
            Counties     = format(counties, big.mark = ","),
            `Suppressed cells filled` = ifelse(Scenario == "Suppressed cells dropped", "0 (dropped)",
                                               format(suppressed_cells, big.mark = ",")),
            `p (RI)`     = ifelse(is.na(p_ri), "n/a", sprintf("%.3f", p_ri)))
print(as.data.frame(supp_diag_fmt))
write_csv(supp_diag_fmt, "output/suppression_diagnostics.csv")
supp_diag_gt <- supp_diag_fmt %>%
  gt(groupname_col = "spec") %>%
  tab_header(title = "Appendix Table. Suppression diagnostics: weighted and county-size estimates") %>%
  tab_source_note(paste0(
    "Size groups are terciles of 2025 plan selections. Weighted rows use 2025 county selections as weights; randomization-inference p-values are unweighted and not reported (n/a) for weighted rows. ",
    "* p < 0.05 (state-clustered)."))
gtsave(supp_diag_gt, "output/tab_suppression_diagnostics.rtf")

# ------------------------------------------------------------------------------
# 4c. COUNTY-LEVEL (RATING-AREA) EXPOSURE, 2025 (LAGGED) BENCHMARK
#
#     Replaces the state-average benchmark with a county-level, age-specific
#     benchmark built by build_county_benchmarks.R (rating-area second-lowest-cost
#     silver premium, PY2025). Exposure width is computed exactly as before:
#       width = max(benchmark * 12 / cap_rate / FPL * 100 - 400, 0) / 100
#     using the 2025 premium and the 2025 FPL guideline in fpl_single.
#
#     With exposure varying inside states, state-by-band-by-year effects can be added.
#     Those absorb anything that hits the >400% band differently in a whole state
#     (state policy, state-level price responses), so the estimate comes only from
#     within-state differences in the width of the cliff band.
#
#     Rows per comparison band:
#       state-level exposure, same county sample   (what the main spec gives on this sample)
#       county-level exposure                      (between + within states)
#       county-level exposure, within-state only   (adds state x band x year effects)
#       same, SEs clustered by rating area
#     Inference for the within-state estimate also uses a permutation test that shuffles
#     rating-area exposures within each state.
# ------------------------------------------------------------------------------
bench_age     <- 40                     # age of the benchmark enrollee
bench_measure <- "slcsp_total"          # or "slcsp_ehb"
cbm <- read_csv(file.path(data_dir, "county_benchmarks_2025.csv"),
                col_types = cols(fips = col_character(), state = col_character(),
                                 rating_area = col_character(), .default = col_double()),
                show_col_types = FALSE)
fpl_ref <- fpl_single[[as.character(ref_year)]]
cexp <- cbm %>%
  filter(age == bench_age, !is.na(.data[[bench_measure]])) %>%
  transmute(fips,
            ra     = if_else(is.na(rating_area), paste(state, fips), paste(state, rating_area)),   # county is its own unit if no rating area
            bp_c   = .data[[bench_measure]],
            expo_c = pmax(bp_c * 12 / cap_rate / fpl_ref * 100 - 400, 0) / 100)
cat(sprintf("\nCounty exposure available for %d of %d counties in the analysis sample\n",
            n_distinct(cexp$fips[cexp$fips %in% cty$fips]), n_distinct(cty$fips)))

# How much of the variation is within states?
vd <- cexp %>% mutate(state = substr(ra, 1, 2)) %>% group_by(state) %>%
  mutate(within = expo_c - mean(expo_c)) %>% ungroup()
cat(sprintf("Exposure (per +100 FPL points): SD across counties %.3f; SD within states %.3f (%.0f%% of variance is within-state)\n",
            sd(vd$expo_c), sd(vd$within), 100 * var(vd$within) / var(vd$expo_c)))

# Does the county benchmark line up with the state benchmark file? (county-selection weighted)
w_chk <- cty %>% filter(year == ref_year) %>% select(fips, state, total) %>%
  inner_join(cexp, by = "fips") %>% inner_join(expo_fixed, by = "state") %>%
  group_by(state) %>%
  summarise(county_wtd_expo = weighted.mean(expo_c, total, na.rm = TRUE), state_expo = first(expo_pre), .groups = "drop")
cat(sprintf("State-level check: correlation of selection-weighted county exposure with the state exposure used so far = %.2f\n",
            cor(w_chk$county_wtd_expo, w_chk$state_expo)))
print(w_chk %>% mutate(across(where(is.numeric), ~ round(.x, 2))), n = Inf)

datc <- dat %>% inner_join(cexp, by = "fips") %>% mutate(sby = paste(state, band, year))

# Randomization inference within states: shuffle rating-area exposures among the
# rating areas of the same state, and recompute the within-state slope of the
# county double difference on exposure.
ri_within <- function(df, B = B_ri) {
  # exposure can differ slightly between counties of one rating area (plan availability), so the
  # permutation test works with the rating-area mean exposure
  ras  <- df %>% group_by(state, ra) %>% summarise(expo_c = mean(expo_c), .groups = "drop")
  idx  <- match(df$ra, ras$ra)
  st_g <- split(seq_len(nrow(ras)), ras$state)
  g    <- as.integer(factor(df$state)); ng <- tabulate(g)
  dm   <- function(x) x - (rowsum(x, g)[, 1] / ng)[g]
  ydm  <- dm(df$dln)
  slope <- function(e) { xdm <- dm(e[idx]); sum(xdm * ydm) / sum(xdm^2) }
  obs  <- slope(ras$expo_c)
  perm <- replicate(B, { e <- ras$expo_c
  for (ix in st_g) if (length(ix) > 1) e[ix] <- e[ix][sample.int(length(ix))]
  slope(e) })
  tibble(coef_ri = obs, p_ri = mean(abs(perm) >= abs(obs) - 1e-12))
}

run_c <- function(ref_b, label) {
  d <- datc %>%
    filter(year %in% c(ref_year, event_year), band %in% c(ref_b, "b_gt400"),
           !is.na(ln_n), !is.na(expo_pre))
  keep_f <- d %>% count(fips) %>% filter(n == 4) %>% pull(fips)      # counties with all four cells
  d <- d %>% filter(fips %in% keep_f)
  # SD of the exposure variable each model uses (exposure is in units of 100 FPL points)
  u <- d %>% distinct(fips, state, expo_pre, expo_c)
  sd_within <- sd(u$expo_c - ave(u$expo_c, u$state))
  sds <- c(sd(u$expo_pre), sd(u$expo_c), sd_within, sd_within)
  mods <- list(
    `State-level exposure, same counties`            = feols(ln_n ~ I(expo_pre * above * post) | cb + cy + by_,  data = d, cluster = ~state),
    `County-level exposure`                          = feols(ln_n ~ I(expo_c   * above * post) | cb + cy + by_,  data = d, cluster = ~state),
    `County-level exposure, within-state only`       = feols(ln_n ~ I(expo_c   * above * post) | cb + cy + sby,  data = d, cluster = ~state),
    `Within-state only, clustered by rating area`    = feols(ln_n ~ I(expo_c   * above * post) | cb + cy + sby,  data = d, cluster = ~ra))
  dl <- two_period("b_gt400", ref_b) %>% filter(fips %in% keep_f) %>%
    inner_join(cexp %>% select(fips, ra, expo_c), by = "fips")
  ri <- ri_within(dl)
  imap_dfr(mods, function(m, nm) {
    k <- match(nm, names(mods))
    fx_row(m) %>% mutate(model = nm, group = label, sd_used = sds[k],
                         eff_sd = coef * sds[k], eff_sd_lo = ci_lo * sds[k], eff_sd_hi = ci_hi * sds[k],
                         counties = n_distinct(d$fips), states = n_distinct(d$state), rating_areas = n_distinct(d$ra),
                         p_ri = if (nm == "County-level exposure, within-state only") ri$p_ri else NA_real_)
  })
}
within_res <- bind_rows(run_c("b_300_400", ">400% vs. 300\u2013400%"),
                        run_c("b_250_300", ">400% vs. 250\u2013300%"))

within_fmt <- within_res %>%
  transmute(group, Model = model,
            # true minus sign so Excel does not read "-0.080* (0.033)" as a formula when the csv is opened
            `Coef. (SE)` = str_replace(sprintf("%+.3f%s (%.3f)", coef, ifelse(p_t < 0.05, "*", ""), se), "^-", "\u2212"),
            `95% C.I.`   = sprintf("(%.3f, %.3f)", ci_lo, ci_hi),
            Counties = format(counties, big.mark = ","), States = states, `Rating areas` = rating_areas,
            `Exposure SD (100 FPL pts)` = sprintf("%.2f", sd_used),
            `Effect per 1 SD [95% C.I.]` = str_replace(sprintf("%+.3f [%.3f, %.3f]", eff_sd, eff_sd_lo, eff_sd_hi), "^-", "\u2212"),
            `p (RI, within state)` = ifelse(is.na(p_ri), "", ifelse(p_ri == 0, "<0.0001", sprintf("%.4f", p_ri))))
print(as.data.frame(within_fmt))
write_excel_csv(within_fmt, "output/within_state_exposure.csv")   # UTF-8 with BOM so en dashes display in Excel
within_gt <- within_fmt %>%
  gt(groupname_col = "group") %>%
  tab_header(title = sprintf("Appendix Table. Triple-difference estimates with county-level exposure (2025 benchmark, age %d; per +100 FPL points)", bench_age)) %>%
  tab_source_note(paste0(
    "Exposure is the width of the cliff band implied by the 2025 second-lowest-cost silver premium in the county's rating area. ",
    "'Within-state only' adds state-by-band-by-year effects, so the estimate uses only differences in exposure between counties of the same state. ",
    "Standard errors clustered by state unless noted. The permutation p-value shuffles rating-area exposures within states. ",
    "'Effect per 1 SD' multiplies the coefficient by the standard deviation of the exposure variable that model uses ",
    "(between counties for the first two rows, within states for the last two), which makes the rows comparable. * p < 0.05."))
gtsave(within_gt, "output/tab_within_state_exposure.rtf")

# Event study with within-state variation (reference year 2025): pre-trends matter more here
d_es <- datc %>% filter(band %in% c("b_300_400", "b_gt400"), !is.na(ln_n))
es_c <- feols(ln_n ~ i(year, expo_c * above, ref = ref_year) | cb + cy + sby, data = d_es, cluster = ~state)
etable(es_c, signif.code = c("***" = 0.001, "**" = 0.01, "*" = 0.05))
png("output/figure_within_state_event_study.png", width = 1600, height = 1000, res = 200)
par(mar = c(5, 6, 2, 1))
iplot(es_c, main = "", xlab = "Plan year",
      ylab = "Exposure x (>400% vs 300-400%)\n(within-state; log points per +100 FPL points)")
dev.off()

# ---- Pre-trend tests for the within-state design ---------------------------------------------
# County double difference (>400% vs 300-400%) relative to 2025, for each plan year.
wide_c <- datc %>%
  filter(band %in% c("b_300_400", "b_gt400"), !is.na(ln_n)) %>%
  select(fips, state, ra, expo_c, year, band, ln_n) %>%
  pivot_wider(names_from = band, values_from = ln_n) %>%
  mutate(y = b_gt400 - b_300_400) %>%
  select(fips, state, ra, expo_c, year, y) %>%
  pivot_wider(names_from = year, values_from = y, names_prefix = "y") %>%
  drop_na()
zc <- wide_c %>% transmute(fips, state, ra, expo_c,
                           z2022 = y2022 - y2025, z2023 = y2023 - y2025,
                           z2024 = y2024 - y2025, z2026 = y2026 - y2025)
cat(sprintf("\nPre-trend sample: %d counties, %d states, %d rating areas\n",
            nrow(zc), n_distinct(zc$state), n_distinct(zc$ra)))

# Year-by-year within-state slopes with permutation p-values (rating-area exposures shuffled within states)
pt_year <- map_dfr(c(2022, 2023, 2024, 2026), function(yr) {
  ri <- ri_within(zc %>% transmute(state, ra, expo_c, dln = .data[[paste0("z", yr)]]))
  tibble(year = yr, slope = ri$coef_ri, p_ri = ri$p_ri)
})

# Joint permutation test that the 2022-2024 slopes are all zero: statistic = sum of squared
# slopes, each standardized by its own permutation SD (same logic as the state-level joint test)
ri_within_joint <- function(df, zcols, B = B_ri) {
  ras  <- df %>% group_by(state, ra) %>% summarise(expo_c = mean(expo_c), .groups = "drop")
  idx  <- match(df$ra, ras$ra)
  st_g <- split(seq_len(nrow(ras)), ras$state)
  g    <- as.integer(factor(df$state)); ng <- tabulate(g)
  dmm  <- function(X) X - (rowsum(X, g) / ng)[g, , drop = FALSE]
  Zdm  <- dmm(as.matrix(df[, zcols]))
  slopes <- function(e) { xdm <- dmm(matrix(e[idx], ncol = 1)); as.numeric(crossprod(xdm, Zdm)) / sum(xdm^2) }
  obs  <- slopes(ras$expo_c)
  perm <- t(replicate(B, { e <- ras$expo_c
  for (ix in st_g) if (length(ix) > 1) e[ix] <- e[ix][sample.int(length(ix))]
  slopes(e) }))
  sdp  <- apply(perm, 2, sd)
  stat <- function(v) sum((v / sdp)^2)
  mean(apply(perm, 1, stat) >= stat(obs))
}
p_joint_c <- ri_within_joint(zc, c("z2022", "z2023", "z2024"))
p_wald_c  <- tryCatch(wald(es_c, keep = "year::(2022|2023|2024)", print = FALSE)$p, error = function(e) NA_real_)

fmt_pv <- function(p) ifelse(is.na(p), "n/a", ifelse(p == 0, "<0.0001", sprintf("%.4f", p)))
pt_tab <- bind_rows(
  pt_year %>% transmute(Test = sprintf("Within-state slope, %d vs 2025", year),
                        `Estimate (log pts per +100 FPL pts)` = str_replace(sprintf("%+.3f", slope), "^-", "\u2212"),
                        `p-value` = fmt_pv(p_ri)),
  tibble(Test = "Joint test: 2022, 2023 and 2024 slopes all zero (permutation)",
         `Estimate (log pts per +100 FPL pts)` = "", `p-value` = fmt_pv(p_joint_c)),
  tibble(Test = "Joint Wald test: 2022-2024 coefficients (state-clustered; over-rejects with about 30 clusters)",
         `Estimate (log pts per +100 FPL pts)` = "", `p-value` = fmt_pv(p_wald_c)))
cat("\n--- Within-state pre-trend tests ---\n"); print(as.data.frame(pt_tab))
write_excel_csv(pt_tab, "output/within_state_pretrend_tests.csv")
pt_gt <- pt_tab %>% gt() %>%
  tab_header(title = "Appendix Table. Pre-trend tests for the within-state design (reference year 2025)") %>%
  tab_source_note("Slopes are from county double differences (>400% vs 300-400%, relative to 2025) regressed on county exposure within states. Permutation p-values shuffle rating-area exposures within states. The 2026 row is the post-period estimate, shown for comparison.")
gtsave(pt_gt, "output/tab_within_state_pretrends.rtf")

# ---- Suppression fills and size weighting with county-level, within-state exposure -------------------------
# Same checks as section 4b, but with county exposure and state x band x year effects. The "dropped" row must
# reproduce the within-state estimate in the table above. (Runtime: each unweighted estimate runs a permutation test.)
within_variants <- tribble(
  ~variant,                                           ~wtd,  ~size,
  "All counties, unweighted",                         FALSE, NA_character_,
  "Weighted by 2025 county selections",               TRUE,  NA_character_,
  "Small counties (bottom third by 2025 selections)", FALSE, "Small counties",
  "Medium counties (middle third)",                   FALSE, "Medium counties",
  "Large counties (top third)",                       FALSE, "Large counties")
run_w <- function(spec_label, ref_band) {
  pmap_dfr(within_variants, function(variant, wtd, size) {
    imap_dfr(diag_scens, function(lab, sc) {
      r <- tryCatch(supp_est(ref_band, "expo_c", NULL, sc, wtd = wtd,
                             size = if (is.na(size)) NULL else size, within = TRUE),
                    error = function(e) na_row)
      r %>% mutate(scen = lab, variant = variant)
    })
  }) %>% mutate(spec = spec_label, .before = 1)
}
within_diag <- bind_rows(
  run_w("(9) >400% vs. 300\u2013400%, county exposure within states (2025 premium)", "b_300_400"),
  run_w("(10) >400% vs. 250\u2013300%, county exposure within states (2025 premium)", "b_250_300"))

chk_w <- within_diag %>% filter(variant == "All counties, unweighted", scen == "Suppressed cells dropped") %>% pull(coef)
ref_w <- within_res %>% filter(model == "County-level exposure, within-state only") %>% pull(coef)
cat(sprintf("\nCheck: 'dropped' rows reproduce the within-state estimates above: %s\n", isTRUE(all.equal(chk_w, ref_w))))

within_diag_fmt <- within_diag %>%
  transmute(spec, Sample = variant, Scenario = scen,
            `Coef. (SE)` = str_replace(sprintf("%+.3f%s (%.3f)", coef, ifelse(!is.na(p_t) & p_t < 0.05, "*", ""), se), "^-", "\u2212"),
            `95% C.I.`   = sprintf("(%.3f, %.3f)", ci_lo, ci_hi),
            Counties     = format(counties, big.mark = ","),
            `Suppressed cells filled` = ifelse(Scenario == "Suppressed cells dropped", "0 (dropped)", format(suppressed_cells, big.mark = ",")),
            `p (RI)`     = ifelse(is.na(p_ri), "n/a", ifelse(p_ri == 0, "<0.0001", sprintf("%.4f", p_ri))))
print(as.data.frame(within_diag_fmt))
write_excel_csv(within_diag_fmt, "output/suppression_diagnostics_within_state.csv")
within_diag_gt <- within_diag_fmt %>%
  gt(groupname_col = "spec") %>%
  tab_header(title = "Appendix Table. Suppression fills and size weighting with county-level, within-state exposure") %>%
  tab_source_note(paste0(
    "County exposure from the 2025 benchmark premium; state-by-band-by-year effects included. Suppressed (*) cells are dropped, set to the midpoint of 1\u201310, ",
    "or split from the county residual (county total minus reported bands). Size groups are terciles of 2025 plan selections; weighted rows use 2025 county selections. ",
    "Permutation p-values shuffle rating-area exposures within states (not reported for weighted rows). * p < 0.05 (state-clustered)."))
gtsave(within_diag_gt, "output/tab_suppression_diagnostics_within_state.rtf")

# ---- Binned scatter of the within-state slope (a picture of beta) --------------------------------------
# Each county's double difference (change in the >400% vs 300-400% gap, 2026 vs 2025) is plotted against its
# exposure, both measured relative to the county's own state average. The fitted slope is the within-state beta
# (it should match row 3 of the main table, about -0.184, if the sample is the same).
bs <- two_period("b_gt400", "b_300_400") %>%
  inner_join(cexp %>% select(fips, expo_c), by = "fips") %>%
  group_by(state) %>% filter(n_distinct(round(expo_c, 6)) > 1) %>%      # states with within-state variation
  mutate(y = dln - mean(dln), x = expo_c - mean(expo_c)) %>% ungroup()
fit_bs <- lm(y ~ x, data = bs)
cat(sprintf("\nBinned-scatter slope = %.3f on %d counties in %d states (compare with row 3 of Table 1)\n",
            coef(fit_bs)[["x"]], nrow(bs), n_distinct(bs$state)))
bins <- bs %>% mutate(bin = ntile(x, 20)) %>% group_by(bin) %>%
  summarise(x = mean(x), y = mean(y), .groups = "drop")
p_bs <- ggplot(bins, aes(x, y)) +
  geom_hline(yintercept = 0, color = "grey75") + geom_vline(xintercept = 0, color = "grey75") +
  geom_abline(intercept = coef(fit_bs)[["(Intercept)"]], slope = coef(fit_bs)[["x"]], color = "#FFB81C", linewidth = 1.3) +
  geom_point(color = "#003594", size = 3.2) +
  annotate("text", x = min(bins$x), y = min(bins$y), hjust = 0, vjust = 0, size = 4.2, color = "#003594", fontface = "bold",
           label = sprintf("Slope = %.3f  (%s counties, %d states)", coef(fit_bs)[["x"]], format(nrow(bs), big.mark = ","), n_distinct(bs$state))) +
  labs(x = "Exposure relative to state average (100 FPL points)",
       y = "Change in the >400% vs. 300\u2013400% gap, 2026 vs. 2025\n(log points, relative to state average)") +
  theme_minimal(base_size = 12)
ggsave("output/figure_beta_binscatter.png", p_bs, width = 9, height = 5.5, dpi = 200)

# ---- The three comparisons with real data: narrower vs wider cliff (counties of the same state) ------------
# y = change from 2025 to 2026 in the county gap between >400% and 300-400% selections (log points), adjusted
# for state (each county's change minus its state's mean change, plus the overall mean), so the two lines are
# compared WITHIN states. Narrower = bottom third of exposure relative to the state average; wider = top third.
#   (1) the y-axis is the gap between the two bands in the same county
#   (2) the line shows the change over time, 2025 -> 2026
#   (3) the distance between the lines in 2026 is the extra drop where the cliff is wider (= beta x exposure gap)
bs0 <- two_period("b_gt400", "b_300_400") %>%
  inner_join(cexp %>% select(fips, expo_c), by = "fips") %>%
  group_by(state) %>% filter(n_distinct(round(expo_c, 6)) > 1) %>% ungroup()
ov  <- mean(bs0$dln)
bs3 <- bs0 %>% group_by(state) %>%
  mutate(x = expo_c - mean(expo_c), y = dln - mean(dln) + ov) %>% ungroup() %>%
  mutate(grp = ntile(x, 3))
g3 <- bs3 %>% filter(grp %in% c(1, 3)) %>% group_by(grp) %>%
  summarise(y26 = mean(y), x = mean(x), n = n(), .groups = "drop")
yn <- g3$y26[g3$grp == 1]; yw <- g3$y26[g3$grp == 3]
x_gap <- g3$x[g3$grp == 3] - g3$x[g3$grp == 1]                      # exposure gap, in units of 100 FPL points
extra <- yw - yn                                                     # extra drop where the cliff is wider
beta_all <- coef(lm(y ~ x, data = bs3))[["x"]]
cat(sprintf("\nNarrower cliff: change %.3f (n = %d); wider cliff: change %.3f (n = %d)\n",
            yn, g3$n[g3$grp == 1], yw, g3$n[g3$grp == 3]))
cat(sprintf("Extra drop where the cliff is wider = %.3f log points; exposure gap = %.2f (x100 FPL pts); implied slope = %.3f; slope on all counties = %.3f\n",
            extra, x_gap, extra / x_gap, beta_all))

lab_n <- "Narrower cliff (below state avg.)"; lab_w <- "Wider cliff (above state avg.)"
pts <- tibble(label = c(lab_n, lab_n, lab_w, lab_w),
              year  = c(ref_year, event_year, ref_year, event_year),
              y     = c(0, yn, 0, yw))
r   <- max(abs(c(yn, yw)))                                           # scale for label offsets
circ <- function(x, y, n, col) list(annotate("point", x = x, y = y, size = 9, color = col),
                                    annotate("text",  x = x, y = y, label = n, color = "white", fontface = "bold", size = 5))
p_td <- ggplot(pts, aes(year, y, color = label, group = label)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey60") +
  geom_line(linewidth = 1.9) + geom_point(size = 5) +
  scale_color_manual(values = setNames(c("#FFB81C", "#003594"), c(lab_n, lab_w)), name = NULL) +
  scale_x_continuous(breaks = c(ref_year, event_year), limits = c(ref_year - 0.95, event_year + 1.3)) +
  scale_y_continuous(expand = expansion(mult = c(0.08, 0.22))) +
  # 1: gap between bands, same county
  circ(ref_year - 0.12, 0, "1", "#444444") +
  annotate("text", x = ref_year - 0.2, y = 0, label = "Gap between bands\n(same county)", hjust = 1, size = 4.6, color = "#333333") +
  # 2: change over time
  circ(ref_year + 0.40, 0.14 * r, "2", "#444444") +
  annotate("text", x = ref_year + 0.47, y = 0.14 * r, label = "Change: 2026 vs. 2025", hjust = 0, size = 4.6, color = "#333333") +
  # 3: extra drop where the cliff is wider
  annotate("segment", x = event_year + 0.06, xend = event_year + 0.06, y = yn, yend = yw,
           arrow = arrow(ends = "both", length = unit(0.12, "inches")), linewidth = 0.9) +
  circ(event_year + 0.17, (yn + yw) / 2 + 0.10 * r, "3", "black") +
  annotate("text", x = event_year + 0.12, y = (yn + yw) / 2 - 0.04 * r, hjust = 0, size = 4.6, fontface = "bold",
           label = "Extra drop where\ncliff is wider\n= \u03b2 \u00d7 exposure gap") +
  annotate("text", x = event_year + 0.12, y = (yn + yw) / 2 - 0.26 * r, hjust = 0, size = 4.2, color = "#333333",
           label = sprintf("%.2f log points (gap %.2f \u00d7 slope %.3f)", extra, x_gap, extra / x_gap)) +
  labs(x = NULL, y = "Change in the >400% vs. 300\u2013400% gap since 2025\n(log points, within-state)",
       caption = sprintf("Counties in the bottom and top third of exposure relative to their state's average (%s and %s counties).",
                         format(g3$n[g3$grp == 1], big.mark = ","), format(g3$n[g3$grp == 3], big.mark = ","))) +
  theme_minimal(base_size = 15) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank(), plot.caption = element_text(size = 10, color = "grey40", hjust = 0))
ggsave("output/figure_triple_diff_real.png", p_td, width = 7.2, height = 4.6, dpi = 220)   # compact so text stays readable on a slide

# ---- Within-state placebos and the income-reporting check (>400% + Other/Unknown) ----------------------------
# Same design as the primary estimate (county exposure, 2025 benchmark, county x band, county x year and
# state x band x year effects), run on other pairs of bands:
#   A. Placebo comparisons: bands that are not at the cliff, so no exposure gradient is expected.
#   B. Income-reporting check: if enrollees above 400% FPL stop reporting income, they move into Other/Unknown.
#      Then (i) Unknown alone should GROW with exposure (positive coefficient), and (ii) >400% + Unknown should
#      show a much smaller decline than >400% alone. Suppressed Unknown cells are set to the midpoint (5.5).
wpan <- cty %>%
  filter(year %in% c(ref_year, event_year)) %>%
  inner_join(unk %>% select(fips, year, unk_mid), by = c("fips", "year")) %>%
  inner_join(cexp %>% select(fips, ra, expo_c), by = "fips") %>%
  transmute(fips, state, year, ra, expo_c,
            post     = as.integer(year >= event_year),
            gt400    = b_gt400,
            b300_400 = b_300_400, b250_300 = b_250_300, b200_250 = b_200_250,
            unk      = unk_mid,
            cmb      = b_gt400 + unk_mid) %>%                      # >400% plus Other/Unknown
  mutate(gt400s = if_else(is.na(cmb), NA_real_, gt400))              # >400% on the same counties as cmb

within_pair <- function(hi_col, ref_col) {
  d <- wpan %>%
    select(fips, state, year, ra, expo_c, post, hi = all_of(hi_col), ref = all_of(ref_col)) %>%
    pivot_longer(c(ref, hi), names_to = "g", values_to = "n") %>%
    mutate(above = as.integer(g == "hi"),
           ln_n  = if_else(n > 0, log(n), NA_real_),
           cb = paste(fips, g), cy = paste(fips, year), sby = paste(state, g, year)) %>%
    filter(!is.na(ln_n))
  keep <- d %>% count(fips) %>% filter(n == 4) %>% pull(fips)          # counties with all four cells
  d <- d %>% filter(fips %in% keep)
  m <- feols(ln_n ~ I(expo_c * above * post) | cb + cy + sby, data = d, cluster = ~state)
  u <- d %>% distinct(fips, state, expo_c)
  sd_w <- sd(u$expo_c - ave(u$expo_c, u$state))                        # within-state SD of exposure
  dl <- d %>% select(fips, state, ra, expo_c, year, g, ln_n) %>%
    pivot_wider(names_from = c(g, year), values_from = ln_n) %>% drop_na()
  dln <- (dl[[paste0("hi_",  event_year)]] - dl[[paste0("hi_",  ref_year)]]) -
    (dl[[paste0("ref_", event_year)]] - dl[[paste0("ref_", ref_year)]])
  ri <- ri_within(tibble(state = dl$state, ra = dl$ra, expo_c = dl$expo_c, dln = dln))
  fx_row(m) %>% mutate(counties = n_distinct(d$fips), eff_sd = coef * sd_w,
                       eff_lo = ci_lo * sd_w, eff_hi = ci_hi * sd_w, p_ri = ri$p_ri)
}

w_specs <- tribble(
  ~panel,                                         ~label,                                    ~hi,        ~ref,
  "A. Placebo comparisons (null expected)",       "300\u2013400% vs. 250\u2013300%",          "b300_400", "b250_300",
  "A. Placebo comparisons (null expected)",       "250\u2013300% vs. 200\u2013250%",          "b250_300", "b200_250",
  "B. Income-reporting check",                    ">400% vs. 300\u2013400% (same counties)",  "gt400s",   "b300_400",
  "B. Income-reporting check",                    ">400% + Unknown vs. 300\u2013400%",        "cmb",      "b300_400",
  "B. Income-reporting check",                    "Unknown alone vs. 300\u2013400%",          "unk",      "b300_400",
  "B. Income-reporting check",                    ">400% + Unknown vs. 250\u2013300%",        "cmb",      "b250_300")
within_ext <- pmap_dfr(w_specs, function(panel, label, hi, ref)
  within_pair(hi, ref) %>% mutate(panel = panel, label = label))

w_fmt <- within_ext %>%
  transmute(panel, Comparison = label,
            `Coef. (SE)` = str_replace(sprintf("%+.3f%s (%.3f)", coef, ifelse(p_t < 0.05, "*", ""), se), "^-", "\u2212"),
            `95% C.I.`   = sprintf("(%.3f, %.3f)", ci_lo, ci_hi),
            Counties     = format(counties, big.mark = ","),
            `Effect per 1 SD [95% C.I.]` = str_replace(sprintf("%+.3f [%.3f, %.3f]", eff_sd, eff_lo, eff_hi), "^-", "\u2212"),
            `p (RI, within state)` = ifelse(p_ri == 0, "<0.0001", sprintf("%.4f", p_ri)))
print(as.data.frame(w_fmt))
write_excel_csv(w_fmt, "output/within_state_placebos_and_reporting.csv")
gtsave(w_fmt %>% gt(groupname_col = "panel") %>%
         tab_header(title = "Appendix Table. Within-state placebo comparisons and income-reporting check (2025 benchmark exposure; per +100 FPL points)") %>%
         tab_source_note(paste0(
           "County exposure with state-by-band-by-year effects; standard errors clustered by state; permutation p-values shuffle rating-area exposures within states. ",
           "In panel A no gradient is expected. In panel B, a positive coefficient for Unknown alone, or a >400% + Unknown estimate much closer to zero than >400% alone, ",
           "would indicate relabeling into Other/Unknown. Suppressed Unknown cells are set to 5.5; counties with a zero count drop out of the log specifications. * p < 0.05.")),
       "output/tab_within_state_placebos_reporting.rtf")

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
    states_counties       = sprintf("%d (%s)", n_distinct(state), format(n(), big.mark = ",")),
    mean_width_fpl_pts    = mean(expo_post * 100),                    # county-weighted mean width
    mean_cty_selections25 = mean(total_2025, na.rm = TRUE),
    share_gt400_2025      = sum(b_gt400_2025,   na.rm = TRUE) / sum(total_2025, na.rm = TRUE),
    share_300_400_2025    = sum(b_300_400_2025, na.rm = TRUE) / sum(total_2025, na.rm = TRUE),
    chg_total_2025_26     = sum(total_2026, na.rm = TRUE) / sum(total_2025, na.rm = TRUE) - 1,
    .groups = "drop")

# Display version (rows = statistics, columns = terciles), as in the paper
table1_display <- table1 %>%
  mutate(mean_width_fpl_pts    = sprintf("(400, %.0f)", 400 + mean_width_fpl_pts),  # lower, upper limit (% FPL)
         mean_cty_selections25 = format(round(mean_cty_selections25), big.mark = ","),
         share_gt400_2025      = sprintf("%.1f%%", 100 * share_gt400_2025),
         share_300_400_2025    = sprintf("%.1f%%", 100 * share_300_400_2025),
         chg_total_2025_26     = str_replace(sprintf("%.1f%%", 100 * chg_total_2025_26), "^-", "\u2212")) %>%
  pivot_longer(-tercile, names_to = "statistic", values_to = "value") %>%
  pivot_wider(names_from = tercile, values_from = value) %>%
  mutate(statistic = recode(statistic,
                            states_counties       = "States (counties)",
                            mean_width_fpl_pts    = "Mean exposure income band affected (Lower limit % FPL, Upper limit % FPL)",
                            mean_cty_selections25 = "Mean unweighted county plan selections, 2025, N",
                            share_gt400_2025      = ">400% FPL pooled share of plan selections, 2025",
                            share_300_400_2025    = "300\u2013400% FPL share, 2025",
                            chg_total_2025_26     = "Change in total selections, 2025\u201326"))
print(table1_display)
write_csv(table1_display, "output/table1_balance.csv")

tab1_gt <- table1_display %>%
  gt() %>%
  cols_label(statistic = "") %>%
  tab_header(title = "Table 1. County sample by tercile of state exposure (HealthCare.gov states)")
gtsave(tab1_gt, "output/tab1.rtf")

# ------------------------------------------------------------------------------
# Table 1 for the within-state design: county sample by tercile of COUNTY exposure
#   (a) terciles of county exposure across the whole sample (between + within states)
#   (b) terciles of exposure relative to the county's own state average (within-state variation only);
#       states whose counties all share one benchmark (e.g., a single rating area) are left out of (b)
# Exposure = width of the cliff band implied by the 2025 rating-area benchmark (section 4c).
# ------------------------------------------------------------------------------
t1c <- cty %>%
  filter(year %in% c(ref_year, event_year)) %>%
  inner_join(cexp %>% select(fips, expo_c), by = "fips") %>%
  select(fips, state, year, total, b_gt400, b_300_400, expo_c) %>%
  pivot_wider(names_from = year, values_from = c(total, b_gt400, b_300_400)) %>%
  group_by(state) %>%
  mutate(dev = expo_c - mean(expo_c), n_vals = n_distinct(round(expo_c, 6))) %>%
  ungroup()

t1_stats <- function(d) {
  d %>% group_by(tercile) %>%
    summarise(
      states_counties = sprintf("%d (%s)", n_distinct(state), format(n(), big.mark = ",")),
      mean_band       = sprintf("(400, %.0f)", 400 + 100 * mean(expo_c)),
      mean_dev        = str_replace(sprintf("%.0f", 100 * mean(dev)), "^-", "\u2212"),
      mean_sel25      = format(round(mean(total_2025, na.rm = TRUE)), big.mark = ","),
      share_gt400     = sprintf("%.1f%%", 100 * sum(b_gt400_2025,   na.rm = TRUE) / sum(total_2025, na.rm = TRUE)),
      share_300_400   = sprintf("%.1f%%", 100 * sum(b_300_400_2025, na.rm = TRUE) / sum(total_2025, na.rm = TRUE)),
      chg_total       = str_replace(sprintf("%.1f%%", 100 * (sum(total_2026, na.rm = TRUE) / sum(total_2025, na.rm = TRUE) - 1)), "^-", "\u2212"),
      .groups = "drop") %>%
    pivot_longer(-tercile, names_to = "statistic", values_to = "value") %>%
    pivot_wider(names_from = tercile, values_from = value) %>%
    mutate(statistic = recode(statistic,
                              states_counties = "States (counties)",
                              mean_band       = "Mean exposure income band affected (Lower limit % FPL, Upper limit % FPL)",
                              mean_dev        = "Mean exposure relative to own state's average (FPL points)",
                              mean_sel25      = "Mean unweighted county plan selections, 2025, N",
                              share_gt400     = ">400% FPL pooled share of plan selections, 2025",
                              share_300_400   = "300\u2013400% FPL share, 2025",
                              chg_total       = "Change in total selections, 2025\u201326"))
}

# (a) terciles of county exposure across the sample
t1_a <- t1c %>% mutate(tercile = factor(ntile(expo_c, 3), levels = 1:3,
                                        labels = c("Low exposure", "Middle", "High exposure"))) %>% t1_stats()
# (b) terciles of exposure relative to the state average, among states with within-state variation
t1_b <- t1c %>% filter(n_vals > 1) %>%
  mutate(tercile = factor(ntile(dev, 3), levels = 1:3,
                          labels = c("Below state average", "Near state average", "Above state average"))) %>% t1_stats()
cat(sprintf("\nTable 1b excludes %d counties in %d states with a single benchmark value\n",
            sum(t1c$n_vals == 1), n_distinct(t1c$state[t1c$n_vals == 1])))
print(t1_a); print(t1_b)
write_excel_csv(t1_a, "output/table1_county_exposure_terciles.csv")
write_excel_csv(t1_b, "output/table1_within_state_terciles.csv")
gtsave(t1_a %>% gt() %>% cols_label(statistic = "") %>%
         tab_header(title = "Table 1a. County sample by tercile of county exposure (HealthCare.gov states)"),
       "output/tab1a_county_exposure_terciles.rtf")
gtsave(t1_b %>% gt() %>% cols_label(statistic = "") %>%
         tab_header(title = "Table 1b. County sample by tercile of exposure relative to the state average"),
       "output/tab1b_within_state_terciles.rtf")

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


# ==============================================================================
# 10. WEEKLY OPEN-ENROLLMENT PLAN SELECTIONS (state level, HealthCare.gov states)
#
# The state-level OEP public-use files report cumulative plan selections as of each
# week of open enrollment (Wk_1, Wk_2, ... for the weeks each year reports). They are
# state totals: there is no income band and no county, so the within-state triple
# difference (Table 1 rows 3 and 7) cannot be run on them. Two graphs, one line per
# plan year, with the week of open enrollment on the x-axis:
#   A. cumulative selections in the sample states, by week
#   B. state-level exposure gradient by week: for each week, the coefficient on state
#      exposure x year (reference 2025) from  ln(selections) ~ exposure x year | state + year.
#      Exposure is the selection-weighted state average of the county exposure in section 4c.
# This is a bundled effect on ALL selections (like Appendix Figure A1), not on the >400% band.
# Timing caveat: in the 2026 definitions, automatic re-enrollees are counted only in weeks
# 7-12, so early weeks are mostly active choosers. Check that earlier years' definitions
# treat auto-renewals the same way before comparing across years.
# ==============================================================================
run_weekly <- FALSE   # set to TRUE to run the weekly open-enrollment section (needs the state-level PUF weekly sheet)
if (run_weekly) {
  state_puf_path <- function(y) file.path(data_dir, sprintf("%d OEP State-Level Public Use File.xlsx", y))
  num_g <- function(x) suppressWarnings(as.numeric(gsub("[^0-9.]", "", as.character(x))))
  
  read_state_weeks <- function(y) {
    f <- state_puf_path(y)
    if (!file.exists(f)) { message(sprintf("[%d] state-level PUF not found: %s", y, f)); return(NULL) }
    sheets <- excel_sheets(f)
    is_wk  <- str_detect(sheets, regex("week", ignore_case = TRUE))       # e.g. "(4) by Week": try these sheets first
    for (sh in c(sheets[is_wk], sheets[!is_wk])) {
      raw <- read_excel(f, sheet = sh, col_names = FALSE, .name_repair = "minimal", col_types = "text")
      if (nrow(raw) < 3) next
      h <- which(apply(head(raw, 15), 1, function(r)
        any(str_detect(as.character(r), regex("^\\s*state", ignore_case = TRUE)), na.rm = TRUE)))[1]
      if (is.na(h)) {
        if (sh %in% sheets[is_wk]) { message(sprintf("[%d] sheet '%s': no header row containing 'State' in the top 15 rows. Top rows:", y, sh)); print(as.data.frame(head(raw, 8))) }
        next
      }
      lab   <- str_squish(as.character(unlist(raw[h, ])))
      above <- if (h > 1) str_squish(as.character(unlist(raw[h - 1, ]))) else rep(NA_character_, ncol(raw))
      for (i in seq_along(above)[-1]) if (is.na(above[i]) || above[i] == "") above[i] <- above[i - 1]   # banner row: fill merged cells rightwards
      lab_full <- str_squish(paste(replace_na(above, ""), replace_na(lab, "")))
      lab[is.na(lab) | lab == ""] <- paste0("blank_", which(is.na(lab) | lab == ""))
      d <- raw[(h + 1):nrow(raw), ]; names(d) <- make.unique(lab)
      c_state <- which(str_detect(lab, regex("^state", ignore_case = TRUE)))[1]
      c_plat  <- which(str_detect(lab, regex("platform", ignore_case = TRUE)))[1]
      id_cols <- c(c_state, c_plat)
      
      wk_pat  <- regex("(?:week|wk)[ _]*([0-9]+)", ignore_case = TRUE)
      wide_ix <- which(str_detect(lab_full, wk_pat))
      long <- NULL
      if (length(wide_ix) > 0) {                                           # layout 1: one column per week ("Week 1", "Wk_1", ...)
        wk_num <- as.integer(str_match(lab_full[wide_ix], wk_pat)[, 2]); keep <- !duplicated(wk_num)
        wide_ix <- wide_ix[keep]; wk_num <- wk_num[keep]
        message(sprintf("[%d] sheet '%s': weekly columns, weeks %s", y, sh, paste(sort(wk_num), collapse = ",")))
      } else if (sh %in% sheets[is_wk]) {
        c_week <- which(str_detect(lab, regex("^(enrollment |open enrollment )?week", ignore_case = TRUE)))[1]
        num_share <- vapply(seq_len(ncol(d)), function(j) mean(!is.na(num_g(d[[j]]))), numeric(1))
        if (!is.na(c_week)) {                                              # layout 2: one row per state and week
          val_ix <- setdiff(which(num_share > 0.8 & !str_detect(lab, regex("name|abbr", ignore_case = TRUE))), c(id_cols, c_week))[1]
          long <- tibble(state = as.character(d[[c_state]]), week = as.integer(num_g(d[[c_week]])), sel = num_g(d[[val_ix]]),
                         platform = if (is.na(c_plat)) NA_character_ else as.character(d[[c_plat]]))
          message(sprintf("[%d] sheet '%s': one row per state and week; values from column '%s'", y, sh, lab[val_ix]))
        } else {                                                           # layout 3: numeric columns after the ids = weeks 1..K in order
          wide_ix <- setdiff(which(num_share > 0.8 & !str_detect(lab, regex("name|abbr|fips", ignore_case = TRUE))), id_cols)
          wk_num  <- seq_along(wide_ix)
          message(sprintf("[%d] sheet '%s': no 'Week n' labels; treating these numeric columns as weeks 1..%d in order: %s",
                          y, sh, length(wide_ix), paste(lab[wide_ix], collapse = " | ")))
        }
      } else next
      
      if (is.null(long)) {
        wk_mat <- map_dfc(set_names(wide_ix, paste0("w", wk_num)), ~ num_g(d[[.x]]))
        long <- bind_cols(tibble(state = as.character(d[[c_state]]),
                                 platform = if (is.na(c_plat)) NA_character_ else as.character(d[[c_plat]])), wk_mat) %>%
          pivot_longer(starts_with("w"), names_to = "week", names_prefix = "w", values_to = "sel") %>%
          mutate(week = as.integer(week))
      }
      long <- long %>% filter(!is.na(state), str_detect(state, "^[A-Z]{2}$"), !is.na(week))
      if (!all(is.na(long$platform)))                                      # keep HealthCare.gov rows when platforms are listed
        long <- long %>% filter(str_detect(platform, regex("healthcare|hc\\.?gov|ffe|federal", ignore_case = TRUE)))
      return(long %>% mutate(year = y) %>% select(year, state, week, sel))
    }
    message(sprintf("[%d] no usable weekly sheet found in %s", y, basename(f)))
    NULL
  }
  wk_raw <- map_dfr(years, read_state_weeks)
  stopifnot("no weekly columns found in any state-level file" = nrow(wk_raw) > 0)
  
  # state exposure: 2025-selection-weighted mean of the county exposure from section 4c
  st_expo <- cty %>% filter(year == ref_year) %>%
    inner_join(cexp %>% select(fips, expo_c), by = "fips") %>%
    group_by(state) %>% summarise(expo = weighted.mean(expo_c, total, na.rm = TRUE), .groups = "drop")
  wk <- wk_raw %>% inner_join(st_expo, by = "state") %>% filter(!is.na(sel), sel > 0)
  cat(sprintf("Weekly sample: %d states, years %s, weeks %d-%d\n", n_distinct(wk$state),
              paste(sort(unique(wk$year)), collapse = ", "), min(wk$week), max(wk$week)))
  
  yr_cols <- c(`2022` = "#1b9e77", `2023` = "#d95f02", `2024` = "#7570b3", `2025` = "#666666", `2026` = "#e7298a")
  
  # A. cumulative selections by week, one line per year
  wk_tot <- wk %>% group_by(year, week) %>% summarise(total = sum(sel), states = n_distinct(state), .groups = "drop")
  pA <- ggplot(wk_tot, aes(week, total / 1e6, color = factor(year), group = year)) +
    geom_line(linewidth = 1) + geom_point(size = 1.8) +
    scale_color_manual(values = yr_cols, name = "Plan year") +
    scale_x_continuous(breaks = sort(unique(wk_tot$week))) +
    labs(x = "Week of open enrollment", y = "Cumulative plan selections (millions)") +
    theme_minimal(base_size = 12)
  ggsave("output/figure_weekly_selections.png", pA, width = 9, height = 5.5, dpi = 200)
  
  # B. exposure gradient by week, one line per year (reference: 2025)
  wk_est <- map_dfr(sort(unique(wk$week)), function(w) {
    d <- wk %>% filter(week == w) %>% mutate(ln_sel = log(sel))
    if (!ref_year %in% d$year || n_distinct(d$year) < 3) return(NULL)
    m  <- feols(ln_sel ~ i(year, expo, ref = ref_year) | state + year, data = d, cluster = ~state)
    ct <- as.data.frame(coeftable(m))
    tibble(week = w, year = as.integer(str_extract(rownames(ct), "\\d{4}")),
           coef = ct[["Estimate"]], se = ct[["Std. Error"]], df = n_distinct(d$state) - 1)
  }) %>% mutate(lo = coef - qt(.975, df) * se, hi = coef + qt(.975, df) * se)
  write_excel_csv(wk_est, "output/weekly_exposure_gradient_by_year.csv")
  
  wk_plot <- bind_rows(wk_est %>% select(week, year, coef, lo, hi),
                       tibble(week = sort(unique(wk_est$week)), year = ref_year, coef = 0, lo = 0, hi = 0))
  dodge <- position_dodge(width = 0.5)
  pB <- ggplot(wk_plot, aes(week, coef, color = factor(year), group = year)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey60") +
    geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.2, position = dodge, linewidth = 0.4) +
    geom_line(position = dodge, linewidth = 0.8) + geom_point(position = dodge, size = 1.6) +
    scale_color_manual(values = yr_cols, name = "Plan year (2025 = reference)") +
    scale_x_continuous(breaks = sort(unique(wk_plot$week))) +
    labs(x = "Week of open enrollment",
         y = "Coefficient on state exposure\n(log cumulative selections per +100 FPL points, vs. 2025)") +
    theme_minimal(base_size = 12)
  ggsave("output/figure_weekly_exposure_gradient.png", pB, width = 9, height = 5.5, dpi = 200)
}

# ==============================================================================
# 11. LEAVE-ONE-STATE-OUT CHECK (primary within-state estimate)
#
# Re-estimates the primary within-state triple difference (county exposure, 2025 benchmark,
# state x band x year effects) dropping one state at a time, then dropping the three states with
# the most rating areas together. If the estimate barely moves, no single state drives the result.
# Runs for both comparison bands. Standard errors are clustered by state (29 clusters when one is dropped);
# permutation p-values are not recomputed here.
# Needs objects from section 4c (datc, fx_row).
# ==============================================================================
loso_data <- function(ref_b) {
  d <- datc %>%
    filter(year %in% c(ref_year, event_year), band %in% c(ref_b, "b_gt400"), !is.na(ln_n), !is.na(expo_pre))
  keep_f <- d %>% count(fips) %>% filter(n == 4) %>% pull(fips)
  d %>% filter(fips %in% keep_f)
}
fit_within <- function(d) feols(ln_n ~ I(expo_c * above * post) | cb + cy + sby, data = d, cluster = ~state)

run_loso <- function(ref_b, label) {
  d    <- loso_data(ref_b)
  n_ra <- d %>% distinct(state, ra) %>% count(state, name = "rating_areas")
  est  <- function(dd, tag) {
    r <- tryCatch(fx_row(fit_within(dd)), error = function(e) NULL)
    if (is.null(r)) return(NULL)
    r %>% mutate(dropped = tag, counties = n_distinct(dd$fips))
  }
  full <- est(d, "None (full sample)")
  one  <- map_dfr(sort(unique(d$state)), function(st) est(d %>% filter(state != st), st))
  top3 <- n_ra %>% arrange(desc(rating_areas)) %>% slice_head(n = 3) %>% pull(state)
  t3   <- est(d %>% filter(!state %in% top3), paste("Top 3 by rating areas:", paste(top3, collapse = ", ")))
  bind_rows(full, one, t3) %>%
    left_join(n_ra, by = c("dropped" = "state")) %>%
    mutate(comparison = label, change_vs_full = coef - full$coef)
}
loso <- bind_rows(run_loso("b_300_400", ">400% vs. 300\u2013400%"),
                  run_loso("b_250_300", ">400% vs. 250\u2013300%"))

# One-state-out summary
loso_states <- loso %>% filter(nchar(dropped) == 2)
loso_summary <- loso_states %>% group_by(comparison) %>%
  summarise(estimates      = n(),
            min_coef       = min(coef),  max_coef = max(coef),
            lowest_when_dropped  = dropped[which.min(coef)],
            highest_when_dropped = dropped[which.max(coef)],
            share_ci_excl_zero   = mean(ci_hi < 0), .groups = "drop")
cat("\n--- Leave-one-state-out: range of the primary estimate when each state is dropped ---\n")
print(loso_summary, width = Inf)
cat("\n--- Full sample and dropping the three states with the most rating areas ---\n")
print(loso %>% filter(!(nchar(dropped) == 2)) %>% select(comparison, dropped, counties, coef, se, ci_lo, ci_hi) %>%
        mutate(across(where(is.numeric), ~ round(.x, 3))), width = Inf)

loso_out <- loso %>%
  transmute(comparison, dropped, rating_areas, counties,
            `Coef. (SE)` = str_replace(sprintf("%+.3f%s (%.3f)", coef, ifelse(p_t < 0.05, "*", ""), se), "^-", "\u2212"),
            `95% C.I.`   = sprintf("(%.3f, %.3f)", ci_lo, ci_hi),
            change_vs_full = round(change_vs_full, 3))
write_excel_csv(loso_out, "output/leave_one_state_out.csv")

# Figure: primary comparison, landscape so it fits a slide; one point per dropped state, plus the top-3 drop
main_lab <- ">400% vs. 300\u2013400%"
pl <- loso %>%
  filter(comparison == main_lab, nchar(dropped) == 2 | str_starts(dropped, "Top 3")) %>%
  mutate(lab = if_else(str_starts(dropped, "Top 3"), "Top 3", dropped),
         grp = if_else(lab == "Top 3", "Top 3 by rating areas, dropped together", "One state dropped"))
lv <- c(as.character(pl$lab[pl$lab != "Top 3"][order(pl$coef[pl$lab != "Top 3"])]), "Top 3")
pl$lab <- factor(pl$lab, levels = lv)
full_est <- loso$coef[loso$dropped == "None (full sample)" & loso$comparison == main_lab]
p_loso <- ggplot(pl, aes(lab, coef, color = grp)) +
  geom_hline(yintercept = 0, color = "grey50") +
  geom_hline(yintercept = full_est, color = "grey30", linetype = "dashed") +
  geom_errorbar(aes(ymin = ci_lo, ymax = ci_hi), width = 0, linewidth = 0.7) +
  geom_point(aes(shape = grp), size = 2.8) +
  scale_color_manual(values = c("One state dropped" = "#003594", "Top 3 by rating areas, dropped together" = "#FFB81C"), name = NULL) +
  scale_shape_manual(values = c("One state dropped" = 16, "Top 3 by rating areas, dropped together" = 18), name = NULL) +
  labs(x = "State dropped (sorted by estimate)",
       y = "Primary estimate\n(log points per +100 FPL points)",
       caption = sprintf("Dashed line = full-sample estimate (%.3f). Bars are 95%% confidence intervals.", full_est)) +
  theme_minimal(base_size = 14) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank(), axis.text.x = element_text(size = 10),
        plot.caption = element_text(size = 10, color = "grey40", hjust = 0))
ggsave("output/figure_leave_one_state_out.png", p_loso, width = 9.5, height = 4.8, dpi = 220)
