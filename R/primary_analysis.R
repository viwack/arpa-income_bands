# ==============================================================================
# Return of the Cap? Exposure to the expired ARPA subsidies above 400% FPL
# Triple-difference with continuous exposure:  county x income band x year
#
# Written against the CMS OEP public-use file layouts and KFF benchmark premium
# CSVs. 
#
# Estimand (beta): change in log plan selections above 400% FPL, relative to the
# adjacent 300-400% band within the same county, per +100 FPL points of
# county "cliff-only" exposure width, after expiration (2026) vs. before.
# ==============================================================================

library(tidyverse)
library(readxl)
library(fixest)

# ------------------------------------------------------------------------------
# 0. Paths
# ------------------------------------------------------------------------------
data_dir <- "data"                    
years    <- 2022:2026

fpl_single <- c(`2022` = 12880,          # 2021 guideline
                `2023` = 13590,          # 2022 guideline
                `2024` = 14580,          # 2023 guideline
                `2025` = 15060,          # 2024 guideline
                `2026` = 15650)          # 2025 guideline

cap_rate <- 0.085                        # ARPA/IRA applicable % at the 400% FPL cap

event_year <- 2026                       # first year without enhanced credits
ref_year   <- 2025                       # reference year for event study

# ------------------------------------------------------------------------------
# 1. County-level plan selections by FPL band using CMS OE Public Use Files
# ------------------------------------------------------------------------------
read_county_fpl <- function(y) {
  f <- file.path(data_dir, sprintf("%d OEP County-Level Public Use File.xlsx", y))
  sheets <- excel_sheets(f)
  sheet  <- sheets[str_detect(sheets, regex("fpl", ignore_case = TRUE))][1]
  if (is.na(sheet)) stop(sprintf("[%d] no sheet containing 'FPL'. Sheets: %s", y, paste(sheets, collapse = " | ")))
  raw <- read_excel(f, sheet = sheet, col_names = FALSE, .name_repair = "minimal")
  
  # header row = first row where some cell looks like "State"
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
  c_200 <- pick("200.*250", "200-250% FPL band")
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

# Long: one row per county x band x year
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
bench <- map_dfr(intersect(years, 2025:2026), read_bench)   # EDIT: add earlier years if you have them

# state name -> abbreviation (use the OEP state file or base R)
st_lookup <- tibble(location = c(state.name, "District of Columbia"),
                    state    = c(state.abb,  "DC"))
bench <- bench %>% inner_join(st_lookup, by = "location")

exposure <- bench %>%
  mutate(fpl = fpl_single[as.character(year)],
         width = pmax(bp * 12 / cap_rate / fpl * 100 - 400, 0)) %>%
  select(state, year, bp, width)

# Predetermined version: 2025 benchmark (before expiration) held fixed across years.
expo_fixed <- exposure %>% filter(year == ref_year) %>%
  transmute(state, expo_pre = width / 100)        # per 100 FPL points
expo_post  <- exposure %>% filter(year == event_year) %>%
  transmute(state, expo_post = width / 100)

dat <- long %>%
  left_join(expo_fixed, by = "state") %>%
  left_join(expo_post,  by = "state")

# ------------------------------------------------------------------------------
# 3. Estimation sample.
# ------------------------------------------------------------------------------
dat <- dat %>%
  mutate(cb = paste(fips, band), cy = paste(fips, year), by_ = paste(band, year),
         ln_n = if_else(n > 0, log(n), NA_real_))

# ------------------------------------------------------------------------------
# 4. MAIN TRIPLE DIFFERENCE
# ------------------------------------------------------------------------------
main <- dat %>% filter(band %in% c("b_300_400", "b_gt400"), !is.na(ln_n), !is.na(expo_post))

m1 <- feols(ln_n ~ I(expo_post * above * post) | cb + cy + by_,
            data = main, cluster = ~state)
m2 <- feols(ln_n ~ I(expo_pre  * above * post) | cb + cy + by_,
            data = main, cluster = ~state)                      # predetermined exposure
m3 <- feols(ln_n ~ I(expo_post * above * post) | cb + cy + by_,
            data = main, weights = ~ total, cluster = ~state)   # weighted by county size
etable(m1, m2, m3, headers = c("Exposure (2026)", "Exposure (2025)", "Weighted"))

# PPML version (keeps zeros; suppression still removes cells)
m4 <- fepois(n ~ I(expo_pre * above * post) | cb + cy + by_,
             data = dat %>% filter(band %in% c("b_300_400", "b_gt400"), !is.na(n)),
             cluster = ~state)
etable(m4)

# ------------------------------------------------------------------------------
# 5. EVENT STUDY Reference = 2025.
#    Plot pre-trends: coefficients on Exposure x Above x year dummy.
# ------------------------------------------------------------------------------
es <- feols(ln_n ~ i(year, expo_pre * above, ref = ref_year) | cb + cy + by_,
            data = main, cluster = ~state)
iplot(es, main = "Event study: exposure x (>400% vs 300-400%)",
      xlab = "Plan year", ylab = "Coefficient (log pts per +100 FPL pts exposure)")
abline(v = event_year - 0.5, lty = 2)

# Joint test of pre-trends (years before reference)
pre_names <- grep(sprintf("year::(%s)", paste(setdiff(min(years):(ref_year - 1), ref_year), collapse = "|")),
                  names(coef(es)), value = TRUE)
if (length(pre_names) > 0) print(wald(es, pre_names))

# ------------------------------------------------------------------------------
# 6. DIAGNOSTICS / THREATS
# ------------------------------------------------------------------------------
mid_only <- dat %>% filter(band == "b_300_400", !is.na(ln_n), !is.na(expo_post))
r_mid <- feols(ln_n ~ I(expo_post * post) | fips + year, data = mid_only, cluster = ~state)
# (b) Cliff band alone
hi_only <- dat %>% filter(band == "b_gt400", !is.na(ln_n), !is.na(expo_post))
r_hi  <- feols(ln_n ~ I(expo_post * post) | fips + year, data = hi_only, cluster = ~state)
etable(r_hi, r_mid, headers = c(">400% only", "300-400% only"))

plc <- dat %>% filter(band %in% c("b_250_300", "b_300_400"), !is.na(ln_n), !is.na(expo_post)) %>%
  mutate(above = as.integer(band == "b_300_400"))
m_plc <- feols(ln_n ~ I(expo_post * above * post) | cb + cy + by_, data = plc, cluster = ~state)
etable(m_plc)

supp <- cty %>% left_join(expo_post, by = "state") %>%
  filter(year == event_year, !is.na(expo_post)) %>%
  mutate(terc = ntile(expo_post, 3)) %>%
  group_by(terc) %>% summarise(share_suppressed_gt400 = mean(is.na(b_gt400)), n = n())
print(supp)

# ------------------------------------------------------------------------------
# 7. STATE-LEVEL SUPPLEMENT: effectuated enrollment (all platforms, incl. SBMs)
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
iplot(es_state, main = "State effectuated enrollment x exposure (bundled effect)")

# ------------------------------------------------------------------------------
# 8. FOREST PLOT OF TABLE 2 (two-period: 2025 vs 2026)
# ------------------------------------------------------------------------------
dir.create("figures", showWarnings = FALSE)

# county weights for row (2): 2025 selections in the two bands
w25 <- cty %>% filter(year == ref_year) %>% transmute(fips, w25 = b_gt400 + b_300_400)

sel <- dat %>%
  filter(year %in% c(ref_year, event_year), !is.na(ln_n), !is.na(expo_post)) %>%
  left_join(w25, by = "fips")

main2 <- sel %>% filter(band %in% c("b_300_400", "b_gt400"))

t1 <- feols(ln_n ~ I(expo_post * above * post) | cb + cy + by_, data = main2, cluster = ~state)
t2 <- feols(ln_n ~ I(expo_post * above * post) | cb + cy + by_, data = main2,
            weights = ~ w25, cluster = ~state)
t3 <- feols(ln_n ~ I(expo_pre  * above * post) | cb + cy + by_, data = main2, cluster = ~state)
t4 <- feols(ln_n ~ I(expo_post * post) | fips + year,
            data = sel %>% filter(band == "b_gt400"),   cluster = ~state)
t5 <- feols(ln_n ~ I(expo_post * post) | fips + year,
            data = sel %>% filter(band == "b_300_400"), cluster = ~state)
t6 <- feols(ln_n ~ I(expo_post * above * post) | cb + cy + by_,
            data = sel %>% filter(band %in% c("b_250_300", "b_300_400")) %>%
              mutate(above = as.integer(band == "b_300_400")), cluster = ~state)
t7 <- feols(ln_n ~ I(expo_post * above * post) | cb + cy + by_,
            data = sel %>% filter(band %in% c("b_200_250", "b_250_300")) %>%
              mutate(above = as.integer(band == "b_250_300")), cluster = ~state)

# Table 2 reports the 95% CI as coefficient +/- 2 SE, so the plot does the same
get_est <- function(m, label, group) {
  ct <- coeftable(m)
  tibble(label = label, group = group, coef = ct[1, 1], se = ct[1, 2],
         lo = ct[1, 1] - 2 * ct[1, 2], hi = ct[1, 1] + 2 * ct[1, 2])
}
est <- bind_rows(
  get_est(t1, "(1) >400% vs 300-400%",            "Primary"),
  get_est(t2, "(2) Same, weighted",               "Primary"),
  get_est(t3, "(3) Same, 2025 premium",           "Primary"),
  get_est(t4, "(4) >400% band alone",             "Built"),
  get_est(t5, "(5) 300-400% band alone",          "Built"),
  get_est(t6, "(6) Placebo: 300-400% vs 250-300%", "Placebo"),
  get_est(t7, "(7) Placebo: 250-300% vs 200-250%", "Placebo")
) %>% mutate(label = factor(label, levels = rev(label)))

print(est)   # check against Table 2 before plotting

ggplot(est, aes(x = coef, y = label, color = group)) +
  geom_vline(xintercept = 0, linewidth = 0.4) +
  geom_linerange(aes(xmin = lo, xmax = hi), linewidth = 1.2) +
  geom_point(size = 3) +
  geom_text(aes(x = 0.09, label = sprintf("%+.3f", coef)), hjust = 0, size = 4) +
  scale_color_manual(values = c(Primary = "#003594", Built = "#C98A00", Placebo = "#7F7F7F")) +
  coord_cartesian(xlim = c(-0.20, 0.14)) +
  labs(x = "Coefficient per +100 FPL points of exposure (95% CI)", y = NULL) +
  theme_minimal(base_size = 14) +
  theme(legend.position = "none",
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank())

ggsave("figures/fig_forest.png", width = 8.6, height = 4.4, dpi = 220)
