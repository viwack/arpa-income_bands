# create county benchmarks

# ==============================================================================
# build_county_benchmarks.R
#
# County-level, age-specific benchmark premiums (second-lowest-cost silver plan,
# SLCSP) for plan year 2025, built from the CMS Exchange PUFs:
#   Plan_Attributes_PUF.csv  (which plans are standard on-exchange silver; EHB share)
#   Rate_PUF.csv             (plan x rating area x age premiums)
#   Service_Area_PUF.csv     (which counties each plan's service area covers)
#
# The PUFs do NOT say which rating area a county is in, so the script first builds
# a county -> rating-area crosswalk from CMS's "State Specific Geographic Rating
# Areas" pages (cms.gov/cciio/.../<st>-gra), validates it against the Rate PUF, and
# caches it. Counties that cannot be assigned to exactly one rating area (e.g.
# Alaska, which rates by 3-digit ZIP) get NA and are left out of the within-state
# analysis rather than guessed.
#
# Output: data/county_benchmarks_2025.csv  (one row per county x age)
#
# Packages: tidyverse, rvest, tigris (tigris is used only for its county
# name -> FIPS table, tigris::fips_codes).
#
# Because this reads 2025 premiums, it gives the LAGGED (pre-expiration)
# benchmark used for exposure in Table 2 row (3) / row (8).
# ==============================================================================
library(tidyverse)
library(rvest)

# ---- 0. Parameters ------------------------------------------------------------
py        <- 2025
ages      <- c(21, 30, 40, 50, 60)          # benchmark computed for each; pick one in the analysis
puf_dir   <- "data/puf2025"                 # folder holding the three PUF csv files
out_dir   <- "data"
xw_file   <- file.path(out_dir, "rating_area_county_crosswalk.csv")
xw_manual <- file.path(out_dir, "rating_area_crosswalk_manual.csv")   # optional: state, rating_area, fips
state_bench_file <- file.path(out_dir, "2025_benchmark_premiums.csv") # optional: for a sanity comparison
treat_partial_as_covered <- TRUE            # CMS's own reports assume plans cover every ZIP in a county
dir.create(out_dir, showWarnings = FALSE)

read_puf <- function(f, keep_cols) {
  read_csv(file.path(puf_dir, f), col_select = all_of(keep_cols),
           col_types = cols(.default = col_character()),
           show_col_types = FALSE, progress = FALSE)
}

# ---- 1. Read the PUFs -----------------------------------------------------------
cat("Reading Plan Attributes PUF...\n")
pa <- read_puf("Plan_Attributes_PUF.csv",
               c("StateCode", "IssuerId", "MarketCoverage", "DentalOnlyPlan", "StandardComponentId",
                 "ServiceAreaId", "CSRVariationType", "EHBPercentTotalPremium"))

# Standard, on-exchange, individual-market, medical silver plans (no CSR variants, no off-exchange)
silver <- pa %>%
  filter(MarketCoverage == "Individual", DentalOnlyPlan == "No",
         CSRVariationType == "Standard Silver On Exchange Plan") %>%
  transmute(state = StateCode, issuer = IssuerId, plan_id = StandardComponentId,
            sa_id = ServiceAreaId, ehb = as.numeric(EHBPercentTotalPremium)) %>%
  distinct(plan_id, .keep_all = TRUE)
cat(sprintf("Standard on-exchange silver plans: %d in %d states\n", nrow(silver), n_distinct(silver$state)))

cat("Reading Rate PUF (large; this takes a minute)...\n")
rate_all <- read_puf("Rate_PUF.csv",
                     c("StateCode", "PlanId", "RatingAreaId", "Age", "IndividualRate", "RateEffectiveDate"))
ra_by_state <- rate_all %>% distinct(state = StateCode, rating_area = RatingAreaId)

rates <- rate_all %>%
  filter(PlanId %in% silver$plan_id, Age %in% as.character(ages)) %>%
  mutate(rate = as.numeric(IndividualRate), eff = as.Date(RateEffectiveDate), age = as.integer(Age)) %>%
  filter(!is.na(rate), rate > 0, rate < 9999) %>%
  group_by(PlanId, RatingAreaId, age) %>%
  slice_min(eff, n = 1, with_ties = FALSE) %>%           # premium in force on Jan 1
  ungroup() %>%
  transmute(plan_id = PlanId, rating_area = RatingAreaId, age, rate)
rm(rate_all)
cat(sprintf("Silver plan x rating area x age rates: %s\n", format(nrow(rates), big.mark = ",")))

sa <- read_puf("Service_Area_PUF.csv",
               c("StateCode", "IssuerId", "ServiceAreaId", "CoverEntireState", "County",
                 "PartialCounty", "MarketCoverage", "DentalOnlyPlan")) %>%
  filter(MarketCoverage == "Individual", DentalOnlyPlan == "No")

# ---- 2. County -> rating-area crosswalk -------------------------------------------
norm_name <- function(x) {
  x %>% stringi::stri_trans_general("Latin-ASCII") %>% str_to_lower() %>%
    str_replace_all("[.'\u2019]", "") %>%
    str_replace_all("\\bsaint\\b", "st") %>%
    str_remove("\\s+(county|parish|borough|census area|municipality)$") %>%
    str_replace_all("[^a-z0-9]", "")
}
fips_lookup <- tigris::fips_codes %>%
  transmute(state, fips = paste0(state_code, county_code), key = norm_name(county))

gra_url <- function(st) sprintf("https://www.cms.gov/cciio/programs-and-initiatives/health-insurance-market-reforms/%s-gra", str_to_lower(st))

parse_gra_table <- function(tb) {
  nm <- str_to_lower(names(tb))
  ra_col <- which(str_detect(nm, "rating area"))[1]
  cty_col <- which(str_detect(nm, "county"))[1]
  zip_col <- which(str_detect(nm, "zip"))[1]
  if (is.na(ra_col) || is.na(cty_col)) return(NULL)
  tibble(rating_area = as.character(tb[[ra_col]]),
         county = as.character(tb[[cty_col]]),
         zip3 = if (is.na(zip_col)) NA_character_ else as.character(tb[[zip_col]])) %>%
    mutate(across(everything(), ~ na_if(str_squish(.x), ""))) %>%
    fill(rating_area) %>%
    filter(!is.na(county) | !is.na(zip3))
}
parse_gra_text <- function(pg) {                                  # fallback: "Rating Area 3 Lake" lines
  lines <- pg %>% html_text2() %>% str_split("\n") %>% unlist() %>% str_squish()
  hit <- str_match(lines, "^(Rating Area\\s+\\d+)\\s+(.+)$")
  hit <- hit[!is.na(hit[, 1]), , drop = FALSE]
  if (nrow(hit) == 0) return(NULL)
  tibble(rating_area = hit[, 2], county = hit[, 3], zip3 = NA_character_)
}
scrape_state <- function(st) {
  pg <- tryCatch(read_html(gra_url(st)), error = function(e) NULL)
  if (is.null(pg)) { message(st, ": page could not be read"); return(NULL) }
  tabs <- tryCatch(html_table(pg), error = function(e) list())
  out <- map(tabs, parse_gra_table) %>% compact()
  out <- if (length(out) > 0) out[[1]] else parse_gra_text(pg)    # first table (Nebraska: individual market)
  if (is.null(out) || nrow(out) == 0) { message(st, ": no rating-area table parsed"); return(NULL) }
  out %>% mutate(state = st, rating_area = paste("Rating Area", str_extract(rating_area, "\\d+")))
}

if (!file.exists(xw_file)) {
  cat("Building county -> rating-area crosswalk from CMS pages (cached afterwards)...\n")
  raw_xw <- map(sort(unique(ra_by_state$state)), function(st) { Sys.sleep(0.5); scrape_state(st) }) %>% bind_rows()
  # states that rate by ZIP, or where county names are missing, cannot be assigned at the county level
  no_county <- raw_xw %>% group_by(state) %>% summarise(all_missing = all(is.na(county)), .groups = "drop") %>% filter(all_missing)
  if (nrow(no_county) > 0) message("No county names for (rated by ZIP; left out): ", paste(no_county$state, collapse = ", "))
  xw_new <- raw_xw %>% filter(!is.na(county)) %>%
    mutate(key = norm_name(county)) %>%
    left_join(fips_lookup, by = c("state", "key"))
  bad <- xw_new %>% filter(is.na(fips)) %>% distinct(state, county)
  if (nrow(bad) > 0) { message("County names not matched to a FIPS code (fix in ", xw_manual, "):"); print(bad, n = Inf) }
  xw_new <- xw_new %>% filter(!is.na(fips)) %>% distinct(state, rating_area, fips)
  write_csv(xw_new, xw_file)
}
xw <- read_csv(xw_file, col_types = cols(.default = col_character()), show_col_types = FALSE)
if (file.exists(xw_manual)) {                               # manual fixes override scraped rows for the same county
  man <- read_csv(xw_manual, col_types = cols(.default = col_character()), show_col_types = FALSE)
  xw <- bind_rows(xw %>% filter(!fips %in% man$fips), man)
  cat(sprintf("Applied %d manual crosswalk rows\n", nrow(man)))
}
# A county appearing in more than one rating area (ZIP-split) cannot be assigned: set to NA
xw <- xw %>% distinct(state, rating_area, fips)
split_cty <- xw %>% count(fips) %>% filter(n > 1) %>% pull(fips)
if (length(split_cty) > 0) message(length(split_cty), " counties appear in more than one rating area; assigned NA")
xw <- xw %>% group_by(fips) %>% mutate(rating_area = if_else(n() > 1, NA_character_, rating_area)) %>% ungroup() %>% distinct()

# Validation: rating areas in the crosswalk vs those in the Rate PUF, by state
val <- xw %>% filter(!is.na(rating_area)) %>% group_by(state) %>%
  summarise(ra_crosswalk = n_distinct(rating_area), counties = n_distinct(fips), .groups = "drop") %>%
  full_join(ra_by_state %>% group_by(state) %>% summarise(ra_puf = n_distinct(rating_area), .groups = "drop"), by = "state") %>%
  mutate(ok = coalesce(ra_crosswalk == ra_puf, FALSE))
cat("\nCrosswalk validation (rating areas in crosswalk vs Rate PUF):\n"); print(val, n = Inf)
if (any(!val$ok)) warning("These states' rating areas do not match the Rate PUF; fix the crosswalk (",
                          xw_manual, ") before using their counties: ", paste(val$state[!val$ok], collapse = ", "))
bad_ra <- xw %>% filter(!is.na(rating_area)) %>% anti_join(ra_by_state, by = c("state", "rating_area"))
if (nrow(bad_ra) > 0) warning(nrow(bad_ra), " crosswalk rows use rating-area IDs that do not appear in the Rate PUF")

# ---- 3. Which counties does each silver plan serve? --------------------------------
if (!treat_partial_as_covered) sa <- sa %>% filter(is.na(PartialCounty) | PartialCounty != "Yes")
cat(sprintf("Partial-county service-area rows: %d (%s)\n", sum(sa$PartialCounty == "Yes", na.rm = TRUE),
            if (treat_partial_as_covered) "treated as covering the whole county" else "dropped"))
sa_cty   <- sa %>% filter(!is.na(County)) %>% transmute(issuer = IssuerId, sa_id = ServiceAreaId, fips = County)
sa_state <- sa %>% filter(CoverEntireState == "Yes") %>% distinct(state = StateCode, issuer = IssuerId, sa_id = ServiceAreaId)
state_cty <- xw %>% distinct(state, fips)

plan_cty <- bind_rows(
  silver %>% inner_join(sa_cty, by = c("issuer", "sa_id")) %>% select(plan_id, fips),
  silver %>% inner_join(sa_state, by = c("state", "issuer", "sa_id")) %>%
    inner_join(state_cty, by = "state", relationship = "many-to-many") %>% select(plan_id, fips)) %>%
  distinct()

# ---- 4. County benchmarks ---------------------------------------------------------------
nth2 <- function(x) { x <- sort(x); if (length(x) >= 2) x[2] else x[1] }   # ties keep the tied premium (IRS rule, PY18+)

bm <- plan_cty %>%
  inner_join(xw %>% filter(!is.na(rating_area)), by = "fips") %>%
  inner_join(silver %>% select(plan_id, ehb), by = "plan_id") %>%
  inner_join(rates, by = c("plan_id", "rating_area"), relationship = "many-to-many") %>%
  mutate(prem_ehb = rate * ehb) %>%
  group_by(state, fips, rating_area, age) %>%
  summarise(n_silver = n_distinct(plan_id),
            lcsp_total  = min(rate),
            slcsp_total = nth2(rate),                 # benchmark premium (total) - use for exposure
            slcsp_ehb   = nth2(prem_ehb),             # benchmark ranked on the EHB portion
            .groups = "drop")

# counties in the crosswalk with no silver plan (or no assigned rating area)
all_cty <- state_cty %>% left_join(xw %>% select(fips, rating_area), by = "fips") %>% distinct()
no_bm <- all_cty %>% anti_join(bm %>% filter(age == 40), by = "fips")
cat(sprintf("\nCounties with a benchmark (age 40): %d of %d in the crosswalk; %d without (no assigned rating area or no silver plan)\n",
            n_distinct(bm$fips), n_distinct(all_cty$fips), nrow(no_bm)))
cat("Number of silver plans per county (age 40):\n"); print(summary(bm$n_silver[bm$age == 40]))
cat("Counties with only one silver plan (benchmark = that plan):", sum(bm$n_silver[bm$age == 40] == 1), "\n")

write_csv(bm, file.path(out_dir, sprintf("county_benchmarks_%d.csv", py)))
cat(sprintf("Wrote %s\n", file.path(out_dir, sprintf("county_benchmarks_%d.csv", py))))

# ---- 5. Sanity check against the state-level benchmark file used in the paper ---------------------
if (file.exists(state_bench_file)) {
  st_lookup <- tibble(location = c(state.name, "District of Columbia"), state = c(state.abb, "DC"))
  sb <- read_csv(state_bench_file, skip = 2, show_col_types = FALSE, name_repair = "minimal") %>%
    setNames(c("location", "bp")) %>% mutate(bp = parse_number(bp)) %>% inner_join(st_lookup, by = "location")
  chk <- bm %>% filter(age == 40) %>% group_by(state) %>%
    summarise(mean_county_slcsp = mean(slcsp_total), n_counties = n(), .groups = "drop") %>%
    left_join(sb %>% select(state, state_file_bp = bp), by = "state") %>%
    mutate(diff = mean_county_slcsp - state_file_bp)
  cat("\nUnweighted mean of county benchmarks (age 40) vs the state benchmark file:\n"); print(chk, n = Inf)
  cat("Large gaps can be legitimate (the state file may be population-weighted or use a different\n",
      "age or premium measure), but a systematic offset deserves a look before you use the county file.\n")
}