# ==============================================================================
# build_county_benchmarks_landscape.R
#
# County-level, age-specific benchmark premiums (second-lowest-cost silver plan)
# for plan year 2025, built on the CMS QHP Landscape file (Individual Market Medical).
#
# The Landscape file lists every plan offered in each county, with the county's FIPS
# code, the plan's standard-component ID, its metal level and its RATING AREA. That
# gives the county -> rating-area link the PUFs lack. Premiums come from either
#   (a) the Landscape file's own "Premium Adult Individual Age ..." columns, if the file
#       has them (they may be hidden inside a collapsed Excel column group), or
#   (b) the Rate PUF, joined on plan ID x rating area x age, if it does not.
#
# Download (Individual Market Medical, PY2025):
#   https://data.healthcare.gov/datafile/py2025/individual_market_medical.zip
# Save it in data/ (zip, xlsx or csv all work). For option (b) also keep
# data/puf2025/Rate_PUF.csv.
#
# Alaska: CMS reports the rating area with the county's largest population.
#
# Output: data/county_benchmarks_2025.csv   (read by section 4c of final_analysis_script.R)
# Packages: tidyverse, readxl
# ==============================================================================
library(tidyverse)
library(readxl)

landscape_file   <- "data/Individual_Market_Medical.xlsx"
rate_puf_file    <- "data/puf2025/Rate_PUF.csv"
out_file         <- "data/county_benchmarks_2025.csv"
state_bench_file <- "data/2025_benchmark_premiums.csv"       # optional sanity comparison
ages             <- c(21, 27, 30, 40, 50, 60)                 # the ages the Landscape file reports

# ---- 1. Read (the file has a banner row above the real header) ------------------------------
path <- landscape_file
if (str_detect(path, regex("\\.zip$", ignore_case = TRUE))) {
  td <- tempfile(); dir.create(td); unzip(path, exdir = td)
  f <- list.files(td, pattern = "\\.(xlsx|xls|csv)$", full.names = TRUE, recursive = TRUE, ignore.case = TRUE)
  stopifnot(length(f) >= 1)
  path <- f[which.max(file.size(f))]
}
cat("Reading", basename(path), "...\n")
raw <- if (str_detect(path, regex("\\.csv$", ignore_case = TRUE))) {
  read_csv(path, col_names = FALSE, col_types = cols(.default = col_character()), show_col_types = FALSE)
} else {
  read_excel(path, col_names = FALSE, col_types = "text", .name_repair = "minimal")
}
hdr <- which(apply(raw, 1, function(r) any(str_squish(r) == "State Code", na.rm = TRUE)))[1]
if (is.na(hdr)) stop("Could not find the header row (a cell equal to 'State Code').")
nm <- str_squish(as.character(unlist(raw[hdr, ])))
blank <- is.na(nm) | nm == ""
nm[blank] <- paste0("blank_", seq_along(nm))[blank]
L <- raw[(hdr + 1):nrow(raw), ]
names(L) <- make.unique(nm)
L <- L %>% filter(!is.na(.data[["State Code"]]))
cat(sprintf("Read %s plan-county rows; %d columns\n", format(nrow(L), big.mark = ","), ncol(L)))

pick <- function(pattern, what, optional = FALSE) {
  hit <- names(L)[str_detect(names(L), regex(pattern, ignore_case = TRUE))]
  if (length(hit) == 0) {
    if (optional) return(NA_character_)
    stop(sprintf("Could not find a column for %s. Columns are:\n  %s", what, paste(names(L), collapse = "\n  ")))
  }
  hit[1]
}
c_state <- pick("^state code", "state")
c_fips  <- pick("fips", "county FIPS code")
c_metal <- pick("^metal", "metal level")
c_plan  <- pick("^plan id", "plan ID (standard component)")
c_ra    <- pick("^rating area", "rating area")
c_ehb   <- pick("^ehb", "EHB percent of total premium", optional = TRUE)
c_child <- pick("child only", "child-only offering", optional = TRUE)

# ---- 2. Silver plans by county ---------------------------------------------------------------------
fips_raw <- L[[c_fips]]
fips <- if (all(nchar(fips_raw[!is.na(fips_raw)]) <= 3)) {
  st <- tigris::fips_codes %>% distinct(state, state_code)
  paste0(st$state_code[match(L[[c_state]], st$state)], str_pad(fips_raw, 3, pad = "0"))
} else str_pad(fips_raw, 5, pad = "0")

d <- tibble(state = L[[c_state]], fips = fips,
            metal = str_to_lower(L[[c_metal]]), plan_id = L[[c_plan]],
            rating_area = L[[c_ra]],
            child_only = if (is.na(c_child)) "" else L[[c_child]],
            ehb = if (is.na(c_ehb)) 1 else parse_number(L[[c_ehb]]))
d$ehb <- if_else(d$ehb > 1.5, d$ehb / 100, d$ehb)               # "99.28%" -> 0.9928
silver <- d %>%
  filter(metal == "silver", child_only != "Allows Child-Only") %>%   # child-only plans are not adult benchmarks
  distinct(fips, plan_id, .keep_all = TRUE)
cat(sprintf("Silver plan-county rows: %s (%d counties, %d plans)\n",
            format(nrow(silver), big.mark = ","), n_distinct(silver$fips), n_distinct(silver$plan_id)))

# ---- 3. Premiums ------------------------------------------------------------------------------------
age_cols <- names(L)[str_detect(names(L), regex("premium.*adult.*individual.*age\\s*\\d+", ignore_case = TRUE))]
if (length(age_cols) > 0) {
  cat("Using premiums from the Landscape file:", paste(age_cols, collapse = " | "), "\n")
  a <- as.integer(str_extract(age_cols, "\\d+\\s*$"))
  prem <- map_dfc(set_names(age_cols, paste0("p", a)), ~ parse_number(L[[.x]]))
  base <- bind_cols(tibble(fips = fips, plan_id = L[[c_plan]]), prem) %>%
    distinct(fips, plan_id, .keep_all = TRUE)
  long <- silver %>% inner_join(base, by = c("fips", "plan_id")) %>%
    pivot_longer(matches("^p\\d+$"), names_to = "age", names_prefix = "p", values_to = "prem") %>%
    mutate(age = as.integer(age))
} else {
  message("No premium columns found in the Landscape file (they may sit in a collapsed Excel group). ",
          "Using Rate PUF premiums joined on plan ID x rating area x age.")
  rates <- read_csv(rate_puf_file,
                    col_select = c(PlanId, RatingAreaId, Age, IndividualRate, RateEffectiveDate),
                    col_types = cols(.default = col_character()), show_col_types = FALSE, progress = FALSE) %>%
    filter(PlanId %in% silver$plan_id, Age %in% as.character(ages)) %>%
    mutate(prem = as.numeric(IndividualRate), eff = as.Date(RateEffectiveDate), age = as.integer(Age)) %>%
    filter(!is.na(prem), prem > 0, prem < 9999) %>%
    group_by(PlanId, RatingAreaId, age) %>% slice_min(eff, n = 1, with_ties = FALSE) %>% ungroup() %>%
    transmute(plan_id = PlanId, rating_area = RatingAreaId, age, prem)
  long <- silver %>% inner_join(rates, by = c("plan_id", "rating_area"), relationship = "many-to-many")
  cat(sprintf("Silver plans without a matching Rate PUF row: %d\n",
              n_distinct(silver$plan_id) - n_distinct(long$plan_id)))
}

# ---- 4. Benchmarks -----------------------------------------------------------------------------------
nth2 <- function(x) { x <- sort(x); if (length(x) >= 2) x[2] else x[1] }     # ties keep the tied premium

bm <- long %>%
  filter(!is.na(prem), prem > 0) %>%
  group_by(state, fips, age) %>%
  summarise(rating_area = first(rating_area), n_silver = n_distinct(plan_id),
            lcsp_total = min(prem), slcsp_total = nth2(prem), slcsp_ehb = nth2(prem * ehb),
            .groups = "drop")

cat(sprintf("\nCounties with a benchmark: %d in %d states\n", n_distinct(bm$fips), n_distinct(bm$state)))
cat("Silver plans per county (age 40):\n"); print(summary(bm$n_silver[bm$age == 40]))
cat("Counties with a single silver plan:", sum(bm$n_silver[bm$age == 40] == 1), "\n")
cat(sprintf("Rating areas present: %d\n", n_distinct(paste(bm$state, bm$rating_area))))

dir.create(dirname(out_file), showWarnings = FALSE)
write_csv(bm, out_file)
cat("Wrote", out_file, "\n")

# ---- 5. Sanity check against the state-level benchmark file ---------------------------------------------------
if (file.exists(state_bench_file)) {
  st_lookup <- tibble(location = c(state.name, "District of Columbia"), state = c(state.abb, "DC"))
  sb <- read_csv(state_bench_file, skip = 2, show_col_types = FALSE, name_repair = "minimal") %>%
    setNames(c("location", "bp")) %>% mutate(bp = parse_number(bp)) %>% inner_join(st_lookup, by = "location")
  chk <- bm %>% filter(age == 40) %>% group_by(state) %>%
    summarise(mean_county_slcsp = mean(slcsp_total), n_counties = n(), .groups = "drop") %>%
    left_join(sb %>% select(state, state_file_bp = bp), by = "state") %>%
    mutate(diff = mean_county_slcsp - state_file_bp)
  cat("\nUnweighted mean of county benchmarks (age 40) vs the state benchmark file:\n"); print(chk, n = Inf)
}
