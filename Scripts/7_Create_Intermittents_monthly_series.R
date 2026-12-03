# ============================================================
# EDM -> HYPE Intermittent PSMonthlySeries
#
# Builds monthly intermittent point-source discharge series
# from annual EDM returns (collated ib script 6), 
# default Flow and concentrations and events triggered by daily rainfall.
#
# Key assumptions:
# - Only intermittent consents with matched EDM returns are used.
# - Distinct asset-level (outlets) returns are aggregated by EA region, permit,
#   SUBID and reporting year; Spills and Duration are summed.
# - Script 6 supplies PerReport_analysis, Duration_analysis,
#   Spills_analysis and Performance_usable
# - If Spills_analysis is missing but Duration_analysis is available,
#   infer spills as round(Duration_analysis / 12) at asset level.
# - If Duration_analysis is missing but Spills_analysis is available,
#   Script 6 has already applied its 24-hours-per-spill assumption.
# - Historical years from 2000 onwards are reconstructed using
#   each site's mean annual reported spill count.
# - Spill dates are selected from the highest rainfall days that fall
#   within a valid consent period for that site/permit/year.
# - Rainfall is processed one year and one site/permit at a time; no
#   all-years rainfall-by-consent-version table is constructed.
# - Unusable or unreliable duration values use a historical mean
#   duration per spill, falling back to 24 hours where necessary.
# - Flow and concentration values are consent/default values.
# - Monthly concentrations are discharge-volume-weighted.
# - Months with no recorded/estimated discharge are represented by zero.
#
# This script always runs when called and rebuilds the outputs
# from the current canonical input datasets.
# ============================================================

# ============================================================
# Config and packages
# ============================================================

if (!require(pacman)) install.packages("pacman")
pacman::p_load(
  here,
  tidyverse,
  rnrfa,
  progressr,
  data.table
)

available_cores <- parallel::detectCores(logical = FALSE)
if (is.na(available_cores)) available_cores <- 2L
setDTthreads(threads = max(1L, available_cores - 1L))

message("🟢 Starting revised EDM -> HYPE intermittent timeseries processing...")
flush.console()

subdir <- here("PointSourceData", "Discharges")
out_dir <- file.path(subdir, "data_out")

required_inputs <- c(
  file.path(out_dir, "EDM_returns_collated", "EDM_returns_collated.rds"),
  file.path(out_dir, "All_intermittent_consents.csv"),
  here("ForcingData", "Rainfall", "Pobs.txt"),
  file.path(out_dir, "WQ_PSData_lut.txt")
)

missing_inputs <- required_inputs[!file.exists(required_inputs)]
if (length(missing_inputs) > 0L) {
  stop(
    "Missing required input files for Script 7:\n",
    paste(" -", missing_inputs, collapse = "\n")
  )
}

# ============================================================
# Helper functions
# ============================================================

stop_if_missing_columns <- function(x, required, object_name) {
  missing <- setdiff(required, names(x))
  if (length(missing) > 0L) {
    stop(
      "❌ ", object_name, " is missing required column(s): ",
      paste(missing, collapse = ", ")
    )
  }
}

as_date_safe <- function(x) {
  if (inherits(x, "Date")) return(as.Date(x))
  if (inherits(x, "POSIXt")) return(as.Date(x))
  x_chr <- trimws(as.character(x))
  out <- suppressWarnings(as.Date(x_chr))
  for (fmt in c("%d/%m/%Y", "%d-%m-%Y", "%Y/%m/%d", "%Y%m%d")) {
    missing <- is.na(out) & !is.na(x_chr) & nzchar(x_chr)
    if (!any(missing)) break
    out[missing] <- suppressWarnings(as.Date(x_chr[missing], format = fmt))
  }
  out
}

first_non_missing <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0L) return(NA)
  x[[1L]]
}

# ============================================================
# Load and standardise EDM returns
# ============================================================

message("📥 Loading collated EDM returns ...")
flush.console()

edm_file <- file.path(out_dir, "EDM_returns_collated", "EDM_returns_collated.rds")
EDM_raw <- read_rds(edm_file)

stop_if_missing_columns(
  EDM_raw,
  c(
    "PERMIT_NUMBER", "Water_Company_Name", "Return_yr",
    "PerReport_analysis", "Spills_analysis", "Duration_analysis",
    "Performance_usable"
  ),
  "EDM returns from Script 6"
)

EDM_data <- as.data.table(copy(EDM_raw))
EDM_data[, PERMIT_NUMBER := trimws(as.character(PERMIT_NUMBER))]
EDM_data[tolower(PERMIT_NUMBER) %chin% c("", "null", "na"), PERMIT_NUMBER := NA_character_]
EDM_data[, Water_Company_Name := toupper(trimws(as.character(Water_Company_Name)))]
EDM_data[, EA_REGION := fcase(
  Water_Company_Name %chin% c("WESSEX WATER", "SOUTH WEST WATER"), "SW",
  Water_Company_Name == "SOUTHERN WATER", "SO",
  Water_Company_Name == "THAMES WATER", "TH",
  Water_Company_Name == "ANGLIAN WATER", "AN",
  Water_Company_Name == "SEVERN TRENT WATER", "MI",
  Water_Company_Name %chin% c("YORKSHIRE WATER", "NORTHUMBRIAN WATER"), "NE",
  Water_Company_Name == "UNITED UTILITIES", "NW",
  default = "NRW"
)]
EDM_data[, Return_yr := suppressWarnings(as.integer(as.character(Return_yr)))]
EDM_data[, Performance_usable := as.logical(as.character(Performance_usable))]

# Use Script 6 analysis fields directly. Keep the original reported
# fields untouched for downstream QA and traceability.
EDM_data[, `:=`(
  PerReport_analysis = suppressWarnings(as.numeric(as.character(PerReport_analysis))),
  Spills_analysis = suppressWarnings(as.numeric(as.character(Spills_analysis))),
  Duration_analysis_hours = suppressWarnings(as.numeric(as.character(Duration_analysis)))
)]

# Script 6 marks records with no usable performance information. Apply
# that flag here, then retain only returns meeting the reporting threshold.
# A missing spill count with a reported duration is inferred at asset
# level using 12 hours per spill, rounded to the nearest whole spill.
n_all_missing_performance <- EDM_data[
  is.na(Performance_usable) | !as.logical(Performance_usable), .N
]
EDM_data <- EDM_data[
  !is.na(Performance_usable) & as.logical(Performance_usable)
]

EDM_data[, Spills_inferred_from_duration := FALSE]
EDM_data[
  (is.na(Spills_analysis) | !is.finite(Spills_analysis) | Spills_analysis < 0) &
    !is.na(Duration_analysis_hours) & is.finite(Duration_analysis_hours) &
    Duration_analysis_hours >= 0,
  `:=`(
    Spills_analysis = round(Duration_analysis_hours / 12),
    Spills_inferred_from_duration = TRUE
  )
]

# Invalid analysis values are retained as missing rather than treated as
# zero. Duration_analysis already includes Script 6's 24h/spill rule.
EDM_data[!is.finite(Spills_analysis) | Spills_analysis < 0, Spills_analysis := NA_real_]
EDM_data[!is.finite(Duration_analysis_hours) | Duration_analysis_hours < 0,
         Duration_analysis_hours := NA_real_]

EDM_data <- EDM_data[
  !is.na(PERMIT_NUMBER) &
    !is.na(Return_yr) &
    !is.na(PerReport_analysis) &
    is.finite(PerReport_analysis) &
    PerReport_analysis >= 90
]

# Script 6 has already deduplicated source representations. This final
# exact-row safeguard does not collapse distinct assets with equal values.
EDM_data <- unique(EDM_data)

if (nrow(EDM_data) == 0L) stop("❌ No usable EDM returns remain after Script 6 flag and PerReport filtering.")

# ============================================================
# Load and standardise intermittent consents
# ============================================================

message("📥 Loading intermittent consents ...")
flush.console()

consent_file <- file.path(out_dir, "All_intermittent_consents.csv")
int_consents <- fread(consent_file, na.strings = c("", "NA", "NULL"), encoding = "UTF-8")

stop_if_missing_columns(
  int_consents,
  c(
    "PERMIT_NUMBER", "EA_REGION", "SUBID", "DISCHARGE_NGR",
    "EFFECTIVE_DATE", "REVOCATION_DATE", "OUTLET_GRID_REF",
    "Flow_m3s", "G1_cfu_ml"
  ),
  "Intermittent consents"
)

int_consents[, `:=`(
  PERMIT_NUMBER = as.character(PERMIT_NUMBER),
  EA_REGION = as.character(EA_REGION),
  SUBID = as.integer(SUBID),
  EFFECTIVE_DATE = as_date_safe(EFFECTIVE_DATE),
  REVOCATION_DATE = as_date_safe(REVOCATION_DATE)
)]

# Treat an absent revocation date as an open consent period.
int_consents[is.na(REVOCATION_DATE), REVOCATION_DATE := as.Date("9999-12-31")]

# Identify all consent default determinands from Flow_m3s to G1_cfu_ml.
consent_names <- names(int_consents)
flow_idx <- match("Flow_m3s", consent_names)
g1_idx <- match("G1_cfu_ml", consent_names)
if (is.na(flow_idx) || is.na(g1_idx) || flow_idx > g1_idx) {
  stop("❌ Could not identify the complete default determinand range Flow_m3s:G1_cfu_ml.")
}
det_cols <- consent_names[flow_idx:g1_idx]

for (nm in det_cols) {
  int_consents[, (nm) := suppressWarnings(as.numeric(get(nm)))]
}

# Retain only the fields required downstream. Distinct consent
# versions remain separate so the correct defaults can be applied
# to dates falling within each version's validity period.
consent_cols <- unique(c(
  "EA_REGION", "PERMIT_NUMBER", "SUBID", "DISCHARGE_NGR",
  "OUTLET_GRID_REF", "EFFECTIVE_DATE", "REVOCATION_DATE", det_cols
))
consent_lut <- unique(int_consents[, ..consent_cols])
consent_lut <- consent_lut[
  !is.na(SUBID) & !is.na(PERMIT_NUMBER) & !is.na(EFFECTIVE_DATE)
]

if (nrow(consent_lut) == 0L) stop("❌ No usable intermittent consent records were found.")

# ============================================================
# Match EDM returns to consented sites
# ============================================================

message("🔗 Matching EDM returns to intermittent consents ...")
flush.console()

consent_keys <- unique(consent_lut[, .(EA_REGION, PERMIT_NUMBER, SUBID)])
EDM_site_returns <- merge(
  EDM_data,
  consent_keys,
  by = c("EA_REGION", "PERMIT_NUMBER"),
  allow.cartesian = TRUE,
  all = FALSE
)

if (nrow(EDM_site_returns) == 0L) {
  stop("❌ No EDM returns matched to intermittent consents.")
}

# Consent versions can repeat a permit/SUBID key, so use unique keys
# before joining. Each retained EDM row represents an asset-level
# annual return (or a distinct legacy return where asset IDs were not
# supplied by the reporting template).
EDM_site_returns <- unique(EDM_site_returns)

# Script 6 has already populated Duration_analysis (including its
# 24h-per-spill assumption). Missing spill counts with reported duration
# were inferred above at asset level using 12h per spill.
EDM_site_returns[, asset_spills_valid :=
                   !is.na(Spills_analysis) & is.finite(Spills_analysis) & Spills_analysis >= 0
]
EDM_site_returns[, asset_duration_reported_valid :=
                   !is.na(Duration_analysis_hours) & is.finite(Duration_analysis_hours) & Duration_analysis_hours >= 0
]
EDM_site_returns[, asset_duration_valid := asset_duration_reported_valid]

EDM_s <- EDM_site_returns[
  , .(
    n_asset_records = .N,
    n_assets_with_spills = sum(asset_spills_valid),
    n_assets_spills_inferred_from_duration = sum(Spills_inferred_from_duration, na.rm = TRUE),
    n_assets_with_duration = sum(asset_duration_valid),
    n_assets_missing_spills = sum(!asset_spills_valid),
    n_assets_missing_duration = sum(!asset_duration_valid),
    # Sum only when every retained asset has a valid value. Missing
    # assets are not silently omitted from permit-level totals.
    Spills = if (all(asset_spills_valid)) sum(Spills_analysis) else NA_real_,
    Duration = if (all(asset_duration_valid)) sum(Duration_analysis_hours) else NA_real_,
    PerReport_min = suppressWarnings(min(PerReport_analysis, na.rm = TRUE)),
    PerReport_max = suppressWarnings(max(PerReport_analysis, na.rm = TRUE))
  ),
  by = .(EA_REGION, PERMIT_NUMBER, SUBID, Return_yr)
]
EDM_s[!is.finite(PerReport_min), PerReport_min := NA_real_]
EDM_s[!is.finite(PerReport_max), PerReport_max := NA_real_]

# Asset aggregation diagnostics make the sum operation auditable.
asset_aggregation_qa <- copy(EDM_s)
fwrite(
  asset_aggregation_qa,
  file.path(out_dir, "EDM_asset_aggregation_QA.txt"),
  sep = "\t", na = ""
)

# Count and duration fields below now represent permit/SUBID/year totals.
# Keep only valid, non-negative annual spill counts when calculating
# the long-term site/permit average. Zero-spill years are valid.
spill_average_lut <- EDM_s[
  !is.na(Spills) & is.finite(Spills) & Spills >= 0,
  .(
    av_days_active = round(mean(Spills)),
    n_valid_spill_years = .N,
    first_edm_year = min(Return_yr),
    last_edm_year = max(Return_yr)
  ),
  by = .(EA_REGION, PERMIT_NUMBER, SUBID)
]

if (nrow(spill_average_lut) == 0L) {
  stop("❌ No valid annual EDM spill counts are available to estimate historical activity.")
}

# Duration reliability and historical duration per spill.
# Duration is in hours and is summed across assets above. A valid total
# cannot exceed 24 hours per spill. Zero duration with positive spills
# is treated as unreliable, while zero spills is not used to estimate
# duration per event.
EDM_s[, Duration_reliable :=
        !is.na(Duration) & is.finite(Duration) & Duration >= 0 &
        !is.na(Spills) & is.finite(Spills) & Spills >= 0 &
        Duration <= Spills * 24 &
        !(Duration == 0 & Spills > 0)
]
EDM_s[, duration_per_spill := fifelse(
  Duration_reliable & Spills > 0,
  Duration / Spills,
  NA_real_
)]

duration_lut <- EDM_s[
  !is.na(duration_per_spill) & is.finite(duration_per_spill),
  .(
    av_duration_per_spill = mean(duration_per_spill),
    n_reliable_duration_years = .N
  ),
  by = .(EA_REGION, PERMIT_NUMBER, SUBID)
]

site_permit_lut <- merge(
  spill_average_lut,
  duration_lut,
  by = c("EA_REGION", "PERMIT_NUMBER", "SUBID"),
  all.x = TRUE
)
site_permit_lut[is.na(av_duration_per_spill), av_duration_per_spill := 24]
site_permit_lut[is.na(n_reliable_duration_years), n_reliable_duration_years := 0L]

# Only site/permit combinations with at least one valid EDM spill
# count can be reconstructed. Keep a diagnostic for matched sites
# that have no valid spill count.
all_matched_sites <- unique(EDM_site_returns[, .(EA_REGION, PERMIT_NUMBER, SUBID)])
no_valid_spill_sites <- fsetdiff(all_matched_sites, site_permit_lut[, .(EA_REGION, PERMIT_NUMBER, SUBID)])
fwrite(
  no_valid_spill_sites,
  file.path(out_dir, "EDM_sites_without_valid_spill_counts.txt"),
  sep = "\t"
)

# Write a compact record of EDM returns used.
edm_used <- merge(
  EDM_s,
  site_permit_lut,
  by = c("EA_REGION", "PERMIT_NUMBER", "SUBID"),
  all.x = TRUE
)
fwrite(edm_used, file.path(out_dir, "EDM_data_used.txt"), sep = "\t", na = "")

if (nrow(site_permit_lut) == 0L) stop("❌ No site/permit combinations are available for processing.")

message(
  "✅ Matched EDM site/permit combinations: ", nrow(site_permit_lut),
  " (excluded without valid spill counts: ", nrow(no_valid_spill_sites), ")"
)
flush.console()

# ============================================================
# Load rainfall and create historical site/permit/year grid
# ============================================================

message("🌧️ Loading daily rainfall from 2000 onwards ...")
flush.console()

pobs_path <- here("ForcingData", "Rainfall", "Pobs.txt")
site_subids <- sort(unique(site_permit_lut$SUBID))
pobs_header <- names(fread(pobs_path, nrows = 0L, check.names = FALSE))
subid_cols <- intersect(as.character(site_subids), pobs_header)
missing_pobs_subids <- setdiff(as.character(site_subids), subid_cols)
if (length(subid_cols) == 0L) stop("❌ None of the matched EDM SUBIDs were found in Pobs.txt.")

pobs <- fread(
  pobs_path,
  select = c("DATE", subid_cols),
  check.names = FALSE
)
pobs[, DATE := as.IDate(DATE)]
pobs <- pobs[!is.na(DATE) & DATE >= as.IDate("2000-01-01")]
pobs[, Year := as.integer(format(DATE, "%Y"))]

pobs_long <- melt(
  pobs,
  id.vars = c("DATE", "Year"),
  variable.name = "SUBID",
  value.name = "P_mm",
  variable.factor = FALSE
)
pobs_long[, SUBID := as.integer(SUBID)]
pobs_long[, P_mm := suppressWarnings(as.numeric(P_mm))]
pobs_long <- pobs_long[!is.na(P_mm) & is.finite(P_mm)]

if (nrow(pobs_long) == 0L) stop("❌ No usable rainfall observations were found from 2000 onwards.")

years_to_process <- seq(2000L, max(pobs_long$Year), by = 1L)

# Expand every EDM site/permit combination to every rainfall year.
site_year_grid <- CJ(
  site_row = seq_len(nrow(site_permit_lut)),
  Year = years_to_process,
  unique = TRUE
)
site_year_grid <- cbind(
  site_year_grid,
  site_permit_lut[site_year_grid$site_row]
)
site_year_grid[, site_row := NULL]

# Add annual permit/SUBID totals. Years with no complete reported
# spill total use the site's mean annual reported spill count.
EDM_year_lookup <- copy(EDM_s)
EDM_year_lookup[, Year := as.integer(Return_yr)]
EDM_year_lookup <- EDM_year_lookup[, .(
  EA_REGION, PERMIT_NUMBER, SUBID, Year, Spills, Duration,
  Duration_reliable, n_asset_records, n_assets_with_spills,
  n_assets_spills_inferred_from_duration, n_assets_with_duration,
  n_assets_missing_spills, n_assets_missing_duration
)]

site_year_grid <- merge(
  site_year_grid,
  EDM_year_lookup,
  by = c("EA_REGION", "PERMIT_NUMBER", "SUBID", "Year"),
  all.x = TRUE,
  sort = FALSE
)
site_year_grid[, `:=`(
  reported_spills_valid = !is.na(Spills) & is.finite(Spills) & Spills >= 0,
  reported_duration_valid = !is.na(Duration) & is.finite(Duration) & Duration >= 0,
  selection_days = fifelse(
    !is.na(Spills) & is.finite(Spills) & Spills >= 0,
    Spills,
    as.numeric(av_days_active)
  )
)]
site_year_grid[, selection_days := pmax(0, round(selection_days))]
site_year_grid[, historical_estimate := !reported_spills_valid]

# If the annual spill count is missing but total duration is reported,
# use the historical spill estimate to distribute the annual duration
# over selected event days, provided it implies <=24 hours per event.
site_year_grid[, annual_duration_per_spill := fifelse(
  !reported_spills_valid & reported_duration_valid & selection_days > 0 &
    Duration <= selection_days * 24 & Duration > 0,
  Duration / selection_days,
  NA_real_
)]

# Retain only site-years with a positive estimated number of active
# days. Zero-spill site-years correctly contribute no daily records.
site_year_grid <- site_year_grid[selection_days > 0 & is.finite(selection_days)]

# ============================================================
# Select top rainfall days within consent-valid periods
# ============================================================

message("🌧️ Selecting rainfall proxy dates within consent periods, year-by-year ...")
flush.console()

# Keep a small index of consent validity windows by site/permit. This is
# only consent metadata (not rainfall-expanded), so its size is modest.
consent_windows <- unique(consent_lut[, .(
  EA_REGION, PERMIT_NUMBER, SUBID,
  EFFECTIVE_DATE = as.IDate(EFFECTIVE_DATE),
  REVOCATION_DATE = as.IDate(REVOCATION_DATE)
)])
setkey(consent_windows, EA_REGION, PERMIT_NUMBER, SUBID)

active_date_parts <- list()
part_i <- 0L

for (y in years_to_process) {
  message("  • Processing rainfall year ", y, " ...")
  flush.console()
  
  sy <- site_year_grid[Year == y]
  if (nrow(sy) == 0L) next
  
  rain_y <- pobs_long[Year == y, .(SUBID, DATE, P_mm)]
  if (nrow(rain_y) == 0L) next
  
  # Split the year's rainfall once by SUBID. Each permit at a SUBID then
  # reuses the same small rainfall vector, avoiding a cartesian join to
  # every consent version.
  rainfall_by_subid <- split(rain_y, by = "SUBID", keep.by = TRUE)
  site_rows_by_subid <- split(sy, by = "SUBID", keep.by = TRUE)
  
  for (sid_name in names(site_rows_by_subid)) {
    site_rows <- site_rows_by_subid[[sid_name]]
    rain_sub <- rainfall_by_subid[[sid_name]]
    if (is.null(rain_sub) || nrow(rain_sub) == 0L) next
    
    for (j in seq_len(nrow(site_rows))) {
      site_row <- site_rows[j]
      requested_n <- suppressWarnings(as.integer(round(site_row$selection_days[1L])))
      if (is.na(requested_n) || requested_n <= 0L) next
      
      # Retrieve only the validity windows for this exact site/permit.
      site_windows <- consent_windows[
        .(site_row$EA_REGION[1L], site_row$PERMIT_NUMBER[1L], site_row$SUBID[1L]),
        nomatch = 0L
      ]
      if (nrow(site_windows) == 0L) next
      
      # Restrict rainfall dates to the union of this permit's consent
      # windows before ranking rainfall. Overlapping windows do not
      # duplicate rainfall rows because eligibility is a logical mask.
      eligible <- rep(FALSE, nrow(rain_sub))
      for (k in seq_len(nrow(site_windows))) {
        eligible <- eligible | (
          rain_sub$DATE >= site_windows$EFFECTIVE_DATE[k] &
            rain_sub$DATE <= site_windows$REVOCATION_DATE[k]
        )
      }
      
      eligible_rain <- rain_sub[eligible]
      if (nrow(eligible_rain) == 0L) next
      
      setorder(eligible_rain, -P_mm, DATE)
      n_take <- min(nrow(eligible_rain), requested_n)
      selected_rain <- eligible_rain[seq_len(n_take)]
      
      # Carry annual EDM/historical duration fields forward with the
      # selected event dates. Consent defaults are attached afterwards,
      # only to this much smaller selected-event table.
      selected_part <- site_row[rep(1L, n_take)]
      selected_part[, `:=`(
        DATE = selected_rain$DATE,
        P_mm = selected_rain$P_mm
      )]
      
      part_i <- part_i + 1L
      active_date_parts[[part_i]] <- selected_part
    }
  }
  
  rm(sy, rain_y, rainfall_by_subid, site_rows_by_subid)
  gc(verbose = FALSE)
}

if (length(active_date_parts) == 0L) {
  stop("❌ No rainfall observations were found within valid consent periods for the selected site/permit/years.")
}

active_dates <- rbindlist(active_date_parts, use.names = TRUE, fill = TRUE)
rm(active_date_parts, consent_windows)

# Attach consent versions/default values only to the selected rainfall
# events. This join is intentionally small compared with the former
# all-years rainfall x consent-version expansion.
active_dates <- merge(
  active_dates,
  consent_lut,
  by = c("EA_REGION", "PERMIT_NUMBER", "SUBID"),
  all = FALSE,
  allow.cartesian = TRUE,
  sort = FALSE
)
active_dates <- active_dates[
  DATE >= as.IDate(EFFECTIVE_DATE) & DATE <= as.IDate(REVOCATION_DATE)
]
active_dates <- unique(active_dates)

if (nrow(active_dates) == 0L) {
  stop("❌ Selected rainfall dates could not be matched to valid consent versions.")
}

setorderv(
  active_dates,
  c(
    "EA_REGION",
    "PERMIT_NUMBER",
    "SUBID",
    "DATE",
    "EFFECTIVE_DATE"
  ),
  c(1L, 1L, 1L, 1L, -1L)
)

active_dates <- unique(
  active_dates,
  by = c("EA_REGION", "PERMIT_NUMBER", "SUBID", "DATE")
)

if (nrow(active_dates) == 0L) {
  stop("❌ Rainfall-based active date selection returned no records.")
}
# ============================================================
# Estimate duration for each selected active day
# ============================================================

message("⏱️ Estimating spill durations ...")
flush.console()

active_dates[, spill_duration_hours := fcase(
  reported_spills_valid & Spills == 0, 0,
  reported_spills_valid & Duration_reliable & Spills > 0, Duration / Spills,
  !reported_spills_valid & !is.na(annual_duration_per_spill) &
    is.finite(annual_duration_per_spill), annual_duration_per_spill,
  n_reliable_duration_years > 0L, av_duration_per_spill,
  default = 24
)]

active_dates[, duration_method := fcase(
  reported_spills_valid & Spills == 0, "Zero spills",
  reported_spills_valid & Duration_reliable & Spills > 0,
  "Script 6 analysis duration / asset-summed duration",
  !reported_spills_valid & !is.na(annual_duration_per_spill) &
    is.finite(annual_duration_per_spill), "Reported duration / historical spill estimate",
  n_reliable_duration_years > 0L, "Average reliable duration per spill",
  default = "Assumed 24 hours"
)]

if (anyNA(active_dates$spill_duration_hours) ||
    any(!is.finite(active_dates$spill_duration_hours)) ||
    any(active_dates$spill_duration_hours < 0) ||
    any(active_dates$spill_duration_hours > 24)) {
  stop("❌ Missing, non-finite or invalid estimated spill duration detected.")
}

duration_summary <- active_dates[
  , .(
    n_active_days = .N,
    n_script6_or_asset_summed_duration = sum(duration_method == "Script 6 analysis duration / asset-summed duration"),
    n_duration_from_historical_spill_estimate = sum(duration_method == "Reported duration / historical spill estimate"),
    n_historical_average_duration = sum(duration_method == "Average reliable duration per spill"),
    n_assumed_24h_duration = sum(duration_method == "Assumed 24 hours"),
    mean_spill_duration_hours = mean(spill_duration_hours),
    total_estimated_duration_hours = sum(spill_duration_hours),
    n_reliable_duration_years = first(n_reliable_duration_years)
  ),
  by = .(SUBID, PERMIT_NUMBER, Year)
]
fwrite(duration_summary, file.path(out_dir, "EDM_duration_statistics.txt"), sep = "\t")

spill_estimation_summary <- site_year_grid[
  , .(
    n_site_years = .N,
    n_years_using_reported_spills = sum(reported_spills_valid),
    n_years_using_historical_average = sum(historical_estimate),
    mean_selected_spill_days = mean(selection_days),
    max_selected_spill_days = max(selection_days)
  ),
  by = .(EA_REGION, PERMIT_NUMBER, SUBID)
]
fwrite(
  spill_estimation_summary,
  file.path(out_dir, "EDM_spill_estimation_summary.txt"),
  sep = "\t"
)

message("✅ Spill duration estimates complete; active daily records: ", nrow(active_dates))
flush.console()

# ============================================================
# Assign stable PSIDs to intermittent site-permit groups
# ============================================================

message("🔢 Assigning stable PSIDs ...")
flush.console()

# Load existing water-quality PSID lookup
psid_lut_file <- file.path(out_dir, "WQ_PSData_lut.txt")

if (!file.exists(psid_lut_file)) {
  stop("❌ WQ_PSData_lut.txt not found in: ", out_dir)
}

psid_lut <- fread(psid_lut_file)

stop_if_missing_columns(psid_lut, "PSID", "WQ_PSData_lut")

psid_lut[, PSID := as.integer(PSID)]

if (anyNA(psid_lut$PSID)) {
  stop("❌ Existing WQ_PSData_lut contains missing or invalid PSIDs.")
}

max_existing_psid <- if (nrow(psid_lut) > 0L) {
  max(psid_lut$PSID)
} else {
  0L
}

# Identify unique intermittent site-permit groups
site_permit_ids <- unique(
  active_dates[, .(SUBID, PERMIT_NUMBER)]
)

setorder(site_permit_ids, SUBID, PERMIT_NUMBER)

# Allocate new PSIDs sequentially above the existing maximum
site_permit_ids[, PSID := seq_len(.N) + max_existing_psid]

# Attach the newly allocated PSIDs to rainfall event dates
active_dates <- merge(
  active_dates,
  site_permit_ids,
  by = c("SUBID", "PERMIT_NUMBER"),
  all.x = TRUE,
  sort = FALSE
)

if (anyNA(active_dates$PSID)) {
  stop("❌ Failed to assign PSIDs to all intermittent discharge records.")
}

message(
  "🔢 PSIDs assigned to intermittent site-permit groups; ",
  "unique PSIDs: ", uniqueN(active_dates$PSID),
  " (existing maximum: ", max_existing_psid, ")"
)
flush.console()

# ============================================================
# Build outlet coordinate lookup and intermittent PSData LUT
# ============================================================

message("📍 Preparing intermittent PSData lookup ...")
flush.console()

OUTLET_XY <- rnrfa::osg_parse(int_consents$OUTLET_GRID_REF)
outlet_lut <- copy(int_consents[, .(SUBID, PERMIT_NUMBER)])
outlet_lut[, X := as.numeric(OUTLET_XY[[1L]])]
outlet_lut[, Y := as.numeric(OUTLET_XY[[2L]])]
outlet_lut <- unique(outlet_lut[, .(SUBID, PERMIT_NUMBER, X, Y)])

psid_xy <- merge(
  site_permit_ids,
  outlet_lut[, .(SUBID, PERMIT_NUMBER, X, Y)],
  by = c("SUBID", "PERMIT_NUMBER"),
  all.x = TRUE,
  sort = FALSE
)
if (anyNA(psid_xy$X) || anyNA(psid_xy$Y)) {
  warning("⚠️ One or more outlet coordinates could not be parsed; check int_PSData_lut.txt.")
}

intWQ_PSData_lut <- psid_xy[, .(
  PSID, SUBID, PERMIT_NUMBER, ps_type = 3L,
  ts_source = "Intermittent", X, Y
)]
fwrite(
  intWQ_PSData_lut,
  file.path(out_dir, "int_PSData_lut.txt"),
  sep = "\t",
  na = ""
)

# ============================================================
# Validate consent defaults and prepare daily discharge records
# ============================================================

message("🧪 Checking consent default flow and concentration values ...")
flush.console()

# The CSO flow and concentrations are assigned consent/default & must be
# present and finite for every selected active-day consent record.
missing_default_counts <- data.table(
  determinand = det_cols,
  n_missing = vapply(det_cols, function(nm) sum(is.na(active_dates[[nm]])), integer(1)),
  n_non_finite = vapply(det_cols, function(nm) sum(!is.na(active_dates[[nm]]) & !is.finite(active_dates[[nm]])), integer(1))
)
fwrite(
  missing_default_counts,
  file.path(out_dir, "EDM_default_value_QA.txt"),
  sep = "\t"
)

bad_defaults <- missing_default_counts[n_missing > 0L | n_non_finite > 0L]
if (nrow(bad_defaults) > 0L) {
  stop(
    "❌ Missing or non-finite consent/default flow or concentration values detected. ",
    "These are required model inputs, not missing monitoring observations. ",
    "See EDM_default_value_QA.txt."
  )
}

# Validate negative flow rates. Negative concentration defaults are
# also flagged because they are not physically meaningful here.
if (any(active_dates$Flow_m3s < 0)) stop("❌ Negative default Flow_m3s values detected.")
for (nm in setdiff(det_cols, "Flow_m3s")) {
  if (any(active_dates[[nm]] < 0)) {
    stop("❌ Negative default concentration value(s) detected in ", nm, ".")
  }
}

DT <- copy(active_dates)
DT[, DATE := as.IDate(DATE)]
DT[, date_hype := as.integer(format(DATE, "%Y%m"))]
DT[, month_start := as.Date(paste0(date_hype, "01"), format = "%Y%m%d")]
DT[, month_days := as.integer(
  seq.Date(month_start[1L], by = "month", length.out = 2L)[2L] - month_start[1L]
), by = date_hype]

# One active discharge record per PSID/day is required.
duplicate_active_days <- DT[, .N, by = .(PSID, DATE)][N > 1L]
if (nrow(duplicate_active_days) > 0L) {
  fwrite(duplicate_active_days, file.path(out_dir, "EDM_duplicate_active_days.txt"), sep = "\t")
  stop("❌ Duplicate PSID/DATE records detected; see EDM_duplicate_active_days.txt.")
}

DT[, discharge_volume_m3 := Flow_m3s * spill_duration_hours * 3600]
if (anyNA(DT$discharge_volume_m3) || any(!is.finite(DT$discharge_volume_m3)) || any(DT$discharge_volume_m3 < 0)) {
  stop("❌ Invalid daily discharge volume detected.")
}

# ============================================================
# Aggregate monthly flow
# ============================================================

DT_flow <- DT[
  , .(
    Value_unrounded = sum(discharge_volume_m3) /
      (unique(month_days) * 86400)
  ),
  by = .(date_hype, PSID, month_days)
]

# Retain unrounded values for validation, round output to 4 decimals
DT_flow[, Value := round(Value_unrounded, 4)]
DT_flow[, DET := "Flow"]

# ============================================================
# Aggregate monthly default concentrations
# ============================================================

conc_cols <- setdiff(det_cols, "Flow_m3s")
DT_long <- melt(
  DT,
  id.vars = c("date_hype", "PSID", "discharge_volume_m3"),
  measure.vars = conc_cols,
  variable.name = "DET",
  value.name = "Value"
)

# All input defaults have already been checked as finite. For months
# with positive discharge volume, a volume-weighted default concentration
# must therefore be calculable. Months with no positive volume are set to
# zero later as inactive months.
DT_conc <- DT_long[
  , .(
    Value = if (sum(discharge_volume_m3) > 0) {
      weighted.mean(Value, discharge_volume_m3)
    } else {
      NA_real_
    }
  ),
  by = .(date_hype, PSID, DET)
]

DT_agg <- rbindlist(
  list(
    DT_flow[, .(date_hype, PSID, DET, Value)],
    DT_conc[, .(date_hype, PSID, DET, Value)]
  ),
  use.names = TRUE
)

int_PSMonthly <- dcast(
  DT_agg,
  date_hype ~ PSID + DET,
  value.var = "Value"
)[order(date_hype)]

# ============================================================
# Validate monthly discharge volumes
# ============================================================

message("🔍 Validating monthly discharge volumes ...")
flush.console()

annual_daily_volume <- DT[
  , .(Daily_volume_m3 = sum(discharge_volume_m3)),
  by = .(PSID, year = format(DATE, "%Y"))
]

annual_monthly_volume <- DT_flow[
  , .(
    Monthly_volume_m3 = sum(Value_unrounded * month_days * 86400)
  ),
  by = .(PSID, year = substr(as.character(date_hype), 1L, 4L))
]

volume_check <- merge(
  annual_daily_volume,
  annual_monthly_volume,
  by = c("PSID", "year"),
  all = TRUE
)
volume_check[, difference_m3 := Monthly_volume_m3 - Daily_volume_m3]
volume_check[, percentage_difference := fifelse(
  Daily_volume_m3 > 0,
  100 * difference_m3 / Daily_volume_m3,
  0
)]

if (any(abs(volume_check$difference_m3) > 1e-6, na.rm = TRUE)) {
  fwrite(volume_check, file.path(out_dir, "EDM_monthly_volume_validation.txt"), sep = "\t")
  stop("❌ Monthly and daily discharge volumes do not match.")
}

message("✅ Monthly discharge volumes validated")
flush.console()
DT_flow[, Value_unrounded := NULL] # drop the unrounded values

# ============================================================
# Complete monthly time series and fill inactive months with zero
# ============================================================

message("🗓️ Building complete monthly HYPE time series ...")
flush.console()

dates <- unique(data.table(date_hype = as.integer(format(pobs$DATE, "%Y%m"))))
dates <- dates[order(date_hype)]

# Consent validity envelope for each PSID. Active daily records have
# already been restricted to the exact consent version dates.
psid_consent_period <- merge(
  site_permit_ids,
  consent_lut,
  by = c("SUBID", "PERMIT_NUMBER"),
  all.x = TRUE,
  allow.cartesian = TRUE
)[
  , .(
    EFFECTIVE_YM = min(as.integer(format(EFFECTIVE_DATE, "%Y%m")), na.rm = TRUE),
    REVOCATION_YM = max(as.integer(format(REVOCATION_DATE, "%Y%m")), na.rm = TRUE)
  ),
  by = "PSID"
]

# Join each PSID/determinant series to the full set of months.
int_PSMonthly_ts <- int_PSMonthly[dates, on = "date_hype"]
int_PSMonthly_ts <- melt(
  int_PSMonthly_ts,
  id.vars = "date_hype",
  variable.name = "PSID_DET",
  value.name = "Value"
)
int_PSMonthly_ts[, PSID := as.integer(sub("_.*$", "", as.character(PSID_DET)))]
int_PSMonthly_ts[, DET := sub("^\\d+_", "", as.character(PSID_DET))]
int_PSMonthly_ts[, PSID_DET := NULL]

int_PSMonthly_ts <- merge(
  int_PSMonthly_ts,
  psid_consent_period,
  by = "PSID",
  all = FALSE
)

# No estimated discharge in a month means zero flow and zero
# concentration. A missing concentration during a month with positive
# flow is not expected because every active-day default was validated.
int_PSMonthly_ts[date_hype < EFFECTIVE_YM | date_hype > REVOCATION_YM, Value := 0]
int_PSMonthly_ts[is.na(Value), Value := 0]

# Ensure no concentration is missing for a month with positive flow.
flow_check <- int_PSMonthly_ts[DET == "Flow", .(date_hype, PSID, Flow = Value)]
conc_check <- int_PSMonthly_ts[DET != "Flow", .(date_hype, PSID, DET, Value)]
conc_with_flow <- merge(conc_check, flow_check, by = c("date_hype", "PSID"), all.x = TRUE)
if (any(conc_with_flow$Flow > 0 & is.na(conc_with_flow$Value))) {
  stop("❌ Missing monthly concentration found for a month with positive flow.")
}
if (anyNA(int_PSMonthly_ts$Value) || any(!is.finite(int_PSMonthly_ts$Value))) {
  stop("❌ Missing or non-finite values remain in the completed monthly series.")
}

# Rename determinands to HYPE convention.
# Remove unit suffixes before appending "conc".
int_PSMonthly_ts[
  DET != "Flow",
  DET := sub("(mgl|cfu_ml)$", "", DET)
]

int_PSMonthly_ts[
  DET != "Flow",
  DET := paste0(DET, "conc")
]

setorder(int_PSMonthly_ts, date_hype, PSID, DET)

int_PSMonthly_ts <- dcast(
  int_PSMonthly_ts,
  date_hype ~ PSID + DET,
  value.var = "Value",
  fill = 0
)

# ============================================================
# Reformat headers to two-line HYPE PSMonthlySeries format
# ============================================================

setnames(int_PSMonthly_ts, "date_hype", "0_Date")
col_names <- names(int_PSMonthly_ts)
psid_header <- sub("_.*$", "", col_names)
det_header <- sub("^\\d+_", "", col_names)
# Remove underscores from determinand headers
det_header <- gsub("_", "", det_header)
setnames(int_PSMonthly_ts, det_header)

psid_row <- as.data.table(as.list(psid_header))
names(psid_row) <- names(int_PSMonthly_ts)
int_PSMonthly_ts <- rbind(
  as.data.table(psid_row),
  int_PSMonthly_ts,
  fill = TRUE
)

# Final QA: all data rows (excluding the PSID header row) must be finite (no NAs/NaNs)
final_numeric <- int_PSMonthly_ts[-1L, -1L, with = FALSE]
for (nm in names(final_numeric)) {
  vals <- suppressWarnings(as.numeric(final_numeric[[nm]]))
  if (anyNA(vals) || any(!is.finite(vals))) {
    stop("❌ Final HYPE series contains missing/non-finite values in column ", nm, ".")
  }
}

message("✅ HYPE Intermittent PSMonthlySeries created; dimensions: ",
        nrow(int_PSMonthly_ts), " rows x ", ncol(int_PSMonthly_ts), " columns")
flush.console()

# ============================================================
# Save final outputs
# ============================================================

out_file_rds <- file.path(out_dir, "Intermittent_PSMonthlySeries.rds")
write_rds(int_PSMonthly_ts, out_file_rds)

# Processing summary for traceability.
processing_summary <- data.table(
  metric = c(
    "EDM rows excluded by Script 6 Performance_usable flag",
    "Matched EDM site-permit combinations",
    "Sites excluded without valid spill counts",
    "Asset-level rows retained after Script 6 usability and PerReport filtering",
    "Asset spill counts inferred from 12-hour duration rule",
    "Aggregated permit/SUBID/year returns",
    "Historical reconstruction start year",
    "Historical reconstruction end year",
    "Selected active daily records",
    "Unique PSIDs",
    "Default determinands checked",
    "Missing/non-finite default values",
    "Output monthly rows including PSID header",
    "Output columns including date"
  ),
  value = c(
    n_all_missing_performance,
    nrow(site_permit_lut),
    nrow(no_valid_spill_sites),
    nrow(EDM_site_returns),
    sum(EDM_site_returns$Spills_inferred_from_duration, na.rm = TRUE),
    nrow(EDM_s),
    min(years_to_process),
    max(years_to_process),
    nrow(active_dates),
    uniqueN(psid_map$PSID),
    length(det_cols),
    sum(missing_default_counts$n_missing + missing_default_counts$n_non_finite),
    nrow(int_PSMonthly_ts),
    ncol(int_PSMonthly_ts)
  )
)
fwrite(processing_summary, file.path(out_dir, "EDM_processing_summary.txt"), sep = "\t")

message("💾 Intermittent_PSMonthlySeries written: ", basename(out_file_rds))
message("💾 int_PSData_lut.txt and QA summaries written to: ", out_dir)
flush.console()

# ============================================================
# Clean up
# ============================================================

rm(
  EDM_raw, EDM_data, EDM_site_returns, EDM_s, EDM_year_lookup,
  consent_keys, consent_lut, int_consents, pobs, pobs_long,
  asset_aggregation_qa,
  site_year_grid, active_dates, DT, DT_long,
  DT_flow, DT_conc, DT_agg, int_PSMonthly, int_PSMonthly_ts,
  annual_daily_volume, annual_monthly_volume, volume_check
)
gc()

message("🎉 EDM -> HYPE intermittent timeseries processing complete.")
flush.console()
