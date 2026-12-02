# ============================================================
# EDM -> HYPE Intermittent PSMonthlySeries

# This script uses annual Event Duration Monitor (EDM) data returned by the water
# companies to generate a timeseries of intermittent point-source discharges 
# in the HYPE PSMonthlySeries format. Only consented intermittent discharges
# with an EDM system are used on the basis that since 2020 all significant
# storm/CSO overflows must install EDM systems and report the data annually, 
# and those classified as low significance (without EDM) are expected to have 
# less than one spill per year. 
#
## NOTE:
# This script always runs when called.
# It rebuilds intermittent monthly series from the current
# canonical EDM collated dataset, regardless of whether that
# dataset was updated in this pipeline run.

# ============================================================

# ============================================================
# Config
# ============================================================

# Load required packages
if (!require(pacman)) install.packages("pacman")
pacman::p_load(here, 
               tidyverse,
               rnrfa,
               progressr,
               data.table)

message("🟢 Starting EDM -> HYPE intermittent timeseries processing...")
flush.console()

 
# Required inputs
required_inputs <- c(
  here("PointSourceData", "Discharges", "data_out", "EDM_returns_collated", "EDM_returns_collated.rds"),
  here("PointSourceData", "Discharges", "data_out", "All_intermittent_consents.csv"),
  here("ForcingData", "Rainfall", "Pobs.txt"),
  here("PointSourceData", "Discharges", "data_out", "WQ_PSData_lut.txt")
)


missing_inputs <- required_inputs[!file.exists(required_inputs)]

if (length(missing_inputs) > 0) {
  stop(
    "Missing required input files for Script 7:\n",
    paste(" -", missing_inputs, collapse = "\n")
  )
}


# Set sub directory
subdir <- here("PointSourceData", "Discharges")

# ============================================================
# Find collated EDM returns file
# ============================================================
f <- list.files(paste0(subdir, "/data_out/EDM_returns_collated/"),
                "EDM_returns_collated",
                full.names = TRUE)

if (length(f) == 0) {
  stop(paste0("❌ No EDM collated file found in: ", subdir, "/data_out. ",
              "Did you forget to run Collate_EDM_returns.R?"))
} else if (length(f) > 1) {
  stop(paste0("❌ Too many EDM collated files in ", subdir,
              "/data_out - There should only be one collated EDM returns file."))
} else {
  message("📥 Found EDM collated file: ", basename(f)) 
  flush.console()
}

# ============================================================
# Load EDM data and basic filtering/standardisation
# ============================================================
EDM_data <- read_rds(f) %>%
  filter(PERMIT_NUMBER != "null") %>%
  mutate(Water_Company_Name = toupper(Water_Company_Name),
         EA_REGION = case_when(
           Water_Company_Name == "WESSEX WATER" ~ "SW",
           Water_Company_Name == "SOUTH WEST WATER" ~ "SW",
           Water_Company_Name == "SOUTHERN WATER" ~ "SO",
           Water_Company_Name == "THAMES WATER" ~ "TH",
           Water_Company_Name == "ANGLIAN WATER" ~ "AN",
           Water_Company_Name == "SEVERN TRENT WATER" ~ "MI",
           Water_Company_Name == "YORKSHIRE WATER" ~ "NE",
           Water_Company_Name == "NORTHUMBRIAN WATER" ~ "NE",
           Water_Company_Name == "UNITED UTILITIES" ~ "NW",
           TRUE ~ "NRW")) %>%
  filter(PerReport >= 90) %>%
  select(-PerReport)

# ============================================================
# Load intermittent consents
# ============================================================
int_consents_file <- list.files(paste0(subdir, "/data_out/"),
                                full.names = TRUE,
                                pattern = "All_intermittent_consents")

if (length(int_consents_file) == 0) {
  stop(paste0("❌ No intermittent consents file found in ", subdir, "/data_out. ",
              "Expected file: All_intermittent_consents*.csv"))
} else {
  int_consents <- read_csv(int_consents_file, show_col_types = FALSE)
  message("📥 Intermittent consents loaded: ", basename(int_consents_file))
  flush.console()
}


# ============================================================
# Join EDM returns to intermittent consents & aggregate permit versions
# ============================================================

message("🔗 Matching EDM returns to intermittent consents ...")

EDM_matched <- inner_join(
  EDM_data,
  int_consents,
  by = c("PERMIT_NUMBER", "EA_REGION"),
  relationship = "many-to-many"
) %>%
  group_by(EA_REGION, PERMIT_NUMBER) %>%
  mutate(
    EFFECTIVE_DATE = case_when(
      if_any(Flow_m3s:G1_cfu_ml, ~ n_distinct(.) > 1) ~ EFFECTIVE_DATE,
      TRUE ~ min(EFFECTIVE_DATE, na.rm = TRUE)
    ),
    
    REVOCATION_DATE = case_when(
      if_any(Flow_m3s:G1_cfu_ml, ~ n_distinct(.) > 1) ~ REVOCATION_DATE,
      TRUE ~ max(REVOCATION_DATE, na.rm = TRUE)
    )
  ) %>%
  ungroup() %>%
  
  # Retain the original reported Duration.
  # Duration reliability will be assessed later, separately
  # for each site, permit and reporting year.
  #
  # Do not replace implausible durations at this stage.
  
  # Remove variables that aren't needed and won't be accurate
  # once permit versions are made distinct.
  select(
    -c(
      PERMIT_VERSION,
      ISSUED_DATE,
      OUTLET_NUMBER:EFF_SAMPLE_POINT
    )
  ) %>%
  
  distinct(
    across(
      c(
        EA_REGION,
        PERMIT_NUMBER,
        EFFECTIVE_DATE,
        REVOCATION_DATE,
        Duration:Return_yr,
        Flow_m3s:G1_cfu_ml
      )
    ),
    .keep_all = TRUE
  )

n_matched <- nrow(EDM_matched)

if (n_matched == 0) {
  stop("❌ No EDM records matched to intermittent consents.")
}

message("✅ EDM matched to consents; matched rows: ", n_matched)
flush.console()

# Remove EDM_data to free memory
rm(EDM_data)
gc()


# ============================================================
# Write a record of EDMs used
# ============================================================

edm_out_file <- paste0(
  subdir,
  "/data_out/EDM_data_used.txt"
)

write_tsv(EDM_matched, edm_out_file)

message("💾 EDM_data_used written: ", basename(edm_out_file))
flush.console()


# ============================================================
# Summarise EDM to calculate average annual spill days
# ============================================================

message("📊 Summarising EDM returns ...")

EDM_s <- EDM_matched %>%
  group_by(EA_REGION, PERMIT_NUMBER, SUBID) %>%
  mutate(
    av_days_active = round(mean(Spills, na.rm = TRUE))
  ) %>%
  select(
    SUBID,
    EA_REGION,
    PERMIT_NUMBER,
    Return_yr,
    Spills,
    Duration,
    av_days_active
  ) %>%
  ungroup() %>%
  distinct()

message("✅ EDM summary complete; unique site-years: ", nrow(EDM_s))
flush.console()

# ============================================================
# Calculate average reliable spill duration per site/permit
# for use in historical years without EDM returns
# ============================================================

duration_lut <- copy(EDM_s) %>%
  mutate(
    Duration_reliable = (
      !is.na(Duration) &
        !is.na(Spills) &
        Duration >= 0 &
        Spills >= 0 &
        Duration <= Spills * 24 &
        !(Duration == 0 & Spills > 0)
    ),
    
    duration_per_spill = case_when(
      Duration_reliable & Spills > 0 ~ Duration / Spills,
      TRUE ~ NA_real_
    )
  ) %>%
  group_by(SUBID, PERMIT_NUMBER) %>%
  summarise(
    av_duration_per_spill = mean(
      duration_per_spill,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  mutate(
    av_duration_per_spill = ifelse(
      is.nan(av_duration_per_spill),
      24,
      av_duration_per_spill
    )
  )

# ============================================================
# Trim EDM_matched for later joins
# ============================================================

# Retain annual Duration and Spills in EDM_s.
# EDM_matched is retained only for determinands and consent dates.

EDM_matched <- EDM_matched %>%
  select(
    EA_REGION,
    PERMIT_NUMBER,
    DISCHARGE_NGR,
    SUBID,
    EFFECTIVE_DATE,
    REVOCATION_DATE,
    Flow_m3s:G1_cfu_ml
  )

# rm EDM_data to free memory
rm(EDM_data); gc()

# ============================================================
# Write a record of EDMs used
# ============================================================
edm_out_file <- paste0(subdir, "/data_out/EDM_data_used.txt")
write_tsv(EDM_matched, edm_out_file)
message("💾 EDM_data_used written: ", basename(edm_out_file))
flush.console()

# ============================================================
# Summarise EDM to compute avg days active (assume 1 spill = 1 day)
# ============================================================
message("📊 Summarising EDM to estimate average active days per year ...")

EDM_s <- EDM_matched %>%
  group_by(EA_REGION, PERMIT_NUMBER, SUBID) %>%
  mutate(av_days_active = round(mean(Spills, na.rm = TRUE))) %>%
  select(SUBID, EA_REGION, PERMIT_NUMBER, Return_yr, Spills, av_days_active) %>%
  ungroup() %>%
  distinct()

message("✅ EDM summary complete; unique site-years: ", nrow(EDM_s))
flush.console()
# Trim EDM_matched for later joins
EDM_matched <- EDM_matched %>%
  select(EA_REGION, PERMIT_NUMBER, DISCHARGE_NGR, SUBID, EFFECTIVE_DATE,
         REVOCATION_DATE, Flow_m3s:G1_cfu_ml)

# ============================================================
# Load rainfall (Pobs.txt) and filter to 2000 onwards + SUBIDs of interest
# 2025 update - rewritten using data.table to speed up process
# ============================================================
pobs_path <- here("ForcingData", "Rainfall", "Pobs.txt")
if (!file.exists(pobs_path)) {
  stop(paste0("❌ Pobs.txt not found: ", pobs_path))
}

edm_subids <- unique(as.character(EDM_s$SUBID))

pobs <- fread(pobs_path, select = c("DATE", edm_subids))[
  DATE > "1999-12-31"
][
  , Year := format(as.IDate(DATE), "%Y")
][
  , melt(
    .SD,
    id.vars = c("DATE", "Year"),
    variable.name = "SUBID",
    value.name = "P_mm"
  )
][
  , SUBID := as.integer(SUBID)
]

message("✅ Pobs loaded and filtered")
flush.console()


# ============================================================
# Build active dates by year — choose top rainfall days per site-year
# ============================================================

message("⚙️ Determining active spill dates per site-year using top rainfall days ...")
flush.console()

setDT(EDM_s)

# Standard output schema
standard_cols <- c(
  "DATE",
  "SUBID",
  "PERMIT_NUMBER",
  "P_mm",
  "Spills",
  "Duration",
  "av_days_active",
  "Return_yr"
)

# Years to process
years_to_process <- sort(unique(pobs$Year))

message(
  "ℹ️ Years to process for rainfall–EDM matching: ",
  min(years_to_process), "–", max(years_to_process)
)
flush.console()

message("ℹ️ Running year-by-year spill-date extraction...")
flush.console()

active_list <- vector("list", length(years_to_process))
names(active_list) <- years_to_process

for (i in seq_along(years_to_process)) {
  
  y <- years_to_process[i]
  
  message(
    "  • Processing year ", y,
    " (", i, "/", length(years_to_process), ")"
  )
  
  flush.console()
  
  # ----------------------------------------------------------
  # Join rainfall to EDM for this reporting year
  # ----------------------------------------------------------
  
  dt_year <- pobs[
    Year == y
  ][
    EDM_s[Return_yr == y],
    on = "SUBID",
    allow.cartesian = TRUE
  ]
  
  # Empty year -> empty table with correct schema
  if (nrow(dt_year) == 0) {
    active_list[[i]] <- dt_year[0, ..standard_cols]
    next
  }
  
  # ----------------------------------------------------------
  # Select the number of rainfall-associated spill dates
  # ----------------------------------------------------------
  
  # Where a reported EDM return exists for the site-year,
  # use the reported annual spill count.
  #
  # Where no reported return exists, use the site's average
  # annual spill count as the fallback.
  
  dt_year[
    ,
    selection_days := ifelse(
      !is.na(Spills),
      Spills,
      av_days_active
    )
  ]
  
  # ----------------------------------------------------------
  # Select highest rainfall days for each site/permit
  # ----------------------------------------------------------
  
  out <- dt_year[
    order(SUBID, PERMIT_NUMBER, -P_mm)
  ][
    ,
    head(
      .SD,
      min(
        .N,
        max(
          0,
          ceiling(max(selection_days, na.rm = TRUE))
        )
      )
    ),
    by = .(SUBID, PERMIT_NUMBER)
  ]
  
  # ----------------------------------------------------------
  # Enforce standard output schema and types
  # ----------------------------------------------------------
  
  missing_cols <- setdiff(standard_cols, names(out))
  
  if (length(missing_cols) > 0) {
    out[, (missing_cols) := NA_real_]
  }
  
  out[, `:=`(
    DATE = as.IDate(DATE),
    SUBID = as.numeric(SUBID),
    PERMIT_NUMBER = as.character(PERMIT_NUMBER),
    P_mm = as.numeric(P_mm),
    Spills = as.numeric(Spills),
    Duration = as.numeric(Duration),
    av_days_active = as.numeric(av_days_active),
    Return_yr = as.character(Return_yr)
  )]
  
  setcolorder(out, standard_cols)
  
  active_list[[i]] <- out[]
}

rm(dt_year, out)

# Bind all years
active_dates <- rbindlist(
  active_list,
  use.names = TRUE,
  fill = TRUE
)

rm(active_list)

if (nrow(active_dates) == 0) {
  stop("❌ No active dates were generated from rainfall and EDM data.")
}

message("✅ Active dates extracted")
flush.console()


# ============================================================
# Assess EDM duration reliability and estimate spill durations
# ============================================================

message("⏱️ Assessing EDM duration reliability ...")
flush.console()

# ------------------------------------------------------------
# Join average historical duration lookup
# ------------------------------------------------------------

active_dates <- merge(
  active_dates,
  duration_lut,
  by = c("SUBID", "PERMIT_NUMBER"),
  all.x = TRUE
)

# ------------------------------------------------------------
# Assess reliability of reported annual duration
# ------------------------------------------------------------

active_dates[
  ,
  Duration_reliable := (
    !is.na(Duration) &
      !is.na(Spills) &
      Duration >= 0 &
      Spills >= 0 &
      Duration <= (Spills * 24) &
      !(Duration == 0 & Spills > 0)
  )
]

# ------------------------------------------------------------
# Identify historical years without reported EDM returns
# ------------------------------------------------------------

active_dates[
  ,
  historical_estimate := is.na(Spills)
]

# ------------------------------------------------------------
# Calculate estimated duration per active spill day
# ------------------------------------------------------------

active_dates[
  ,
  spill_duration_hours := fcase(
    
    # Zero reported spills
    !is.na(Spills) & Spills == 0,
    0,
    
    # Reliable reported annual duration
    Duration_reliable,
    Duration / Spills,
    
    # Historical years: average reliable duration
    historical_estimate,
    av_duration_per_spill,
    
    # Unreliable reported duration: assume 24 hours
    default = 24
  )
]

# ------------------------------------------------------------
# Record estimation method
# ------------------------------------------------------------

active_dates[
  ,
  duration_method := fcase(
    
    !is.na(Spills) & Spills == 0,
    "Zero spills",
    
    Duration_reliable,
    "Reported duration",
    
    historical_estimate,
    "Average historical duration",
    
    default = "Assumed 24 hours"
  )
]

# ------------------------------------------------------------
# Check estimated durations
# ------------------------------------------------------------

if (any(
  is.na(active_dates$spill_duration_hours) |
  active_dates$spill_duration_hours < 0 |
  active_dates$spill_duration_hours > 24
)) {
  stop("❌ Invalid estimated spill duration detected.")
}

message("✅ Duration reliability assessment complete")
flush.console()

# ------------------------------------------------------------
# Summarise duration estimation methods
# ------------------------------------------------------------

duration_summary <- active_dates[
  ,
  .(
    n_active_days = .N,
    
    n_reported_duration = sum(
      duration_method == "Reported duration"
    ),
    
    n_historical_average = sum(
      duration_method == "Average historical duration"
    ),
    
    n_assumed_duration = sum(
      duration_method == "Assumed 24 hours"
    ),
    
    mean_spill_duration_hours = mean(
      spill_duration_hours,
      na.rm = TRUE
    ),
    
    total_estimated_duration_hours = sum(
      spill_duration_hours,
      na.rm = TRUE
    )
  ),
  by = .(SUBID, PERMIT_NUMBER, Return_yr)
]

# Save duration statistics
write_tsv(
  duration_summary,
  paste0(subdir, "/data_out/EDM_duration_statistics.txt")
)

message("💾 Duration statistics written")
flush.console()

# ============================================================
# Load PSID lookup table (previous output) to assign new PSIDs
# ============================================================
psid_lut_file <- list.files(
  paste0(subdir, "/data_out/"),
  pattern = "WQ_PSData_lut",
  full.names = TRUE
)
if (length(psid_lut_file) == 0) {
  stop(paste0("❌ WQ_PSData_lut not found in ", subdir, "/data_out."))
}
psid_lut <- fread(psid_lut_file)
message("📥 WQ_PSData_lut loaded: ", basename(psid_lut_file))
flush.console()

# Assign PSIDs (unique group id per SUBID + PERMIT_NUMBER added to max existing PSID)
active_dates <- active_dates[
  , .(DATE, SUBID, PERMIT_NUMBER )
][
  , PSID := .GRP + max(psid_lut$PSID), by = .(SUBID, PERMIT_NUMBER)
]


message("🔢 PSIDs assigned to intermittent site-permit groups; unique PSIDs: ",
        length(unique(active_dates$PSID)))
flush.console()

# ============================================================
# Get grid references OUTLET_XY from consents and prepare PSID_xy
# ============================================================
message("📍 Parsing outlet grid references ...")
flush.console()

OUTLET_XY <- osg_parse(int_consents$OUTLET_GRID_REF)

PSID_xy <- int_consents %>%
  select(SUBID, PERMIT_NUMBER) %>%
  mutate(X = OUTLET_XY[[1]],
         Y = OUTLET_XY[[2]]) %>%
  distinct(across(c(SUBID, PERMIT_NUMBER)), .keep_all = TRUE)

message("✅ Outlet XY parsed; unique outlets: ", nrow(PSID_xy))
flush.console()

# ============================================================
# Create intermittent PSDATA lookup table and save
# ============================================================
intWQ_PSData_lut <- active_dates %>%
  select(PSID, SUBID, PERMIT_NUMBER) %>%
  distinct() %>%
  mutate(ps_type = 3,
         ts_source = "Intermittent") %>%
  inner_join(PSID_xy, by = c("SUBID", "PERMIT_NUMBER"), relationship = "many-to-many")

int_psdata_file <- paste0(subdir, "/data_out/int_PSData_lut.txt")
write_tsv(intWQ_PSData_lut, int_psdata_file)
message("💾 int_PSData_lut written: ", basename(int_psdata_file))



# ============================================================
# Join active dates with matched consents for determinands & dates
# ============================================================

message("🔗 Joining active dates to matched EDM/consent details ...")

# Retain the estimated duration variables generated above.
# Join to the matched consent records to obtain:
# - Outlet information
# - Consent effective/revocation dates
# - Industry-specific default discharge rates
# - Water quality determinands

active_dates <- inner_join(
  active_dates,
  EDM_matched,
  by = c(
    "EA_REGION",
    "PERMIT_NUMBER",
    "SUBID"
  ),
  relationship = "many-to-many"
)

message(
  "🔗 Active dates joined to matched EDM/consent details; rows: ",
  nrow(active_dates)
)

flush.console()

# ------------------------------------------------------------
# Check for duplicate PSID/date combinations after joining
# ------------------------------------------------------------

# Multiple records for the same PSID and date may indicate
# multiple consent versions or conflicting default discharge
# rates.
#
# These should be investigated rather than automatically
# summed or averaged.

duplicate_active_days <- active_dates[
  ,
  .N,
  by = .(SUBID, PERMIT_NUMBER, DATE)
][N > 1]

if (nrow(duplicate_active_days) > 0) {
  
  warning(
    "⚠️ Multiple records found for some site/permit/date combinations. ",
    "Check consent versions and discharge defaults before aggregation."
  )
  
}

# ------------------------------------------------------------
# Check for missing estimated durations
# ------------------------------------------------------------

if (anyNA(active_dates$spill_duration_hours)) {
  stop("❌ Missing estimated spill durations detected.")
}

message("✅ Active dates and consent details joined successfully")
flush.console()


# ============================================================
# Convert to HYPE PSMonthlySeries format
#
# Daily estimated spill durations are converted into monthly
# mean discharge rates.
#
# Flow:
#   Monthly mean flow = total daily discharge volume /
#                       total hours in calendar month
#
# Concentrations:
#   Monthly flow-weighted mean across active spill periods.
#
# ============================================================

message("🔄 Converting active dates to HYPE PSMonthlySeries structure ...")
flush.console()


# ============================================================
# Prepare daily discharge data
# ============================================================

DT <- copy(active_dates)

# Identify determinands
# These are the columns containing default flow and water
# quality values obtained from the consent lookup.

det_cols <- names(DT)[
  match("Flow_m3s", names(DT)):
    match("G1_cfu_ml", names(DT))
]

if (
  length(det_cols) == 0 ||
  !"Flow_m3s" %in% det_cols
) {
  stop("❌ Could not identify Flow_m3s and determinand columns.")
}

# Create HYPE monthly date
DT[, date_hype := as.integer(format(DATE, "%Y%m"))]


# ============================================================
# Check daily records
# ============================================================

# Each PSID should have a maximum of one estimated discharge
# record per calendar day.
#
# Multiple records may indicate duplicate consent versions
# or conflicting discharge defaults.

duplicate_active_days <- DT[
  ,
  .N,
  by = .(PSID, DATE)
][N > 1]

if (nrow(duplicate_active_days) > 0) {
  
  stop(
    "❌ Duplicate PSID/DATE records detected. ",
    "Resolve duplicate consent records before monthly aggregation."
  )
  
}

# Check that discharge rates and durations are valid
if (any(DT$spill_duration_hours < 0, na.rm = TRUE)) {
  stop("❌ Negative spill durations detected.")
}

if (any(DT$spill_duration_hours > 24, na.rm = TRUE)) {
  stop("❌ Spill durations exceed 24 hours per estimated spill day.")
}


# ============================================================
# Calculate calendar days in each month
# ============================================================

# The monthly mean flow must account for ALL calendar days,
# including days without an estimated spill.

DT[, month_start := as.Date(
  paste0(date_hype, "01"),
  format = "%Y%m%d"
)]

DT[
  ,
  month_days := as.integer(
    seq.Date(
      month_start[1],
      by = "month",
      length.out = 2
    )[2] - month_start[1]
  ),
  by = date_hype
]


# ============================================================
# Calculate daily discharge volume
# ============================================================

# Industry-specific Flow_m3s represents the discharge rate
# while the CSO is actively spilling.
#
# Estimated daily discharge volume:
#
# Volume (m3) = Flow (m3/s) * Duration (hours) * 3600
#
# This accounts for both reported and assumed durations.

DT[
  ,
  discharge_volume_m3 := Flow_m3s *
    spill_duration_hours * 3600
]

# Discharge volume is also used as the weighting variable
# when calculating monthly concentrations.


# ============================================================
# Aggregate monthly flow
# ============================================================

# Calculate the total estimated discharge volume for each
# PSID and calendar month.
#
# Divide by the total number of seconds in that month to
# obtain the monthly mean discharge rate.
#
# Non-spill days are implicitly represented by zero flow
# because the denominator includes every calendar day.

DT_flow <- DT[
  ,
  .(
    Value = if (all(is.na(Flow_m3s))) {
      NA_real_
    } else {
      sum(discharge_volume_m3, na.rm = TRUE) /
        (unique(month_days) * 86400)
    }
  ),
  by = .(date_hype, PSID, month_days)
]

# Assign HYPE determinand name
DT_flow[, DET := "Flow"]


# ============================================================
# Aggregate monthly concentrations
# ============================================================

# Concentrations are calculated as discharge-volume-weighted
# means across the estimated active spill periods.
#
# This ensures that periods with longer discharge durations
# contribute proportionately more to the monthly concentration.
#
# Where the assumed discharge rate is constant for a site,
# this is equivalent to weighting by discharge duration.

conc_cols <- setdiff(det_cols, "Flow_m3s")

DT_long <- melt(
  DT,
  id.vars = c(
    "date_hype",
    "PSID",
    "discharge_volume_m3"
  ),
  measure.vars = conc_cols,
  variable.name = "DET",
  value.name = "Value"
)

DT_conc <- DT_long[
  ,
  {
    
    # Only include observations with valid concentrations
    # and positive estimated discharge volumes.
    
    valid <- !is.na(Value) &
      !is.na(discharge_volume_m3) &
      discharge_volume_m3 > 0
    
    # Calculate volume-weighted monthly concentration
    #
    # Where there is no positive discharge volume, return NA.
    # These concentrations will subsequently be set to zero
    # in months with zero flow.
    
    monthly_conc <- if (any(valid)) {
      
      weighted.mean(
        Value[valid],
        discharge_volume_m3[valid]
      )
      
    } else {
      
      NA_real_
      
    }
    
    list(Value = monthly_conc)
    
  },
  by = .(date_hype, PSID, DET)
]


# ============================================================
# Combine flow and concentration determinands
# ============================================================

DT_agg <- rbindlist(
  list(
    DT_flow[, .(date_hype, PSID, DET, Value)],
    DT_conc
  ),
  use.names = TRUE
)

# Cast back to wide format
# Column structure: date_hype, PSID_Flow, PSID_determinand ...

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

# Calculate annual discharge volume directly from estimated
# active spill dates.

annual_daily_volume <- DT[
  ,
  .(
    Daily_volume_m3 = sum(
      discharge_volume_m3,
      na.rm = TRUE
    )
  ),
  by = .(PSID, year = format(DATE, "%Y"))
]

# Calculate annual discharge volume reconstructed from
# monthly mean flows.

annual_monthly_volume <- DT_flow[
  ,
  .(
    Monthly_volume_m3 = sum(
      Value * month_days * 86400,
      na.rm = TRUE
    )
  ),
  by = .(
    PSID,
    year = substr(as.character(date_hype), 1, 4)
  )
]

# Compare daily and monthly volumes
volume_check <- merge(
  annual_daily_volume,
  annual_monthly_volume,
  by = c("PSID", "year"),
  all = TRUE
)

volume_check[
  ,
  difference_m3 := Monthly_volume_m3 - Daily_volume_m3
]

volume_check[
  ,
  percentage_difference := fifelse(
    Daily_volume_m3 > 0,
    100 * difference_m3 / Daily_volume_m3,
    0
  )
]

# Check numerical agreement
if (
  any(
    abs(volume_check$difference_m3) > 1e-6,
    na.rm = TRUE
  )
) {
  
  stop(
    "❌ Monthly and daily discharge volumes do not match. ",
    "Check monthly aggregation."
  )
  
}

message("✅ Monthly discharge volumes validated")
flush.console()

# Save volume validation
write_tsv(
  volume_check,
  paste0(subdir, "/data_out/EDM_monthly_volume_validation.txt")
)


# ============================================================
# Clean up large objects no longer needed
# ============================================================

rm(
  DT,
  DT_long,
  DT_conc,
  DT_flow,
  DT_agg,
  volume_check,
  annual_daily_volume,
  annual_monthly_volume,
  duplicate_active_days
)

gc()

message("✅ Monthly HYPE aggregation complete")
flush.console()


# ============================================================
# Join to complete HYPE dates and fill with zeros where inactive
# ============================================================

message("🔗 Joining with full HYPE date sequence and filling inactive months with 0 ...")
flush.console()

# Prepare complete monthly date sequence
dates <- unique(
  data.table(
    date_hype = as.integer(format(unique(pobs$DATE), "%Y%m"))
  )
)

dates <- dates[order(date_hype)]

rm(pobs)

# Join monthly intermittent data to complete date sequence
int_PSMonthly_ts <- int_PSMonthly[
  dates,
  on = "date_hype"
]

# Transform into long format
int_PSMonthly_ts <- melt(
  int_PSMonthly_ts,
  id.vars = "date_hype",
  variable.name = "PSID_DET",
  value.name = "Value"
)

# Extract PSID and determinand
int_PSMonthly_ts[
  ,
  c("PSID_str", "DET") := tstrsplit(
    as.character(PSID_DET),
    "_",
    fixed = TRUE,
    keep = 1:2
  )
]

int_PSMonthly_ts[, PSID := as.integer(PSID_str)]

int_PSMonthly_ts[
  ,
  c("PSID_str", "PSID_DET") := NULL
]

# Join effective/revocation dates
int_PSMonthly_ts <- int_PSMonthly_ts[
  temp_lut,
  on = "PSID",
  nomatch = 0
]

# Fill zero where:
# - No discharge has been estimated in the month.
# - The month is outside the consent effective/revocation period.

int_PSMonthly_ts[
  is.na(Value) |
    date_hype < EFFECTIVE_YM |
    date_hype > REVOCATION_YM,
  Value := 0
]

# Rename determinands to HYPE format
# Flow remains Flow.
# All other determinands receive the 'conc' suffix.

int_PSMonthly_ts[
  DET != "Flow",
  DET := paste0(DET, "conc")
]

# Remove unnecessary columns
int_PSMonthly_ts[
  ,
  c("EFFECTIVE_YM", "REVOCATION_YM") := NULL
]

# Order records
setorder(
  int_PSMonthly_ts,
  date_hype,
  PSID,
  DET
)

# Reshape to wide format
int_PSMonthly_ts <- dcast(
  int_PSMonthly_ts,
  date_hype ~ PSID + DET,
  value.var = "Value",
  fill = 0
)

# ------------------------------------------------------------
# Reformat headers to two-line HYPE PSMonthlySeries format
# ------------------------------------------------------------

# Rename date column
setnames(
  int_PSMonthly_ts,
  "date_hype",
  "0_Date"
)

# Extract column names
col_names <- names(int_PSMonthly_ts)

# Extract PSID and determinand
psid <- sub("_.*$", "", col_names)

det <- sub("^\\d+_", "", col_names)

# Replace column names with determinands
setnames(
  int_PSMonthly_ts,
  det
)

# Create PSID row
psid_row <- as.data.table(
  as.list(psid)
)

names(psid_row) <- names(int_PSMonthly_ts)

# Add PSID row above timeseries
int_PSMonthly_ts <- rbind(
  as.data.frame(psid_row, check.names = FALSE),
  as.data.frame(int_PSMonthly_ts, check.names = FALSE)
)

message("✅ HYPE Intermittent PSMonthlySeries has been created!")
flush.console()


# ============================================================
# Save final Intermittent PSMonthlySeries to data_out
# ============================================================
out_file_rds <- paste0(subdir, "/data_out/Intermittent_PSMonthlySeries.rds")
write_rds(int_PSMonthly_ts, out_file_rds)
message("💾 Intermittent PSMonthlySeries written: ", basename(out_file_rds))


# ============================================================
# Declare outputs 
# ============================================================

declared_outputs <- c(
  here("PointSourceData", "Discharges", "data_out", "EDM_data_used.txt"),
  here("PointSourceData", "Discharges", "data_out", "int_PSData_lut.txt"),
  here("PointSourceData", "Discharges", "data_out", "Intermittent_PSMonthlySeries.rds")
)


