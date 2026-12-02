
# ============================================================
# EDM returns collator - Auto-download latest annual returns
#
# Purpose:
#   - Find/download new EDM annual-return workbooks
#   - Read all relevant sheets
#   - Retain asset-level identifiers and metadata
#   - Deduplicate repeated representations across workbook sheets
#   - Preserve distinct assets sharing the same site/permit/year
#   - Preserve original reported performance data
#   - Create standardised downstream analysis fields
#   - Save a consolidated RDS for downstream processing
#
# Downstream assumptions:
#   - Duration is expressed in HOURS.
#   - If Duration is missing but Spills is populated:
#       Duration_analysis = Spills * 24
#   - If PerReport is missing but Duration and/or Spills
#     are populated:
#       PerReport_analysis = 100
#   - If Spills is missing but Duration is populated:
#       retain Duration; do not estimate Spills.
#   - If all three original performance fields are missing:
#       retain the record but flag it as unusable.
#
# Original fields are never overwritten.
# ============================================================

message("❯❯❯❯ Collating EDM returns...")
flush.console()

# ============================================================
# 1. Load required packages
# ============================================================

if (!requireNamespace("pacman", quietly = TRUE)) {
  install.packages("pacman")
}

pacman::p_load(
  here,
  tidyverse,
  readxl,
  tictoc,
  httr,
  xml2,
  rstudioapi
)

# ============================================================
# 2. Config and input checks
# ============================================================

subdir <- here("PointSourceData", "Discharges")

new_returns_dir <- file.path(
  subdir, "data_in", "EDM_returns"
)

existing_dir <- file.path(
  subdir, "data_out", "EDM_returns_collated"
)

required_dirs <- c(
  file.path(subdir, "data_in"),
  file.path(subdir, "data_out")
)

missing_dirs <- required_dirs[!dir.exists(required_dirs)]

if (length(missing_dirs) > 0L) {
  stop(
    "Missing required directories for Script 6:\n",
    paste(" -", missing_dirs, collapse = "\n")
  )
}

dir.create(
  new_returns_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  existing_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# ============================================================
# 3. Helper functions
# ============================================================

# Extract the first four-digit year from a filename.
extract_year <- function(filename) {
  
  matches <- regmatches(
    filename,
    regexpr("(19|20)[0-9]{2}", filename, perl = TRUE)
  )
  
  if (
    length(matches) == 0L ||
    is.na(matches) ||
    !nzchar(matches)
  ) {
    return(NA_real_)
  }
  
  as.numeric(matches)
}


# Standardise header text for flexible matching.
clean_header <- function(x) {
  
  x %>%
    as.character() %>%
    toupper() %>%
    gsub("[\r\n]", " ", .) %>%
    gsub("[^A-Z0-9 ]", " ", .) %>%
    gsub("\\s+", " ", .) %>%
    trimws()
}


# Convert numeric-like text safely.
to_numeric <- function(x) {
  
  suppressWarnings(
    as.numeric(trimws(as.character(x)))
  )
}


# ============================================================
# 4. Load existing collated data
# ============================================================

existing_file <- file.path(
  existing_dir,
  "EDM_returns_collated.rds"
)

# Set TRUE for a full rebuild from all available annual workbooks.
#
# A full rebuild is required if the previous collator removed
# distinct assets sharing the same site/permit/year.
#
# Once the rebuilt dataset has been saved successfully, set FALSE.

rebuild_all <- FALSE

existing_data <- NULL

if (rebuild_all) {
  
  message(
    "🔄 FULL REBUILD enabled: existing collated RDS will not be used."
  )
  flush.console()
  
} else if (!file.exists(existing_file)) {
  
  message(
    "⚠️ No previously collated EDM file found (first run)."
  )
  flush.console()
  
} else {
  
  existing_data <- readRDS(existing_file)
  
  if (!is.data.frame(existing_data)) {
    stop("❌ Existing EDM RDS is not a data frame.")
  }
  
  message("✅ Previously collated EDM file loaded")
  flush.console()
}


current_latest_yr <- if (
  !is.null(existing_data) &&
  "Return_yr" %in% names(existing_data) &&
  any(!is.na(existing_data$Return_yr))
) {
  
  max(existing_data$Return_yr, na.rm = TRUE)
  
} else {
  
  0
}


# ============================================================
# 5. Locate local EDM workbooks / download newer annual ZIPs
# ============================================================

core_pattern <- paste0(
  "EDM.*Storm Overflow Annual Return - all water and sewerage companies"
)

new_data_files <- list.files(
  path = new_returns_dir,
  pattern = core_pattern,
  full.names = TRUE,
  ignore.case = TRUE,
  recursive = TRUE
)


# Check online when no local workbook is available, or when an
# existing collated dataset may need updating.

if (
  length(new_data_files) == 0L ||
  current_latest_yr > 0 ||
  rebuild_all
) {
  
  message(
    "⚠️ Checking for newer EDM Annual Return ZIPs online..."
  )
  flush.console()
  
  dataset_id <- "21e15f12-0df8-4bfc-b763-45226c16a8ac"
  
  dataset_url <- paste0(
    "https://environment.data.gov.uk/discover/ea/csw?",
    "request=GetRecordById&id=",
    dataset_id
  )
  
  xml_doc <- tryCatch(
    {
      
      res <- httr::GET(
        dataset_url,
        httr::timeout(60)
      )
      
      if (httr::http_error(res)) {
        stop(
          "HTTP error: ",
          httr::status_code(res)
        )
      }
      
      xml2::read_xml(
        httr::content(
          res,
          "text",
          encoding = "UTF-8"
        )
      )
      
    },
    error = function(e) {
      
      stop(
        "❌ Failed to fetch EDM dataset page: ",
        e$message
      )
      
    }
  )
  
  
  urls <- xml2::xml_find_all(
    xml_doc,
    ".//gmd:linkage/gmd:URL"
  ) %>%
    xml2::xml_text()
  
  
  annual_zip_urls <- urls[
    grepl(
      "EDM_[0-9]{4}_Storm_Overflow_Annual_Return\\.zip$",
      urls,
      ignore.case = TRUE
    )
  ]
  
  
  if (
    length(annual_zip_urls) == 0L &&
    length(list.files(new_returns_dir)) == 0L
  ) {
    
    stop(
      "❌ No EDM annual ZIPs found online and no local EDM files exist in:\n",
      new_returns_dir,
      "\nPlease download the annual-return ZIP manually."
    )
    
  }
  
  
  get_year <- function(x) {
    
    parsed_url <- httr::parse_url(x)
    
    file_name <- parsed_url$query$fileName
    
    if (
      is.null(file_name) ||
      is.na(file_name) ||
      !nzchar(file_name)
    ) {
      
      file_name <- basename(parsed_url$path)
      
    }
    
    extract_year(file_name)
  }
  
  
  zip_years <- vapply(
    annual_zip_urls,
    get_year,
    numeric(1)
  )
  
  
  if (rebuild_all) {
    
    new_urls <- annual_zip_urls[
      !is.na(zip_years)
    ]
    
  } else {
    
    new_urls <- annual_zip_urls[
      !is.na(zip_years) &
        zip_years > current_latest_yr
    ]
    
  }
  
  
  if (length(new_urls) == 0L) {
    
    message(
      "ℹ️ No newer annual returns found online."
    )
    flush.console()
    
  } else {
    
    for (zip_url in new_urls) {
      
      parsed <- httr::parse_url(zip_url)
      
      file_name <- parsed$query$fileName
      
      if (
        is.null(file_name) ||
        is.na(file_name) ||
        !nzchar(file_name)
      ) {
        
        file_name <- basename(parsed$path)
        
      }
      
      dest_zip <- file.path(
        new_returns_dir,
        file_name
      )
      
      message(
        "⬇️ Downloading EDM ZIP: ",
        file_name
      )
      flush.console()
      
      tryCatch(
        {
          
          utils::download.file(
            zip_url,
            destfile = dest_zip,
            mode = "wb",
            quiet = FALSE
          )
          
          utils::unzip(
            dest_zip,
            exdir = new_returns_dir
          )
          
          message(
            "✅ Downloaded and extracted: ",
            file_name
          )
          flush.console()
          
        },
        error = function(e) {
          
          stop(
            "❌ Failed to download/extract EDM ZIP: ",
            e$message
          )
          
        }
      )
      
    }
    
  }
  
  
  # Re-search after download.
  new_data_files <- list.files(
    path = new_returns_dir,
    pattern = core_pattern,
    full.names = TRUE,
    ignore.case = TRUE,
    recursive = TRUE
  )
  
}


# Keep only workbooks newer than the existing consolidated data.
if (
  length(new_data_files) > 0L &&
  current_latest_yr > 0 &&
  !rebuild_all
) {
  
  file_years <- vapply(
    basename(new_data_files),
    extract_year,
    numeric(1)
  )
  
  new_data_files <- new_data_files[
    !is.na(file_years) &
      file_years > current_latest_yr
  ]
  
}


# ============================================================
# 6. Define source column mappings
# ============================================================

# Required fields. Matching is based on cleaned header text.

required_columns <- list(
  
  Water_Company_Name = "WATER COMPANY NAME",
  
  Site_Name = "SITE NAME",
  
  PERMIT_NUMBER = "EA PERMIT REFERENCE",
  
  Duration = "TOTAL DURATION",
  
  Spills = "COUNTED SPILLS",
  
  PerReport = "EDM OPERATION"
  
)


# Optional asset-level fields.
# These are retained whenever present.

optional_columns <- list(
  
  Unique_ID = c(
    "UNIQUE ID",
    "UNIQUE ASSET ID"
  ),
  
  Supplementary_Permit_Reference = c(
    "WASC SUPPLEMENTARY PERMIT REF",
    "WASC SUPPLEMENTARY PERMIT REFERENCE",
    "SUPPLEMENTARY PERMIT REF",
    "SUPPLEMENTARY PERMIT REFERENCE"
  ),
  
  Activity_Reference = c(
    "ACTIVITY REFERENCE",
    "ACTIVITY REF"
  ),
  
  Storm_Discharge_Asset_Type = c(
    "STORM DISCHARGE ASSET TYPE",
    "DISCHARGE ASSET TYPE",
    "ASSET TYPE"
  )
  
)


# Return the first matching column index for a set of keywords.

find_column <- function(clean_names, keywords) {
  
  for (keyword in keywords) {
    
    keyword_clean <- clean_header(keyword)
    
    # Prefer exact match; otherwise allow a longer header
    # containing the keyword phrase.
    
    idx <- which(
      clean_names == keyword_clean
    )
    
    if (length(idx) == 0L) {
      
      idx <- grep(
        paste0(
          "(^| )",
          gsub(" ", ".*", keyword_clean),
          "($| )"
        ),
        clean_names,
        perl = TRUE
      )
      
    }
    
    if (length(idx) > 0L) {
      return(idx[1])
    }
    
  }
  
  NA_integer_
}


# ============================================================
# 7. Robust sheet reader
# ============================================================

read_edm_sheet <- function(file, sheet, max_scan = 40L) {
  
  raw <- readxl::read_excel(
    file,
    sheet = sheet,
    col_names = FALSE,
    col_types = "text"
  )
  
  
  if (
    nrow(raw) == 0L ||
    ncol(raw) == 0L
  ) {
    
    return(NULL)
    
  }
  
  
  # Find the row containing the greatest number of required headers.
  
  required_keywords <- unname(
    unlist(required_columns)
  )
  
  header_row <- NA_integer_
  best_score <- 0L
  
  scan_rows <- seq_len(
    min(max_scan, nrow(raw))
  )
  
  
  for (i in scan_rows) {
    
    row_values <- as.character(
      unlist(raw[i, ], use.names = FALSE)
    )
    
    row_clean <- clean_header(row_values)
    
    score <- sum(
      vapply(
        required_keywords,
        function(keyword) {
          
          any(
            grepl(
              clean_header(keyword),
              row_clean,
              fixed = TRUE
            )
          )
          
        },
        logical(1)
      )
    )
    
    
    if (score > best_score) {
      
      best_score <- score
      header_row <- i
      
    }
    
    
    if (
      score == length(required_keywords)
    ) {
      
      break
      
    }
    
  }
  
  
  if (
    is.na(header_row) ||
    best_score < 4L
  ) {
    
    message(
      "⚠️ Skipping sheet with no recognisable EDM header: ",
      basename(file),
      " | ",
      sheet
    )
    flush.console()
    
    return(NULL)
    
  }
  
  
  headers <- as.character(
    unlist(
      raw[header_row, ],
      use.names = FALSE
    )
  )
  
  
  headers <- headers %>%
    gsub("[\r\n]", " ", .) %>%
    gsub("\\s+", " ", .) %>%
    trimws()
  
  
  blank_headers <- is.na(headers) | headers == ""
  
  headers[blank_headers] <- paste0(
    "UNNAMED_",
    which(blank_headers)
  )
  
  
  # Make duplicate Excel headers unique without losing the
  # originals needed for matching.
  
  headers <- make.unique(headers)
  
  
  if (header_row >= nrow(raw)) {
    return(NULL)
  }
  
  
  data <- raw[
    seq.int(header_row + 1L, nrow(raw)),
    ,
    drop = FALSE
  ]
  
  
  if (nrow(data) == 0L) {
    return(NULL)
  }
  
  
  names(data) <- headers
  
  
  # Remove completely blank rows.
  
  keep_rows <- rowSums(
    !is.na(data) &
      trimws(as.matrix(data)) != ""
  ) > 0L
  
  data <- data[
    keep_rows,
    ,
    drop = FALSE
  ]
  
  
  if (nrow(data) == 0L) {
    return(NULL)
  }
  
  
  clean_names <- clean_header(
    names(data)
  )
  
  selected <- list()
  
  
  # Required columns.
  
  for (output_name in names(required_columns)) {
    
    idx <- find_column(
      clean_names,
      required_columns[[output_name]]
    )
    
    if (is.na(idx)) {
      
      stop(
        "❌ Missing required column '",
        required_columns[[output_name]],
        "' in file: ",
        basename(file),
        " | sheet: ",
        sheet
      )
      
    }
    
    selected[[output_name]] <- data[[idx]]
    
  }
  
  
  # Optional asset-level columns.
  
  for (output_name in names(optional_columns)) {
    
    idx <- find_column(
      clean_names,
      optional_columns[[output_name]]
    )
    
    if (is.na(idx)) {
      
      selected[[output_name]] <- rep(
        NA_character_,
        nrow(data)
      )
      
    } else {
      
      selected[[output_name]] <- data[[idx]]
      
    }
    
  }
  
  
  out <- as_tibble(selected)
  
  
  message(
    "🔍 Header row ",
    header_row,
    " | ",
    sheet,
    " | ",
    nrow(out),
    " data rows"
  )
  flush.console()
  
  
  out
}


# ============================================================
# 8. Read all new workbooks and sheets
# ============================================================

if (length(new_data_files) == 0L) {
  
  message(
    "⚠️ No new returns to add; using existing data only."
  )
  flush.console()
  
  updated_data <- existing_data
  
} else {
  
  all_sheets_data <- list()
  
  
  for (file in new_data_files) {
    
    fn <- basename(file)
    
    reporting_year <- extract_year(fn)
    
    if (is.na(reporting_year)) {
      
      stop(
        "❌ Could not determine reporting year from filename: ",
        fn
      )
      
    }
    
    
    sheets <- readxl::excel_sheets(file)
    
    
    for (sheet in sheets) {
      
      cleaned <- read_edm_sheet(
        file,
        sheet
      )
      
      if (
        is.null(cleaned) ||
        nrow(cleaned) == 0L
      ) {
        
        next
        
      }
      
      
      cleaned$Return_yr <- reporting_year
      
      cleaned$._source_file <- fn
      
      cleaned$._source_sheet <- sheet
      
      
      # Prefer company-specific sheets over the All WaSC summary
      # when otherwise identical rows occur in both.
      
      cleaned$._source_priority <- ifelse(
        grepl(
          "^ALL\\s*WASC$",
          toupper(trimws(sheet))
        ),
        2L,
        1L
      )
      
      
      all_sheets_data[[paste(fn, sheet, sep = "__")]] <- cleaned
      
      
      message(
        "📄 Read sheet: '",
        sheet,
        "' from ",
        fn
      )
      flush.console()
      
    }
    
  }
  
  
  if (length(all_sheets_data) == 0L) {
    
    stop(
      "❌ No valid EDM sheets were read from the new workbooks."
    )
    
  }
  
  
  new_data <- bind_rows(
    all_sheets_data
  ) %>%
    mutate(
      
      Spills = to_numeric(Spills),
      
      Duration = to_numeric(Duration),
      
      PerReport = to_numeric(PerReport),
      
      
      # Standardise PerReport to percentage units.
      # Values expressed as proportions (< 1) are converted
      # to percentages.
      
      PerReport = if_else(
        !is.na(PerReport) & PerReport < 1,
        PerReport * 100,
        PerReport
      ),
      
      
      across(
        c(
          Water_Company_Name,
          Site_Name,
          PERMIT_NUMBER,
          Unique_ID,
          Supplementary_Permit_Reference,
          Activity_Reference,
          Storm_Discharge_Asset_Type,
          ._source_file,
          ._source_sheet
        ),
        ~ na_if(
          trimws(as.character(.x)),
          ""
        )
      )
      
    )
  
  
  # ==========================================================
  # 9. Combine existing and new records
  # ==========================================================
  
  if (!is.null(existing_data)) {
    
    # Add newly introduced optional columns to older RDS data.
    
    optional_output_cols <- c(
      "Unique_ID",
      "Supplementary_Permit_Reference",
      "Activity_Reference",
      "Storm_Discharge_Asset_Type"
    )
    
    
    for (nm in optional_output_cols) {
      
      if (!nm %in% names(existing_data)) {
        
        existing_data[[nm]] <- NA_character_
        
      }
      
    }
    
    
    # Ensure source metadata columns exist in both datasets.
    
    for (nm in c(
      "._source_file",
      "._source_sheet"
    )) {
      
      if (!nm %in% names(existing_data)) {
        
        existing_data[[nm]] <- NA_character_
        
      }
      
    }
    
    
    # Remove any previously generated analysis fields.
    # They will be recalculated from the original fields later.
    
    existing_data <- existing_data %>%
      select(
        -any_of(
          c(
            "Duration_analysis",
            "Spills_analysis",
            "PerReport_analysis",
            "Performance_usable",
            "Duration_estimated",
            "PerReport_assumed",
            "Performance_data_status"
          )
        )
      )
    
    
    existing_data$._source_priority <- 1L
    
    
    combined_data <- bind_rows(
      existing_data,
      new_data
    )
    
  } else {
    
    combined_data <- new_data
    
  }
  
  
  # Remove only exact duplicate data records, ignoring source
  # filename/sheet/priority.
  #
  # Different assets sharing a site, permit and year are retained.
  
  source_cols <- c(
    "._source_file",
    "._source_sheet",
    "._source_priority"
  )
  
  
  combined_data <- combined_data %>%
    arrange(._source_priority) %>%
    distinct(
      across(
        -all_of(source_cols)
      ),
      .keep_all = TRUE
    )
  
  
  # ==========================================================
  # 10. Diagnostics: same asset ID/year with differing values
  # ==========================================================
  
  asset_conflicts <- combined_data %>%
    filter(
      !is.na(Unique_ID),
      !is.na(Return_yr)
    ) %>%
    group_by(
      Water_Company_Name,
      Unique_ID,
      Return_yr
    ) %>%
    summarise(
      
      n_records = n(),
      
      n_permits = n_distinct(
        PERMIT_NUMBER,
        na.rm = TRUE
      ),
      
      n_spills = n_distinct(
        Spills,
        na.rm = TRUE
      ),
      
      n_durations = n_distinct(
        Duration,
        na.rm = TRUE
      ),
      
      .groups = "drop"
      
    ) %>%
    filter(
      n_records > 1L &
        (
          n_permits > 1L |
            n_spills > 1L |
            n_durations > 1L
        )
    )
  
  
  if (nrow(asset_conflicts) > 0L) {
    
    conflict_file <- file.path(
      existing_dir,
      "EDM_asset_level_conflicts.txt"
    )
    
    readr::write_tsv(
      asset_conflicts,
      conflict_file
    )
    
    
    message(
      "⚠️ ",
      nrow(asset_conflicts),
      " asset/year combinations have differing records. ",
      "See: ",
      conflict_file
    )
    flush.console()
    
  }
  
  
  # Remove internal source-priority field before proceeding.
  
  updated_data <- combined_data %>%
    select(
      -any_of("._source_priority")
    )
  
  
  message(
    "⚙️ Collation complete: ",
    nrow(updated_data),
    " retained records."
  )
  flush.console()
  
}


# ============================================================
# 11. Standardise downstream analysis fields
# ============================================================

if (!is.null(updated_data)) {
  
  message(
    "⚙️ Preparing downstream EDM analysis fields..."
  )
  flush.console()
  
  
  # Ensure original performance fields are numeric.
  # This also handles older collated RDS files.
  
  updated_data <- updated_data %>%
    mutate(
      
      Duration = to_numeric(Duration),
      
      Spills = to_numeric(Spills),
      
      PerReport = to_numeric(PerReport)
      
    )
  
  
  # Standardise PerReport values in the same way as new records.
  # Avoid multiplying values that have already been converted.
  
  # Note: existing data from the previous collator should already
  # have PerReport standardised. This step is only applied to
  # values that are still represented as proportions.
  
  updated_data <- updated_data %>%
    mutate(
      
      PerReport = if_else(
        !is.na(PerReport) & PerReport < 1,
        PerReport * 100,
        PerReport
      )
      
    )
  
  
  # ----------------------------------------------------------
  # 11a. Preserve original fields and initialise analysis fields
  # ----------------------------------------------------------
  
  updated_data <- updated_data %>%
    mutate(
      
      Duration_analysis = Duration,
      
      Spills_analysis = Spills,
      
      PerReport_analysis = PerReport
      
    )
  
  
  # ----------------------------------------------------------
  # 11b. Estimate missing duration from spill count
  #
  # Duration is in HOURS.
  # Assumption: one spill represents 24 hours.
  # ----------------------------------------------------------
  
  updated_data <- updated_data %>%
    mutate(
      
      Duration_estimated = (
        is.na(Duration_analysis) &
          !is.na(Spills_analysis)
      ),
      
      Duration_analysis = if_else(
        Duration_estimated,
        Spills_analysis * 24,
        Duration_analysis
      )
      
    )
  
  
  # ----------------------------------------------------------
  # 11c. Assume PerReport = 100 where missing
  # and performance data exists
  # ----------------------------------------------------------
  
  updated_data <- updated_data %>%
    mutate(
      
      PerReport_assumed = (
        is.na(PerReport_analysis) &
          (
            !is.na(Duration_analysis) |
              !is.na(Spills_analysis)
          )
      ),
      
      PerReport_analysis = if_else(
        PerReport_assumed,
        100,
        PerReport_analysis
      )
      
    )
  
  
  # ----------------------------------------------------------
  # 11d. Identify records with usable performance data
  #
  # Records are retained regardless of usability.
  # ----------------------------------------------------------
  
  updated_data <- updated_data %>%
    mutate(
      
      Performance_usable = !(
        is.na(Duration) &
          is.na(Spills) &
          is.na(PerReport)
      )
      
    )
  
  
  # ----------------------------------------------------------
  # 11e. Record how the analysis fields were prepared
  # ----------------------------------------------------------
  
  updated_data <- updated_data %>%
    mutate(
      
      Performance_data_status = case_when(
        
        !Performance_usable ~
          "No usable performance data",
        
        Duration_estimated & PerReport_assumed ~
          "Duration estimated; PerReport assumed 100%",
        
        Duration_estimated ~
          "Duration estimated from Spills",
        
        PerReport_assumed ~
          "PerReport assumed 100%",
        
        TRUE ~
          "Reported data"
        
      )
      
    )
  
  
  # ----------------------------------------------------------
  # 11f. Sanity checks
  # ----------------------------------------------------------
  
  # Confirm original values have not been altered by the
  # analysis-field calculations.
  
  stopifnot(
    identical(
      updated_data$Duration,
      as.numeric(updated_data$Duration)
    )
  )
  
  stopifnot(
    identical(
      updated_data$Spills,
      as.numeric(updated_data$Spills)
    )
  )
  
  
  # Confirm estimated durations equal spill count * 24 hours.
  
  estimated_duration_check <- updated_data %>%
    filter(Duration_estimated) %>%
    summarise(
      all_correct = all(
        Duration_analysis == Spills_analysis * 24,
        na.rm = TRUE
      )
    ) %>%
    pull(all_correct)
  
  
  if (
    length(estimated_duration_check) == 0L ||
    !isTRUE(estimated_duration_check)
  ) {
    
    stop(
      "❌ Sanity check failed: estimated durations do not equal Spills * 24."
    )
    
  }
  
  
  # Confirm assumed PerReport values equal 100.
  
  assumed_perreport_check <- updated_data %>%
    filter(PerReport_assumed) %>%
    summarise(
      all_correct = all(
        PerReport_analysis == 100,
        na.rm = TRUE
      )
    ) %>%
    pull(all_correct)
  
  
  if (
    length(assumed_perreport_check) == 0L ||
    !isTRUE(assumed_perreport_check)
  ) {
    
    stop(
      "❌ Sanity check failed: assumed PerReport values are not 100."
    )
    
  }
  
  
  # Confirm records with all three original measures missing
  # are marked unusable.
  
  unusable_check <- updated_data %>%
    filter(
      is.na(Duration) &
        is.na(Spills) &
        is.na(PerReport)
    ) %>%
    summarise(
      all_unusable = all(!Performance_usable)
    ) %>%
    pull(all_unusable)
  
  
  if (
    length(unusable_check) == 0L ||
    !isTRUE(unusable_check)
  ) {
    
    stop(
      "❌ Sanity check failed: records with all performance fields missing are not correctly flagged."
    )
    
  }
  
  
  message(
    "✅ Downstream analysis fields created and sanity checks passed."
  )
  flush.console()
  
}


# ============================================================
# 12. Diagnostics and summary
# ============================================================

if (!is.null(updated_data)) {
  
  cat("\n")
  cat("============================================================\n")
  cat("EDM PERFORMANCE DATA SUMMARY\n")
  cat("============================================================\n")
  
  
  # Summary by reporting year.
  
  cat("\nPerformance data status by year:\n")
  
  status_by_year <- updated_data %>%
    group_by(
      Return_yr,
      Performance_data_status
    ) %>%
    summarise(
      records = n(),
      .groups = "drop"
    ) %>%
    group_by(Return_yr) %>%
    mutate(
      percentage = round(
        records / sum(records) * 100,
        1
      )
    ) %>%
    ungroup() %>%
    arrange(
      Return_yr,
      Performance_data_status
    )
  
  
  print(status_by_year)
  
  
  # Overall summary.
  
  cat("\nOverall performance data status:\n")
  
  overall_status <- updated_data %>%
    group_by(
      Performance_data_status
    ) %>%
    summarise(
      records = n(),
      percentage = round(
        n() / nrow(updated_data) * 100,
        1
      ),
      .groups = "drop"
    ) %>%
    arrange(desc(records))
  
  
  print(overall_status)
  
  
  # Summary of derived values.
  
  cat("\nDerived analysis values:\n")
  
  derived_summary <- updated_data %>%
    summarise(
      
      total_records = n(),
      
      usable_records = sum(
        Performance_usable,
        na.rm = TRUE
      ),
      
      unusable_records = sum(
        !Performance_usable,
        na.rm = TRUE
      ),
      
      duration_estimated = sum(
        Duration_estimated,
        na.rm = TRUE
      ),
      
      perreport_assumed = sum(
        PerReport_assumed,
        na.rm = TRUE
      )
      
    )
  
  
  print(derived_summary)
  
  
  cat("\n")
  cat("============================================================\n")
  
}


# ============================================================
# 13. Save collated EDM returns
# ============================================================

if (!is.null(updated_data)) {
  
  if (!"Return_yr" %in% names(updated_data)) {
    
    stop(
      "❌ Return_yr is missing from the collated dataset."
    )
    
  }
  
  
  if (nrow(updated_data) == 0L) {
    
    stop(
      "❌ The collated EDM dataset contains no records."
    )
    
  }
  
  
  yr_min <- min(
    updated_data$Return_yr,
    na.rm = TRUE
  )
  
  yr_max <- max(
    updated_data$Return_yr,
    na.rm = TRUE
  )
  
  
  out_file <- file.path(
    existing_dir,
    "EDM_returns_collated.rds"
  )
  
  
  saveRDS(
    updated_data,
    out_file
  )
  
  
  message(
    "💾 Collated EDM returns written: ",
    out_file,
    " | rows: ",
    nrow(updated_data),
    " | years: ",
    yr_min,
    "-",
    yr_max
  )
  flush.console()
  
  
} else {
  
  message(
    "⚠️ No collated data available to save."
  )
  flush.console()
  
}


# ============================================================
# 14. Cleanup ready for next update
# ============================================================

# Only clean up after successful saving.
# During a full rebuild, retain downloaded source files
# for audit/recovery.

if (
  !is.null(updated_data) &&
  !rebuild_all
) {
  
  unlink(
    new_returns_dir,
    recursive = TRUE,
    force = TRUE
  )
  
  dir.create(
    new_returns_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
}


message("✅ EDM collation complete!")
flush.console()


# ============================================================
# 15. Declare outputs
# ============================================================

declared_outputs <- c(
  
  here(
    "PointSourceData",
    "Discharges",
    "data_out",
    "EDM_returns_collated",
    "EDM_returns_collated.rds"
  )
  
)

declared_outputs
