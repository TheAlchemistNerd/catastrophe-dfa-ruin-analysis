## --------------------------------------------------------------
##  NOAA Storm Events – bulk download 2000-2025
##  Author: @   (2025-11-11)
## --------------------------------------------------------------

# ---- 1. Packages ------------------------------------------------
pkgs <- c("httr", "R.utils", "data.table", "dplyr", "purrr", "glue", "progressr")
install_missing <- function(p) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
invisible(lapply(pkgs, install_missing))

library(httr)
library(R.utils)        # loads R.oo & R.methodsS3
library(data.table)     # fread / fwrite
library(dplyr)          # **AFTER** data.table – this restores dplyr::select()
library(purrr)
library(glue)
library(progressr)

# ---- 2. Helper: download with httr progress --------------------
download_with_progress <- function(url, dest) {
  req <- GET(url,
             httr::progress(),
             write_disk(dest, overwrite = TRUE))
  if (status_code(req) != 200) {
    stop("Download failed (", status_code(req), "): ", url)
  }
  cat("Downloaded:", dest, "\n")
}

# ---- 3. Build the list of files to fetch -----------------------
base_url <- "https://www.ncei.noaa.gov/pub/data/swdi/stormevents/csvfiles/"
years    <- 2000:2025

find_file_for_year <- function(yr) {
  page <- GET(base_url)
  txt  <- content(page, as = "text", encoding = "UTF-8")
  pattern <- glue("StormEvents_details-ftp_v1\\.0_d{yr}_c[0-9]+\\.csv\\.gz")
  links   <- regmatches(txt, gregexpr(pattern, txt))[[1]]
  if (length(links) == 0) return(NULL)
  newest <- links[order(sub(".*_c([0-9]+)\\.csv\\.gz", "\\1", links),
                        decreasing = TRUE)[1]]
  return(paste0(base_url, newest))
}

cat("Discovering URLs …\n")
with_progress({
  p <- progressor(along = years)
  url_list <- map_chr(years, function(y) { p(); find_file_for_year(y) })
})
names(url_list) <- years
url_list <- url_list[!is.na(url_list) & url_list != ""]
if (length(url_list) == 0) stop("No files found – check internet or NOAA URL.")
cat("Found", length(url_list), "files (",
    paste(names(url_list), collapse = ", "), ")\n")

# ---- 4. Download, decompress & filter ---------------------------
all_events      <- list()
relevant_events <- list()

for (yr in names(url_list)) {
  url      <- url_list[yr]
  gz_file  <- glue("StormEvents_details_{yr}.gz")
  csv_file <- glue("StormEvents_details_{yr}.csv")
  
  ## 4.1 Download
  cat("\n=== Year", yr, "===\n")
  download_with_progress(url, gz_file)
  
  ## 4.2 Un-compress
  cat("Extracting …\n")
  gunzip(gz_file, destname = csv_file, remove = FALSE)
  
  ## 4.3 Read & keep only rows for this year
  cat("Reading & filtering …\n")
  df <- fread(csv_file, na.strings = c("", "NA"), showProgress = FALSE)
  
  df_year <- df %>%
    filter(YEAR == as.integer(yr)) %>%
    dplyr::select(               # <-- **explicit dplyr**
      BEGIN_YEARMONTH, EVENT_TYPE, STATE,
      DAMAGE_PROPERTY, YEAR, MONTH_NAME,
      TOR_F_SCALE, TOR_LENGTH, TOR_WIDTH, DAMAGE_CROPS
    )
  
  ## 4.4 Store
  all_events[[yr]]      <- df_year
  
  ## 4.5 Keep only the three disaster types
  df_rel <- df_year %>%
    filter(EVENT_TYPE %in% c("Tornado",
                             "Hurricane (Typhoon)",
                             "Wildfire"))
  relevant_events[[yr]] <- df_rel
  
  ## 4.6 Write yearly filtered file (optional)
  out_year <- glue("storm_events_{yr}_filtered.csv")
  fwrite(df_year, out_year)
  cat("Saved yearly file (all events): ", out_year,
      " (", nrow(df_year), " rows)\n", sep = "")
  
  ## 4.7 Clean-up large CSV (keep .gz)
  # file.remove(csv_file)   # <-- uncomment to free space
}

# ---- 5. Combine everything ------------------------------------
cat("\n=== Combining all years ===\n")
storm_all <- bind_rows(all_events)
storm_rel <- bind_rows(relevant_events)

fwrite(storm_all, "storm_events_2000_2025_all.csv")
cat("Full dataset saved: storm_events_2000_2025_all.csv (",
    nrow(storm_all), " rows)\n")

fwrite(storm_rel, "storm_events_2000_2025_relevant.csv")
cat("Relevant (Tornado/Hurricane/Wildfire) saved: storm_events_2000_2025_relevant.csv (",
    nrow(storm_rel), " rows)\n")

# ---- 6. Quick sanity check ------------------------------------
cat("\n--- Summary by Year & Event Type (relevant) ---\n")
print(storm_rel %>%
        count(YEAR, EVENT_TYPE) %>%
        arrange(YEAR, desc(n)))

cat("\n=== DONE ===\n")
