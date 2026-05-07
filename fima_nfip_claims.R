## --------------------------------------------------------------
##  FEMA NFIP Claims – download 2000-2025 only
##  Author: @   (2025-11-11)
## --------------------------------------------------------------

# --------------------------------------------------------------
# 1. Load required packages
# --------------------------------------------------------------
if (!requireNamespace("jsonlite",   quietly = TRUE)) install.packages("jsonlite")
if (!requireNamespace("data.table", quietly = TRUE)) install.packages("data.table")
if (!requireNamespace("lubridate",  quietly = TRUE)) install.packages("lubridate")

library(jsonlite)
library(data.table)   # faster rbindlist & fwrite
library(lubridate)    # for ymd_hms()

# --------------------------------------------------------------
# 2. Settings
# --------------------------------------------------------------
BASE_URL      <- "https://www.fema.gov/api/open/v2/FimaNfipClaims"
TOP           <- 1000                # max per request
SKIP_START    <- 0
INCREMENT     <- 1000                # = TOP
CHUNK_SAVE    <- 50000               # write a temp CSV every N rows
OUT_FINAL     <- "fima_nfip_claims_2000_2025.csv"
OUT_TEMP      <- "fima_nfip_claims_part_%05d.csv"

# Date window (inclusive)
START_DATE <- as.Date("2000-01-01")
END_DATE   <- as.Date("2025-12-31")

# --------------------------------------------------------------
# 3. Helper: build URL for a given skip value
# --------------------------------------------------------------
build_url <- function(skip) {
  sprintf("%s?$top=%d&$skip=%d&$format=json", BASE_URL, TOP, skip)
}

# --------------------------------------------------------------
# 4. Main download loop
# --------------------------------------------------------------
start_time <- Sys.time()

# Containers
all_rows   <- list()      # will hold *filtered* data.tables
row_total  <- 0           # rows **after** date filter
skip       <- SKIP_START
page       <- 1
chunk_idx  <- 1

cat("Starting download – will keep only claims from", START_DATE, "to", END_DATE, "\n")

while (TRUE) {
  url <- build_url(skip)
  cat(sprintf(" Page %4d | skip = %7d | rows kept = %7d … ", page, skip, row_total))
  
  # ---- request -------------------------------------------------
  resp <- tryCatch(
    fromJSON(url, flatten = TRUE),
    error = function(e) {
      message("\nError on skip=", skip, ": ", e$message)
      return(NULL)
    }
  )
  
  if (is.null(resp) || is.null(resp$FimaNfipClaims)) {
    cat("API returned no data – stopping.\n")
    break
  }
  
  # ---- convert page to data.table -------------------------------
  page_dt <- as.data.table(resp$FimaNfipClaims)
  
  # ---- DATE FILTER ---------------------------------------------
  # dateOfLoss is ISO-8601 string like "2017-08-29T00:00:00.000Z"
  if ("dateOfLoss" %in% names(page_dt)) {
    page_dt[, dateOfLoss := ymd_hms(dateOfLoss, tz = "UTC")]
    page_dt <- page_dt[dateOfLoss >= START_DATE & dateOfLoss <= END_DATE]
  } else {
    warning("Column 'dateOfLoss' missing on page ", page, " – skipping filter.")
  }
  
  # If after filtering we have zero rows, we still need to know the column order
  if (page == 1 && nrow(page_dt) == 0) {
    # Pull the *first* non-empty page later – keep the raw page for headers
    header_dt <- as.data.table(resp$FimaNfipClaims[0])
  }
  
  # ---- write header on first *non-empty* page -------------------
  if (page == 1 && nrow(page_dt) > 0) {
    final_cols <- names(page_dt)
    fwrite(page_dt[0], OUT_FINAL, col.names = TRUE)   # header only
  } else if (page == 1 && nrow(page_dt) == 0) {
    # use the empty header we saved above
    final_cols <- names(header_dt)
    fwrite(header_dt, OUT_FINAL, col.names = TRUE)
  }
  
  # ---- append filtered rows ------------------------------------
  if (nrow(page_dt) > 0) {
    all_rows[[length(all_rows) + 1]] <- page_dt
    row_total <- row_total + nrow(page_dt)
    
    # ---- streaming write to final file -------------------------
    fwrite(page_dt, OUT_FINAL, col.names = FALSE, append = TRUE)
    
    # ---- optional chunk files ----------------------------------
    if (row_total >= CHUNK_SAVE * chunk_idx) {
      temp_file <- sprintf(OUT_TEMP, chunk_idx)
      cat(sprintf("saving chunk %d (%d rows) → %s\n", chunk_idx, row_total, temp_file))
      fwrite(page_dt, temp_file, col.names = (chunk_idx == 1))
      chunk_idx <- chunk_idx + 1
    }
  }
  
  cat(sprintf("got %4d rows this page → %4d kept (total %7d)\n",
              nrow(resp$FimaNfipClaims), nrow(page_dt), row_total))
  
  # ---- stop when we received < TOP rows -------------------------
  if (nrow(resp$FimaNfipClaims) < TOP) {
    cat("Last page reached (less than $top rows). Done!\n")
    break
  }
  
  # ---- next page ------------------------------------------------
  skip <- skip + INCREMENT
  page <- page + 1
  
  # courtesy pause
  Sys.sleep(0.1)
}

# --------------------------------------------------------------
# 5. Final tidy-up
# --------------------------------------------------------------
elapsed <- round(difftime(Sys.time(), start_time, units = "mins"), 2)
cat(sprintf("\n=== DOWNLOAD COMPLETE (2000-2025) ===\n"))
cat(sprintf("Total rows kept : %d\n", row_total))
cat(sprintf("Total pages read: %d\n", page))
cat(sprintf("Elapsed time     : %s minutes\n", elapsed))
cat(sprintf("Final file       : %s\n", OUT_FINAL))

# --------------------------------------------------------------
# 6. (Optional) Load the full filtered dataset into R
# --------------------------------------------------------------
# RAM usage will be higher for the ~1.5M rows (2000-2025)
full_df <- fread(OUT_FINAL)
cat("Loaded into R – dimensions:", dim(full_df), "\n")
str(full_df)

# --------------------------------------------------------------
# 7. Clean-up temporary chunk files (if any)
# --------------------------------------------------------------
if (chunk_idx > 1) {
  unlink(sprintf(OUT_TEMP, seq_len(chunk_idx-1)))
  cat("Removed", chunk_idx-1, "temporary chunk files.\n")
}
