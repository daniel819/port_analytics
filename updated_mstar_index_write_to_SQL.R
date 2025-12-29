###12-20-2025 update


############################################################
# Morningstar MF/ETF returns pull -> SQLite
# - daily/monthly/quarterly toggle
# - default: incremental update from max(Date) in DB
# - optional: overwrite_all to rebuild table from scratch
# - daily: "Daily Return Index" (LEVELS) -> compute returns
# - daily: filter to US trading days (NYSE-style) using RQuantLib business day calendar
# - ALWAYS: drop rows where Return is NA BEFORE storing
# - UPSERT COMPAT: delete-then-insert (works on older SQLite; avoids ON CONFLICT DO UPDATE)
############################################################

############################################################
# 0) Setup + Toggles
############################################################
library(dplyr)
library(stringr)
library(reticulate)
library(DBI)
library(RSQLite)
library(openxlsx)

# --- Python / Morningstar ---
use_python("C:/Python313/python.exe", required = TRUE)
md <- import("morningstar_data")
Sys.setenv(MD_AUTH_TOKEN = "eyJhbGciOiJSUzI1NiIsInR5cCI6IkpXVCIsImtpZCI6Ik1EY3hOemRHTnpGRFJrSTRPRGswTmtaRU1FSkdOekl5TXpORFJrUTROemd6TWtOR016bEdOdyJ9.eyJodHRwczovL21vcm5pbmdzdGFyLmNvbS9lbWFpbCI6ImRhbmllbC5sYWhybWFuQGZyYW5rbGludGVtcGxldG9uLmNvbSIsImh0dHBzOi8vbW9ybmluZ3N0YXIuY29tL3JvbGUiOlsiUGVyc29uYS5EaXJlY3RGb3JBc3NldE1hbmFnZW1lbnQiLCJFbmFibGVkIEFuYWx5dGljcyBMYWIgRGVsaXZlcnkgTm90ZWJvb2tzIiwiRGlzYWJsZSBEZWZpbmVkIENvbnRyaWJ1dGlvbiBQbGFucyIsIlBvcnRmb2xpbyBBbmFseXNpcyBVc2VyIl0sImh0dHBzOi8vbW9ybmluZ3N0YXIuY29tL2NvbXBhbnlfaWQiOiI2NDQ0NjhmYS1mNzllLTRjOTAtOGZlMS04M2I1ZDM1ZGFhYmUiLCJodHRwczovL21vcm5pbmdzdGFyLmNvbS9pbnRlcm5hbF9jb21wYW55X2lkIjoiQ2xpZW50MCIsImh0dHBzOi8vbW9ybmluZ3N0YXIuY29tL2RhdGFfcm9sZSI6W10sImh0dHBzOi8vbW9ybmluZ3N0YXIuY29tL2xlZ2FjeV9jb21wYW55X2lkIjoiNjQ0NDY4ZmEtZjc5ZS00YzkwLThmZTEtODNiNWQzNWRhYWJlIiwiaHR0cHM6Ly9tb3JuaW5nc3Rhci5jb20vcm9sZV9pZCI6WyI3OGJhMWFlNy0xZWUzLTQ0YTAtYTAxOC0wOGM1NThmZWNmMTciLCI4MjYyOWNkMC1kZjgwLTRlNWMtYjNiYS02YmQyNWU5MzBhNDIiLCJkYzMxN2Q5OC0xMTAwLTQyM2YtOTUzZi1mZjRkYjc4MzUwMTgiXSwiaHR0cHM6Ly9tb3JuaW5nc3Rhci5jb20vcHJvZHVjdCI6WyJESVJFQ1QiLCJQUyJdLCJodHRwczovL21vcm5pbmdzdGFyLmNvbS9jb21wYW55IjpbeyJpZCI6IjY0NDQ2OGZhLWY3OWUtNGM5MC04ZmUxLTgzYjVkMzVkYWFiZSIsInByb2R1Y3QiOiJESVJFQ1QifV0sImh0dHBzOi8vbW9ybmluZ3N0YXIuY29tL21zdGFyX2lkIjoiRTgzN0E5NzYtMDBCQi00QzlELUIyNDUtRkRGOEFFOTkzMTA0IiwiaHR0cHM6Ly9tb3JuaW5nc3Rhci5jb20vZW1haWxfdmVyaWZpZWQiOnRydWUsImh0dHBzOi8vbW9ybmluZ3N0YXIuY29tL3Bhc3N3b3JkQ2hhbmdlUmVxdWlyZWQiOmZhbHNlLCJodHRwczovL21vcm5pbmdzdGFyLmNvbS91aW1fcm9sZXMiOiJNRF9NRU1CRVJfMV8xLERJUkVDVCxFQU1TIiwiaHR0cHM6Ly9tb3JuaW5nc3Rhci5jb20vbGFzdF9wYXNzd29yZF9yZXNldCI6IjIwMjQtMDMtMDhUMTY6MzI6MzIuODc1WiIsImlzcyI6Imh0dHBzOi8vbG9naW4tcHJvZC5tb3JuaW5nc3Rhci5jb20vIiwic3ViIjoiYXV0aDB8RTgzN0E5NzYtMDBCQi00QzlELUIyNDUtRkRGOEFFOTkzMTA0IiwiYXVkIjpbImh0dHBzOi8vdWltLXByb2QubW9ybmluZ3N0YXIuYXV0aDAuY29tL2FwaS92Mi8iLCJodHRwczovL3VpbS1wcm9kLm1vcm5pbmdzdGFyLmF1dGgwLmNvbS91c2VyaW5mbyJdLCJpYXQiOjE3NjcwMjg0NDMsImV4cCI6MTc2NzExNDg0Mywic2NvcGUiOiJvcGVuaWQgcHJvZmlsZSBlbWFpbCBvZmZsaW5lX2FjY2VzcyIsImF6cCI6IkNoZUtNNHVqOGpQVDYwYVUySTRjUGxIOHJES2RPc1pkIn0.bDeEwVgG3nYZCQjL3L9N1hq25jvLucA1hZk-5OIapRa_dV24MLwRA-McytlHIIxkphItBjclDyL8Y9tl52e7gXYt3uNPTFMqbSUyBCIOX53zf9KmM1phEF47vips21_pTYYOux7Jlyif8hOnOwN4j6vLcfGW9VtvGnIde45xCJxbvePghA9x912IRknvLxN2QL1MO__1BPI6tLwGwYTq9cW3a6juP9TOsXL-90_rGSzIVEV1Qlb62I6khlrm2f_0WHS2ZjTowEwUyaQoUI3nHP4MH-5iMUoUvuO6ivPawxrSYFcWAK1ReFdSIHkkggB2Cje7R-0j1_x6CAxioVJqSg")
os <- import("os") 
# --- Python / Morningstar ---
#use_python("C:/Python313/python.exe", required = TRUE)
os$environ["MD_AUTH_TOKEN"] <- Sys.getenv("MD_AUTH_TOKEN")

Frequency <- md$direct$data_type$Frequency

# ---- TOGGLES ----
periodicity <- "monthly"              # "daily" | "monthly" | "quarterly"

overwrite_all <- TRUE              # TRUE = DROP + rebuild table, ignoring db max date
use_since_inception <- FALSE        # TRUE = omit start_date entirely (NOT recommended for daily; huge)
start_date_manual <- "1-1-1900"   # used if overwrite_all==TRUE OR DB empty (or manual preference)

use_us_trading_calendar <- TRUE     # daily only: keep only US trading days (Mon–Fri + NYSE holidays)
db_busy_timeout_ms <- 60000

excel_path <- "inputs/data_reference_guide.xlsx"
db_path    <- "mstar_mf_etf_data.sqlite"
id_sheet   <- "mf_ETF_complete"     # sheet containing Ticker + SecId columns

chunk_size <- 300L
returns_table <- paste0("mf_etf_returns_", tolower(periodicity))

############################################################
# 1) Helpers
############################################################

is_us_trading_day <- function(dates) {
  if (!requireNamespace("RQuantLib", quietly = TRUE)) {
    wd <- weekdays(dates)
    return(!(wd %in% c("Saturday", "Sunday")))
  }
  cal <- RQuantLib::UnitedStates()
  RQuantLib::isBusinessDay(cal, dates)
}

get_default_start_date <- function(con, table_name, manual_start) {
  if (!DBI::dbExistsTable(con, table_name)) return(manual_start)
  
  mx <- DBI::dbGetQuery(con, sprintf("SELECT MAX(Date) AS max_date FROM %s;", table_name))
  max_date <- mx$max_date[1]
  
  if (is.na(max_date) || is.null(max_date) || max_date == "") return(manual_start)
  
  # move forward 1 day to avoid reprocessing last stored date
  as.character(as.Date(max_date) + 1)
}


ensure_unique_index <- function(con, table_name) {
  DBI::dbExecute(con, sprintf(
    "CREATE UNIQUE INDEX IF NOT EXISTS uq_%s_key ON %s (SecId, Date);",
    table_name, table_name
  ))
}

# Upsert compatible with older SQLite: delete matching keys then insert
append_ignore_duplicates <- function(con, target_table, temp_table, cols) {
  col_list <- paste(cols, collapse = ", ")
  
  ins_sql <- sprintf("
    INSERT OR IGNORE INTO %s (%s)
    SELECT %s FROM %s;
  ", target_table, col_list, col_list, temp_table)
  
  DBI::dbExecute(con, ins_sql)
}

############################################################
# 2) Read MF/ETF identifier table (Ticker + SecId), dedupe by Ticker
############################################################
mf_raw <- openxlsx::read.xlsx(excel_path, sheet = id_sheet) |>
  as.data.frame(stringsAsFactors = FALSE)

names(mf_raw) <- make.names(names(mf_raw), unique = TRUE)

if (!("Ticker" %in% names(mf_raw))) stop("Expected column 'Ticker' in mf_ETF_complete.")
if (!("SecId"  %in% names(mf_raw))) stop("Expected column 'SecId' in mf_ETF_complete.")

mf_raw$Ticker <- trimws(mf_raw$Ticker)
mf_raw$SecId  <- trimws(mf_raw$SecId)

mf_unique <- mf_raw |>
  filter(!is.na(Ticker), Ticker != "", !is.na(SecId), SecId != "") |>
  distinct(Ticker, .keep_all = TRUE)

secids_to_use <- unique(mf_unique$SecId)
n_ids <- length(secids_to_use)

cat("Unique tickers:", nrow(mf_unique), "\n")
cat("Unique SecIds:  ", n_ids, "\n")

############################################################
# 3) SQLite setup
############################################################
con <- dbConnect(RSQLite::SQLite(), db_path, synchronous = NULL)
dbExecute(con, sprintf("PRAGMA busy_timeout = %d;", db_busy_timeout_ms))

# Metadata tables (always overwrite)
dbWriteTable(con, "mf_etf_list_complete", mf_raw,    overwrite = TRUE, row.names = FALSE)
dbWriteTable(con, "mf_etf_list_unique",   mf_unique, overwrite = TRUE, row.names = FALSE)

# If overwrite_all, drop returns table
if (overwrite_all && dbExistsTable(con, returns_table)) {
  message("overwrite_all=TRUE -> dropping table: ", returns_table)
  dbExecute(con, sprintf("DROP TABLE IF EXISTS %s;", returns_table))
}

if (dbExistsTable(con, returns_table)) {
  ensure_unique_index(con, returns_table)
}

############################################################
# 4) Determine freq + column to pull
############################################################
freq <- switch(
  tolower(periodicity),
  "daily"     = Frequency$daily,
  "monthly"   = Frequency$monthly,
  "quarterly" = Frequency$quarterly,
  stop("periodicity must be one of: daily, monthly, quarterly")
)

ret_col <- switch(
  tolower(periodicity),
  "daily"     = "Daily Return Index",   # LEVELS
  "monthly"   = "Monthly Return",       # RETURNS
  "quarterly" = "Quarterly Return"      # RETURNS
)

############################################################
# 5) Start date behavior
############################################################
start_date_use <- NULL
if (use_since_inception) {
  start_date_use <- NULL
  message("use_since_inception=TRUE -> start_date omitted (since inception).")
} else {
  if (overwrite_all) {
    start_date_use <- start_date_manual
    message("overwrite_all=TRUE -> start_date set to manual: ", start_date_use)
  } else {
    start_date_use <- get_default_start_date(con, returns_table, start_date_manual)
    message("overwrite_all=FALSE -> start_date defaulted to: ", start_date_use)
  }
}

############################################################
# 6) Chunked Morningstar pull + compute returns + store (NO NULL rows)
############################################################
chunk_starts <- seq(1L, n_ids, by = chunk_size)
n_chunks     <- length(chunk_starts)

for (chunk_idx in seq_along(chunk_starts)) {
  
  start_i     <- chunk_starts[chunk_idx]
  end_i       <- min(start_i + chunk_size - 1L, n_ids)
  secid_chunk <- secids_to_use[start_i:end_i]
  
  message(sprintf("Chunk %d/%d: pulling SecIds %d–%d (n=%d)",
                  chunk_idx, n_chunks, start_i, end_i, length(secid_chunk)))
  
  call_args <- list(
    investments = as.list(secid_chunk),
    freq        = freq
  )
  if (!is.null(start_date_use)) {
    call_args$start_date <- start_date_use
  }
  
  ret_py <- try(do.call(md$direct$get_returns, call_args), silent = TRUE)
  if (inherits(ret_py, "try-error")) {
    message(sprintf("  ❌ Morningstar error for chunk %d: %s", chunk_idx, as.character(ret_py)))
    next
  }
  
  available_cols <- names(ret_py)
  if (!(ret_col %in% available_cols)) {
    message("  ❌ Expected return column not found in response. Available columns are:\n",
            paste(available_cols, collapse = ", "))
    next
  }
  
  ids_vec   <- as.character(ret_py$Id)
  dates_vec <- as.Date(ret_py$Date)
  message(sprintf(
    "  Date range returned: %s to %s | raw rows: %d",
    format(min(dates_vec, na.rm=TRUE), "%Y-%m-%d"),
    format(max(dates_vec, na.rm=TRUE), "%Y-%m-%d"),
    length(dates_vec)
  ))
  
  dates_chr <- format(dates_vec, "%Y-%m-%d")
  
  raw_vec <- reticulate::py_to_r(ret_py[[ret_col]]$tolist())
  raw_num <- suppressWarnings(as.numeric(raw_vec))
  
  if (tolower(periodicity) == "daily") {
    
    dt <- data.frame(
      SecId = ids_vec,
      Date  = as.Date(dates_chr),
      Level = raw_num,
      stringsAsFactors = FALSE
    ) %>%
      filter(!is.na(SecId), !is.na(Date), !is.na(Level))
    
    if (use_us_trading_calendar) {
      dt <- dt %>% filter(is_us_trading_day(Date))
    }
    
    dt <- dt %>%
      arrange(SecId, Date) %>%
      group_by(SecId) %>%
      mutate(Return = (Level / dplyr::lag(Level)) - 1) %>%
      ungroup()
    
    cleaned <- dt %>%
      mutate(Date = format(Date, "%Y-%m-%d")) %>%
      transmute(SecId = SecId, Date = Date, Level = Level, Return = Return) %>%
      filter(!is.na(Return))
    
  } else {
    
    cleaned <- data.frame(
      SecId  = ids_vec,
      Date   = dates_chr,
      Return = raw_num,
      stringsAsFactors = FALSE
    ) %>%
      filter(!is.na(SecId), !is.na(Date), !is.na(Return))
  }
  
  if (nrow(cleaned) == 0) {
    message("  ⚠️ No non-NA returns in this chunk after filtering — skipping write.")
    next
  }
  
  # Create target table if needed
  if (!dbExistsTable(con, returns_table)) {
    dbWriteTable(con, returns_table, cleaned, overwrite = TRUE, row.names = FALSE,
                 field.types = c(Date = "TEXT"))
    ensure_unique_index(con, returns_table)
    message("  ✔ Created table + unique key: ", returns_table)
    next
  }
  
  # TEMP TABLE for this chunk
  temp_table <- "tmp_mf_chunk"
  if (dbExistsTable(con, temp_table)) dbExecute(con, sprintf("DROP TABLE %s;", temp_table))
  dbWriteTable(con, temp_table, cleaned, overwrite = TRUE, row.names = FALSE,
               field.types = c(Date = "TEXT"))
  
  # Delete-then-insert upsert (works on older SQLite)
  dbExecute(con, "BEGIN;")
  append_ignore_duplicates(con, returns_table, temp_table, names(cleaned))
  dbExecute(con, sprintf("DROP TABLE %s;", temp_table))
  dbExecute(con, "COMMIT;")
  
  
  message(sprintf("  ✔ Upserted %d rows into table: %s", nrow(cleaned), returns_table))
}

############################################################
# 7) Indexes for speed
############################################################
dbExecute(con, sprintf('CREATE INDEX IF NOT EXISTS idx_%s_date  ON %s(Date);',  returns_table, returns_table))
dbExecute(con, sprintf('CREATE INDEX IF NOT EXISTS idx_%s_secid ON %s(SecId);', returns_table, returns_table))

############################################################
# 8) Sanity checks
############################################################
cat("\n=== FINAL: row count ===\n")
print(dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM %s;", returns_table)))

cat("\n=== FINAL: min/max Date (non-null Return) ===\n")
print(dbGetQuery(con, sprintf("
  SELECT MIN(Date) AS min_date, MAX(Date) AS max_date
  FROM %s
  WHERE Return IS NOT NULL;
", returns_table)))

cat("\n=== FINAL: sample rows ===\n")
print(dbGetQuery(con, sprintf("SELECT * FROM %s LIMIT 10;", returns_table)))

dbDisconnect(con)

























############################################################
# 0) Setup
############################################################
library(dplyr)
library(stringr)
library(reticulate)
library(DBI)
library(RSQLite)
library(openxlsx)

use_python("C:/Python313/python.exe", required = TRUE)
md <- import("morningstar_data")
Frequency <- md$direct$data_type$Frequency

# ---- TOGGLES ----
periodicity <- "daily"          # "daily" | "monthly" | "quarterly"

# IMPORTANT CHANGE:
# For DAILY, do NOT omit start_date — omitting often defaults to ~5 years.
use_since_inception <- FALSE
start_date <- "1990-01-01"

excel_path <- "inputs/data_reference_guide.xlsx"
db_path    <- "mstar_mf_etf_data.sqlite"

freq <- switch(
  tolower(periodicity),
  "daily"     = Frequency$daily,
  "monthly"   = Frequency$monthly,
  "quarterly" = Frequency$quarterly,
  stop("periodicity must be one of: daily, monthly, quarterly")
)

ret_col <- switch(
  tolower(periodicity),
  "daily"     = "Daily Return Index",   # levels
  "monthly"   = "Monthly Return",       # returns
  "quarterly" = "Quarterly Return"      # returns
)

############################################################
# 1) Read MF/ETF identifier table
############################################################
mf_raw <- openxlsx::read.xlsx(excel_path, sheet = "mf_ETF_complete") |>
  as.data.frame(stringsAsFactors = FALSE)

names(mf_raw) <- make.names(names(mf_raw), unique = TRUE)

if (!("Ticker" %in% names(mf_raw))) stop("Expected column 'Ticker' in mf_ETF_complete.")
if (!("SecId"  %in% names(mf_raw))) stop("Expected column 'SecId' in mf_ETF_complete.")

mf_raw$Ticker <- trimws(mf_raw$Ticker)
mf_raw$SecId  <- trimws(mf_raw$SecId)

mf_unique <- mf_raw |>
  filter(!is.na(Ticker), Ticker != "", !is.na(SecId), SecId != "") |>
  distinct(Ticker, .keep_all = TRUE)

secids_to_use <- unique(mf_unique$SecId)
n_ids <- length(secids_to_use)

cat("Unique tickers:", nrow(mf_unique), "\n")
cat("Unique SecIds:  ", n_ids, "\n")

############################################################
# 2) SQLite setup (NO DROP — safe reruns)
############################################################
con <- dbConnect(SQLite(), db_path)

dbWriteTable(con, "mf_etf_list_complete", mf_raw,    overwrite = TRUE, row.names = FALSE)
dbWriteTable(con, "mf_etf_list_unique",   mf_unique, overwrite = TRUE, row.names = FALSE)

returns_table <- paste0("mf_etf_returns_", tolower(periodicity))

# Create final table if it doesn't exist
if (!dbExistsTable(con, returns_table)) {
  if (tolower(periodicity) == "daily") {
    dbExecute(con, sprintf(
      "CREATE TABLE %s (Id TEXT, SecId TEXT, Date TEXT, Level REAL, Return REAL)",
      returns_table
    ))
  } else {
    dbExecute(con, sprintf(
      "CREATE TABLE %s (Id TEXT, SecId TEXT, Date TEXT, Return REAL)",
      returns_table
    ))
  }
  # Uniqueness so reruns don't duplicate
  dbExecute(con, sprintf(
    "CREATE UNIQUE INDEX IF NOT EXISTS uidx_%s_id_date ON %s(Id, Date)",
    returns_table, returns_table
  ))
}

############################################################
# 3) Chunked Morningstar pull
############################################################
chunk_size   <- 300L
chunk_starts <- seq(1L, n_ids, by = chunk_size)
n_chunks     <- length(chunk_starts)

for (chunk_idx in seq_along(chunk_starts)) {
  
  start_i     <- chunk_starts[chunk_idx]
  end_i       <- min(start_i + chunk_size - 1L, n_ids)
  secid_chunk <- secids_to_use[start_i:end_i]
  
  message(sprintf("Chunk %d/%d: pulling SecIds %d–%d (n=%d)",
                  chunk_idx, n_chunks, start_i, end_i, length(secid_chunk)))
  
  call_args <- list(
    investments = as.list(secid_chunk),
    freq        = freq
  )
  
  # For daily (and generally for reliability), pass start_date explicitly
  call_args$start_date <- start_date
  
  ret_py <- try(do.call(md$direct$get_returns, call_args), silent = TRUE)
  if (inherits(ret_py, "try-error")) {
    message(sprintf("  ❌ Morningstar error for chunk %d: %s", chunk_idx, as.character(ret_py)))
    next
  }
  
  available_cols <- names(ret_py)
  if (!(ret_col %in% available_cols)) {
    message("  ❌ Expected column '", ret_col, "' not found. Available columns:\n",
            paste(available_cols, collapse = ", "))
    next
  }
  
  ids_vec   <- as.character(ret_py$Id)
  dates_vec <- as.Date(ret_py$Date)
  
  # Confirm window being returned (debug)
  message(sprintf("  Date range returned: %s to %s",
                  min(dates_vec, na.rm = TRUE),
                  max(dates_vec, na.rm = TRUE)))
  
  dates_chr <- format(dates_vec, "%Y-%m-%d")
  raw_vec   <- reticulate::py_to_r(ret_py[[ret_col]]$tolist())
  raw_num   <- as.numeric(raw_vec)
  
  if (tolower(periodicity) == "daily") {
    
    dt <- data.frame(
      Id    = ids_vec,
      SecId = ids_vec,
      Date  = dates_chr,
      Level = raw_num,
      stringsAsFactors = FALSE
    ) |>
      arrange(Id, Date) |>
      group_by(Id) |>
      mutate(Return = (Level / dplyr::lag(Level)) - 1) |>
      ungroup()
    
    cleaned <- dt |>
      select(Id, SecId, Date, Level, Return)
    
  } else {
    
    cleaned <- data.frame(
      Id     = ids_vec,
      SecId  = ids_vec,
      Date   = dates_chr,
      Return = raw_num,
      stringsAsFactors = FALSE
    )
  }
  
  message(sprintf("  ✔ Retrieved %d rows after cleaning", nrow(cleaned)))
  
  # ---- UPSERT via staging table ----
  stage_table <- paste0(returns_table, "_stage")
  
  dbWriteTable(con, stage_table, cleaned, overwrite = TRUE, row.names = FALSE)
  
  if (tolower(periodicity) == "daily") {
    dbExecute(con, sprintf(
      "INSERT OR REPLACE INTO %s (Id, SecId, Date, Level, Return)
       SELECT Id, SecId, Date, Level, Return FROM %s",
      returns_table, stage_table
    ))
  } else {
    dbExecute(con, sprintf(
      "INSERT OR REPLACE INTO %s (Id, SecId, Date, Return)
       SELECT Id, SecId, Date, Return FROM %s",
      returns_table, stage_table
    ))
  }
  
  dbExecute(con, sprintf("DROP TABLE IF EXISTS %s", stage_table))
  
  message("  ✔ Upserted into table: ", returns_table)
}

############################################################
# 4) Final sanity checks
############################################################
cat("\n=== FINAL: row count ===\n")
print(dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM %s;", returns_table)))

cat("\n=== FINAL: sample rows ===\n")
print(dbGetQuery(con, sprintf("SELECT * FROM %s LIMIT 10;", returns_table)))

dbDisconnect(con)
