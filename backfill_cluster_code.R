############################################################
# 0. Libraries & DB connections
############################################################
library(dplyr)
library(stringr)
library(tidyr)
library(DBI)
library(RSQLite)
library(lubridate)
library(tibble)

# Paths to your DBs
idx_db_path <- "mstar_index_data.sqlite"
mf_db_path  <- "mstar_mf_etf_data.sqlite"

con_idx <- dbConnect(SQLite(), idx_db_path)
con_mf  <- dbConnect(SQLite(), mf_db_path)

############################################################
# 1. Helper: load index returns WIDE (once)
############################################################

load_index_returns_wide <- function(con_idx) {
  idx_df <- dbGetQuery(
    con_idx,
    'SELECT SecId, Date, "Monthly.Return" AS ret FROM index_returns'
  )
  
  idx_df <- idx_df %>%
    mutate(Date = as.Date(Date)) %>%
    arrange(Date)
  
  idx_wide <- idx_df %>%
    tidyr::pivot_wider(
      id_cols    = Date,
      names_from = SecId,
      values_from = ret
    ) %>%
    arrange(Date)
  
  idx_wide
}

# 🔹 Load once so we don't keep re-pulling
idx_wide <- load_index_returns_wide(con_idx)
cat("idx_wide shape: ", nrow(idx_wide), " rows x ", ncol(idx_wide), " cols\n")

############################################################
# 2. Helpers to load manager data (MF/ETF) for a category
############################################################

load_category_manager_returns_wide <- function(con_mf,
                                               category_name,
                                               use_unique_list = TRUE) {
  list_table_name <- if (use_unique_list) "mf_etf_list_unique" else "mf_etf_list_clean"
  
  mf_list <- dbReadTable(con_mf, list_table_name)
  
  if (!"Morningstar.Category" %in% names(mf_list)) {
    stop("Expected 'Morningstar.Category' column in ", list_table_name)
  }
  
  cat_list <- mf_list %>%
    dplyr::filter(Morningstar.Category == category_name) %>%
    dplyr::filter(!is.na(SecId), SecId != "")
  
  mgr_secids <- unique(cat_list$SecId)
  if (length(mgr_secids) == 0) {
    stop("No managers found for Morningstar.Category = ", category_name)
  }
  
  secid_sql <- paste0("'", mgr_secids, "'", collapse = ", ")
  query <- paste0(
    'SELECT SecId, Date, "Monthly.Return" AS ret ',
    'FROM mf_etf_returns ',
    'WHERE SecId IN (', secid_sql, ')'
  )
  
  mgr_df <- dbGetQuery(con_mf, query) %>%
    mutate(Date = as.Date(Date)) %>%
    arrange(Date)
  
  mgr_wide <- mgr_df %>%
    tidyr::pivot_wider(
      id_cols    = Date,
      names_from = SecId,
      values_from = ret
    ) %>%
    arrange(Date)
  
  list(
    mgr_wide = mgr_wide,
    cat_list = cat_list
  )
}

############################################################
# 3. Correlation helpers
############################################################

# Safe correlation with min overlapping pairs
safe_cor <- function(x, y, min_pairs = 12L) {
  if (length(x) == 0 || length(y) == 0) {
    return(NA_real_)
  }
  ok <- is.finite(x) & is.finite(y)
  n_ok <- sum(ok)
  if (!is.finite(n_ok) || n_ok < min_pairs) {
    return(NA_real_)
  }
  cor(x[ok], y[ok])
}

# Core: given matrices, compute category composite & index correlations
compute_index_category_correlations <- function(mgr_mat, idx_mat,
                                                min_pairs = 12L) {
  if (!is.matrix(mgr_mat)) mgr_mat <- as.matrix(mgr_mat)
  if (!is.matrix(idx_mat)) idx_mat <- as.matrix(idx_mat)
  
  cat("DEBUG in compute_index_category_correlations: ",
      "mgr_mat dims = ", nrow(mgr_mat), " x ", ncol(mgr_mat),
      ", idx_mat dims = ", nrow(idx_mat), " x ", ncol(idx_mat), "\n")
  
  # 1) Category composite = equal-weight manager avg at each time
  cat_comp <- apply(mgr_mat, 1, function(x) {
    if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
  })
  
  # 2) For each index, safe correlation with composite
  idx_names <- colnames(idx_mat)
  
  cor_vec <- sapply(idx_names, function(id) {
    safe_cor(cat_comp, idx_mat[, id], min_pairs = min_pairs)
  })
  
  idx_cor_df <- data.frame(
    SecId = idx_names,
    cor_with_category = cor_vec,
    stringsAsFactors = FALSE
  ) %>%
    arrange(desc(cor_with_category))
  
  list(
    cat_composite = cat_comp,
    idx_cor_df    = idx_cor_df
  )
}

# Fix for Date class in intersect
get_common_dates <- function(idx_wide, mgr_wide) {
  d1 <- as.numeric(as.Date(idx_wide$Date))
  d2 <- as.numeric(as.Date(mgr_wide$Date))
  
  cd_num <- sort(intersect(d1, d2))
  as.Date(cd_num, origin = "1970-01-01")
}

# Wrapper: go from wide tables → aligned matrices → correlations
compute_index_category_correlations_from_wide <- function(idx_wide,
                                                          mgr_wide,
                                                          min_pairs = 12L) {
  idx_wide <- idx_wide %>% mutate(Date = as.Date(Date))
  mgr_wide <- mgr_wide %>% mutate(Date = as.Date(Date))
  
  common_dates <- get_common_dates(idx_wide, mgr_wide)
  if (length(common_dates) == 0) {
    stop("compute_index_category_correlations_from_wide: 0 common dates.")
  }
  
  idx_aligned <- idx_wide %>%
    dplyr::filter(Date %in% common_dates) %>%
    arrange(Date)
  mgr_aligned <- mgr_wide %>%
    dplyr::filter(Date %in% common_dates) %>%
    arrange(Date)
  
  idx_mat <- as.matrix(idx_aligned[, -1, drop = FALSE])
  mgr_mat <- as.matrix(mgr_aligned[, -1, drop = FALSE])
  colnames(idx_mat) <- colnames(idx_aligned)[-1]
  colnames(mgr_mat) <- colnames(mgr_aligned)[-1]
  
  cat("DEBUG in *_from_wide: ",
      "mgr_mat dims = ", nrow(mgr_mat), " x ", ncol(mgr_mat),
      ", idx_mat dims = ", nrow(idx_mat), " x ", ncol(idx_mat), "\n")
  
  compute_index_category_correlations(mgr_mat, idx_mat, min_pairs = min_pairs)
}

############################################################
# 4. Backfill helper: target fund + index donors
############################################################

build_manager_backfill_from_indices <- function(dates,
                                                target_vec,
                                                idx_mat,
                                                donor_secid_order,
                                                index_metadata) {
  # dates: vector of Dates
  # target_vec: numeric, same length as nrow(idx_mat)
  # idx_mat: [length(dates) x N_idx], colnames = SecId
  # donor_secid_order: candidate SecIds in priority order
  # index_metadata: data.frame with at least SecId, Name
  
  if (!is.matrix(idx_mat)) idx_mat <- as.matrix(idx_mat)
  if (length(target_vec) != nrow(idx_mat)) {
    stop("build_manager_backfill_from_indices: length(target_vec) != nrow(idx_mat).")
  }
  
  donor_ids <- intersect(donor_secid_order, colnames(idx_mat))
  if (length(donor_ids) == 0) {
    stop("build_manager_backfill_from_indices: no overlap between donor_secid_order and idx_mat columns.")
  }
  
  bf        <- target_vec
  source_tp <- rep("target", length(bf))         # "target" or "index"
  donor_id  <- rep(NA_character_, length(bf))
  donor_nm  <- rep(NA_character_, length(bf))
  
  for (i in seq_along(bf)) {
    if (!is.na(bf[i])) next  # live target data; keep it
    
    for (sec in donor_ids) {
      val <- idx_mat[i, sec]
      if (is.na(val)) next
      
      bf[i]        <- val
      source_tp[i] <- "index"
      donor_id[i]  <- sec
      
      nm <- index_metadata$Name[index_metadata$SecId == sec]
      donor_nm[i] <- ifelse(length(nm) > 0, nm[1], NA_character_)
      break
    }
  }
  
  data.frame(
    Date              = dates,
    target_return     = target_vec,
    backfilled_return = bf,
    source_type       = source_tp,
    donor_SecId       = donor_id,
    donor_Name        = donor_nm,
    stringsAsFactors  = FALSE
  )
}

############################################################
# 5. Main pipeline for US Fund Utilities + target fund
############################################################

category_name <- "US Fund Utilities"
target_ticker <- "MMUIX"   # e.g. Franklin Utilities A / MMUIX

# 5a. Metadata
mf_list        <- dbReadTable(con_mf,  "mf_etf_list_unique")
index_metadata <- dbReadTable(con_idx, "index_list_complete")

target_row <- mf_list %>%
  dplyr::filter(Ticker == target_ticker,
                Morningstar.Category == category_name)

if (nrow(target_row) == 0) {
  stop("Target fund not found for ticker = ", target_ticker,
       " in category ", category_name)
}

target_secid <- target_row$SecId[1]
cat("Target SecId: ", target_secid, "\n")

# 5b. Category managers wide
cat_data <- load_category_manager_returns_wide(
  con_mf,
  category_name = category_name,
  use_unique_list = TRUE
)
mgr_wide <- cat_data$mgr_wide
cat("mgr_wide shape: ", nrow(mgr_wide), " rows x ", ncol(mgr_wide), " cols\n")

############################################################
# 5c/5d. Category-level index correlations from wide tables
############################################################

cor_res    <- compute_index_category_correlations_from_wide(
  idx_wide  = idx_wide,
  mgr_wide  = mgr_wide,
  min_pairs = 12L
)

cat_comp   <- cor_res$cat_composite
idx_cor_df <- cor_res$idx_cor_df %>%
  dplyr::filter(!is.na(cor_with_category))

cat("Indices with non-NA corr to category: ", nrow(idx_cor_df), "\n")

# (Optional) if this ever hits 0, you can insert the TARGET fallback block here.

############################################################
# 6. Choose donor indices (top N by |corr|)
############################################################

top_N <- 2000L   # adjust as needed
idx_cor_df_top <- idx_cor_df %>%
  arrange(desc(abs(cor_with_category))) %>%
  slice(1:min(top_N, n()))

donor_secid_order <- idx_cor_df_top$SecId
cat("Using ", length(donor_secid_order),
    " indices (top by |corr to category|) as donors.\n")

############################################################
# 7. Build FULL date grid (union) for target + donor indices
############################################################

# 7a. Index wide restricted to donor columns
idx_wide_donors <- idx_wide %>%
  dplyr::select(Date, all_of(donor_secid_order)) %>%
  arrange(Date)

# 7b. Target full history
target_query <- sprintf(
  'SELECT Date, "Monthly.Return" AS ret FROM mf_etf_returns WHERE SecId = "%s"',
  target_secid
)

target_full_df <- dbGetQuery(con_mf, target_query) %>%
  mutate(Date = as.Date(Date)) %>%
  arrange(Date)

# 7c. Full date grid = union of index + target dates
full_dates <- sort(unique(c(idx_wide_donors$Date, target_full_df$Date)))

full_df <- tibble(Date = full_dates) %>%
  left_join(idx_wide_donors, by = "Date") %>%
  left_join(target_full_df,  by = "Date")   # adds "ret" for target

idx_mat_full    <- as.matrix(full_df[, donor_secid_order, drop = FALSE])
colnames(idx_mat_full) <- donor_secid_order
target_vec_full <- full_df$ret
dates_full      <- full_df$Date

cat("Full grid: ", length(dates_full), " dates x ",
    ncol(idx_mat_full), " donor indices\n")

############################################################
# 8. Trailing 3-year correlations: each donor index vs TARGET
############################################################

end_date      <- max(dates_full, na.rm = TRUE)
start_date_3y <- end_date %m-% months(36)

mask_3y <- dates_full >= start_date_3y & !is.na(target_vec_full)

if (sum(mask_3y) < 12) {
  warning("Fewer than 12 months of data in trailing 3-year window; using all available data.")
  mask_3y <- !is.na(target_vec_full)
}

idx_target_corr_3y <- sapply(donor_secid_order, function(id) {
  safe_cor(
    target_vec_full[mask_3y],
    idx_mat_full[mask_3y, id],
    min_pairs = 12L
  )
})

idx_target_3y_df <- data.frame(
  SecId              = donor_secid_order,
  cor_with_target_3y = idx_target_corr_3y,
  stringsAsFactors   = FALSE
) %>%
  left_join(index_metadata %>% dplyr::select(SecId, Name), by = "SecId") %>%
  arrange(desc(cor_with_target_3y))

cat("\nTop 10 donor indices by trailing 3-year corr to target:\n")
print(head(idx_target_3y_df, 10))

############################################################
# 9. Build backfilled manager series using index donors
############################################################

backfill_df <- build_manager_backfill_from_indices(
  dates             = dates_full,
  target_vec        = target_vec_full,
  idx_mat           = idx_mat_full,
  donor_secid_order = donor_secid_order,
  index_metadata    = index_metadata
)

cat("\nSource type breakdown (target vs index):\n")
print(table(backfill_df$source_type, useNA = "ifany"))

cat("\nLast 10 rows of backfill_df:\n")
print(tail(backfill_df, 10))

############################################################
# 10. Clean up (optional)
############################################################

# dbDisconnect(con_idx)
# dbDisconnect(con_mf)



######################





############################################################
# 0. Libraries & DB connections
############################################################
library(dplyr)
library(stringr)
library(tidyr)
library(DBI)
library(RSQLite)
library(lubridate)
library(tibble)

idx_db_path <- "mstar_index_data.sqlite"
mf_db_path  <- "mstar_mf_etf_data.sqlite"

con_idx <- dbConnect(SQLite(), idx_db_path)
con_mf  <- dbConnect(SQLite(), mf_db_path)

############################################################
# 1. Load index returns WIDE (once)
############################################################

load_index_returns_wide <- function(con_idx) {
  idx_df <- dbGetQuery(
    con_idx,
    'SELECT SecId, Date, "Monthly.Return" AS ret FROM index_returns'
  )
  
  idx_df <- idx_df %>%
    mutate(Date = as.Date(Date)) %>%
    arrange(Date)
  
  idx_wide <- idx_df %>%
    tidyr::pivot_wider(
      id_cols    = Date,
      names_from = SecId,
      values_from = ret
    ) %>%
    arrange(Date)
  
  idx_wide
}

idx_wide <- load_index_returns_wide(con_idx)
cat("idx_wide shape: ", nrow(idx_wide), " rows x ", ncol(idx_wide), " cols\n")

############################################################
# 2. Load MF/ETF returns for a Morningstar.Category (wide)
############################################################

load_category_manager_returns_wide <- function(con_mf,
                                               category_name,
                                               use_unique_list = TRUE) {
  list_table_name <- if (use_unique_list) "mf_etf_list_unique" else "mf_etf_list_clean"
  
  mf_list <- dbReadTable(con_mf, list_table_name)
  
  if (!"Morningstar.Category" %in% names(mf_list)) {
    stop("Expected 'Morningstar.Category' column in ", list_table_name)
  }
  
  cat_list <- mf_list %>%
    dplyr::filter(Morningstar.Category == category_name) %>%
    dplyr::filter(!is.na(SecId), SecId != "")
  
  mgr_secids <- unique(cat_list$SecId)
  if (length(mgr_secids) == 0) {
    stop("No managers found for Morningstar.Category = ", category_name)
  }
  
  secid_sql <- paste0("'", mgr_secids, "'", collapse = ", ")
  query <- paste0(
    'SELECT SecId, Date, "Monthly.Return" AS ret ',
    'FROM mf_etf_returns ',
    'WHERE SecId IN (', secid_sql, ')'
  )
  
  mgr_df <- dbGetQuery(con_mf, query) %>%
    mutate(Date = as.Date(Date)) %>%
    arrange(Date)
  
  mgr_wide <- mgr_df %>%
    tidyr::pivot_wider(
      id_cols    = Date,
      names_from = SecId,
      values_from = ret
    ) %>%
    arrange(Date)
  
  list(
    mgr_wide = mgr_wide,
    cat_list = cat_list
  )
}

############################################################
# 3. Correlation helpers
############################################################

safe_cor <- function(x, y, min_pairs = 12L) {
  if (length(x) == 0 || length(y) == 0) {
    return(NA_real_)
  }
  ok <- is.finite(x) & is.finite(y)
  n_ok <- sum(ok)
  if (!is.finite(n_ok) || n_ok < min_pairs) {
    return(NA_real_)
  }
  cor(x[ok], y[ok])
}

compute_index_category_correlations <- function(mgr_mat, idx_mat,
                                                min_pairs = 12L) {
  if (!is.matrix(mgr_mat)) mgr_mat <- as.matrix(mgr_mat)
  if (!is.matrix(idx_mat)) idx_mat <- as.matrix(idx_mat)
  
  cat("DEBUG in compute_index_category_correlations: ",
      "mgr_mat dims = ", nrow(mgr_mat), " x ", ncol(mgr_mat),
      ", idx_mat dims = ", nrow(idx_mat), " x ", ncol(idx_mat), "\n")
  
  # Category composite = equal-weight manager average
  cat_comp <- apply(mgr_mat, 1, function(x) {
    if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
  })
  
  idx_names <- colnames(idx_mat)
  
  cor_vec <- sapply(idx_names, function(id) {
    safe_cor(cat_comp, idx_mat[, id], min_pairs = min_pairs)
  })
  
  idx_cor_df <- data.frame(
    SecId = idx_names,
    cor_with_category = cor_vec,
    stringsAsFactors  = FALSE
  ) %>%
    arrange(desc(cor_with_category))
  
  list(
    cat_composite = cat_comp,
    idx_cor_df    = idx_cor_df
  )
}

# Robust common-date intersection
get_common_dates <- function(idx_wide, mgr_wide) {
  d1 <- as.numeric(as.Date(idx_wide$Date))
  d2 <- as.numeric(as.Date(mgr_wide$Date))
  cd_num <- sort(intersect(d1, d2))
  as.Date(cd_num, origin = "1970-01-01")
}

# From wide tables → matrices + correlations (+ return dates/mats)
compute_index_category_correlations_from_wide <- function(idx_wide,
                                                          mgr_wide,
                                                          min_pairs = 12L) {
  idx_wide <- idx_wide %>% mutate(Date = as.Date(Date))
  mgr_wide <- mgr_wide %>% mutate(Date = as.Date(Date))
  
  common_dates <- get_common_dates(idx_wide, mgr_wide)
  if (length(common_dates) == 0) {
    stop("compute_index_category_correlations_from_wide: 0 common dates.")
  }
  
  idx_aligned <- idx_wide %>%
    dplyr::filter(Date %in% common_dates) %>%
    arrange(Date)
  mgr_aligned <- mgr_wide %>%
    dplyr::filter(Date %in% common_dates) %>%
    arrange(Date)
  
  idx_mat <- as.matrix(idx_aligned[, -1, drop = FALSE])
  mgr_mat <- as.matrix(mgr_aligned[, -1, drop = FALSE])
  colnames(idx_mat) <- colnames(idx_aligned)[-1]
  colnames(mgr_mat) <- colnames(mgr_aligned)[-1]
  
  cat("DEBUG in *_from_wide: ",
      "mgr_mat dims = ", nrow(mgr_mat), " x ", ncol(mgr_mat),
      ", idx_mat dims = ", nrow(idx_mat), " x ", ncol(idx_mat), "\n")
  
  res <- compute_index_category_correlations(mgr_mat, idx_mat, min_pairs = min_pairs)
  # Attach matrices and dates for later use (clustering, etc.)
  res$dates   <- common_dates
  res$idx_mat <- idx_mat
  res$mgr_mat <- mgr_mat
  res
}

############################################################
# 4. Hierarchical clustering of indices
############################################################

cluster_indices <- function(idx_mat,
                            method = "average",
                            min_obs_per_index = 12L) {
  # Ensure matrix
  if (!is.matrix(idx_mat)) {
    idx_mat <- as.matrix(idx_mat)
  }
  if (nrow(idx_mat) == 0 || ncol(idx_mat) == 0) {
    stop("cluster_indices: index matrix is empty (0 rows or 0 columns).")
  }
  
  # 1) Drop columns with too few observations or zero variance
  non_na_counts <- colSums(!is.na(idx_mat))
  sds           <- apply(idx_mat, 2, sd, na.rm = TRUE)
  
  good_cols <- which(
    non_na_counts >= min_obs_per_index &
      is.finite(sds) &
      sds > 0
  )
  
  if (length(good_cols) < 2) {
    stop(
      "cluster_indices: fewer than 2 usable indices after filtering ",
      "(need >= 2 columns with >= ", min_obs_per_index,
      " obs and non-zero variance)."
    )
  }
  
  idx_mat_good <- idx_mat[, good_cols, drop = FALSE]
  
  if (ncol(idx_mat_good) > 65000) {
    stop(
      "cluster_indices: number of indices (",
      ncol(idx_mat_good),
      ") exceeds 65,000. Consider subsetting."
    )
  }
  
  # 2) Correlation matrix
  cor_idx <- cor(idx_mat_good, use = "pairwise.complete.obs")
  cor_idx <- as.matrix(cor_idx)
  
  # Clean any bad values
  cor_idx[!is.finite(cor_idx)] <- 0
  diag(cor_idx) <- 1
  
  if (!is.matrix(cor_idx) ||
      nrow(cor_idx) != ncol(cor_idx)) {
    stop("cluster_indices: correlation matrix is not square. ",
         "Check your input index matrix.")
  }
  
  # 3) Build a dist object manually, *with labels*
  n     <- ncol(cor_idx)
  labs  <- colnames(idx_mat_good)  # these are your SecIds
  
  # Distance = 1 - correlation, using upper triangle
  dist_vec <- pmax(0, 1 - cor_idx[upper.tri(cor_idx, diag = FALSE)])
  
  expected_len <- n * (n - 1) / 2
  if (length(dist_vec) != expected_len) {
    stop("cluster_indices: length(dist_vec) = ", length(dist_vec),
         " but expected ", expected_len,
         ". Something is off with the correlation matrix shape.")
  }
  
  dist_obj <- structure(
    dist_vec,
    Size   = n,
    Diag   = FALSE,
    Upper  = FALSE,
    method = "1 - cor",
    Labels = labs          # 🔑 this is what we were missing
  )
  class(dist_obj) <- "dist"
  
  if (is.na(attr(dist_obj, "Size")) || attr(dist_obj, "Size") > 65536) {
    stop("cluster_indices: constructed dist object has invalid Size attribute (",
         attr(dist_obj, "Size"), ").")
  }
  
  # 4) Hierarchical clustering
  hcl <- hclust(dist_obj, method = method)
  
  list(
    hcl       = hcl,
    corMat    = cor_idx,
    used_cols = colnames(idx_mat_good)
  )
}

# Smart selection of k-levels
choose_k_levels <- function(n_idx) {
  raw_k <- c(
    round(n_idx / 50),
    round(n_idx / 25),
    round(n_idx / 10),
    10, 5, 3, 2
  )
  k_levels <- sort(unique(pmin(pmax(raw_k, 2), n_idx)))
  k_levels
}

build_index_cluster_labels <- function(hcl, idx_names) {
  n_idx    <- length(idx_names)
  k_levels <- choose_k_levels(n_idx)
  
  cluster_df <- data.frame(SecId = idx_names, stringsAsFactors = FALSE)
  
  for (k in k_levels) {
    cl <- cutree(hcl, k = k)
    cl <- cl[idx_names]  # align order
    col_name <- paste0("cluster_k", k)
    cluster_df[[col_name]] <- cl
  }
  
  list(
    cluster_df = cluster_df,
    k_levels   = k_levels
  )
}

############################################################
# 5. Backfill helper
############################################################

build_manager_backfill_from_indices <- function(dates,
                                                target_vec,
                                                idx_mat,
                                                donor_secid_order,
                                                index_metadata) {
  if (!is.matrix(idx_mat)) idx_mat <- as.matrix(idx_mat)
  if (length(target_vec) != nrow(idx_mat)) {
    stop("build_manager_backfill_from_indices: length(target_vec) != nrow(idx_mat).")
  }
  
  donor_ids <- intersect(donor_secid_order, colnames(idx_mat))
  if (length(donor_ids) == 0) {
    stop("build_manager_backfill_from_indices: no overlap between donor_secid_order and idx_mat columns.")
  }
  
  bf        <- target_vec
  source_tp <- rep("target", length(bf))
  donor_id  <- rep(NA_character_, length(bf))
  donor_nm  <- rep(NA_character_, length(bf))
  
  for (i in seq_along(bf)) {
    if (!is.na(bf[i])) next  # live target data
    
    for (sec in donor_ids) {
      val <- idx_mat[i, sec]
      if (is.na(val)) next
      
      bf[i]        <- val
      source_tp[i] <- "index"
      donor_id[i]  <- sec
      
      nm <- index_metadata$Name[index_metadata$SecId == sec]
      donor_nm[i] <- ifelse(length(nm) > 0, nm[1], NA_character_)
      break
    }
  }
  
  data.frame(
    Date              = dates,
    target_return     = target_vec,
    backfilled_return = bf,
    source_type       = source_tp,
    donor_SecId       = donor_id,
    donor_Name        = donor_nm,
    stringsAsFactors  = FALSE
  )
}

############################################################
# 6. Main pipeline: US Fund Utilities + MMUIX
############################################################

category_name <- "US Fund Utilities"
target_ticker <- "MMUIX"

mf_list        <- dbReadTable(con_mf,  "mf_etf_list_unique")
index_metadata <- dbReadTable(con_idx, "index_list_complete")

target_row <- mf_list %>%
  dplyr::filter(Ticker == target_ticker,
                Morningstar.Category == category_name)

if (nrow(target_row) == 0) {
  stop("Target fund not found for ticker = ", target_ticker,
       " in category ", category_name)
}

target_secid <- target_row$SecId[1]
cat("Target SecId: ", target_secid, "\n")

cat_data <- load_category_manager_returns_wide(
  con_mf,
  category_name = category_name,
  use_unique_list = TRUE
)
mgr_wide <- cat_data$mgr_wide
cat("mgr_wide shape: ", nrow(mgr_wide), " rows x ", ncol(mgr_wide), " cols\n")

############################################################
# 7. Category-level index correlations (and correlation mats)
############################################################

cor_res    <- compute_index_category_correlations_from_wide(
  idx_wide  = idx_wide,
  mgr_wide  = mgr_wide,
  min_pairs = 12L
)

cat_comp      <- cor_res$cat_composite      # category average series
idx_cor_df    <- cor_res$idx_cor_df %>%
  dplyr::filter(!is.na(cor_with_category))
dates_corr    <- cor_res$dates
idx_mat_corr  <- cor_res$idx_mat   # [T x N_idx] aligned to mgr universe
mgr_mat_corr  <- cor_res$mgr_mat   # [T x N_mgr]

cat("Indices with non-NA corr to category: ", nrow(idx_cor_df), "\n")

############################################################
# 8. Choose donor indices (top N by |corr|)
############################################################

top_N <- 1000L
idx_cor_df_top <- idx_cor_df %>%
  arrange(desc(abs(cor_with_category))) %>%
  slice(1:min(top_N, n()))

donor_secid_order <- idx_cor_df_top$SecId
cat("Using ", length(donor_secid_order),
    " indices (top by |corr to category|) as donors.\n")

############################################################
# 9. Hierarchical clustering on relevant indices
############################################################

# Subset the correlation-aligned index matrix to donor universe
idx_mat_rel <- idx_mat_corr[, donor_secid_order, drop = FALSE]

clust_res <- cluster_indices(idx_mat_rel, method = "average",
                             min_obs_per_index = 12L)

cluster_labels <- build_index_cluster_labels(
  hcl       = clust_res$hcl,
  idx_names = clust_res$used_cols  # columns that survived filtering
)

index_clusters_df <- cluster_labels$cluster_df   # <-- this is your
#     “what index is in
#     what hierarchy level”
index_clusters_df <- index_clusters_df %>%
  dplyr::left_join(
    index_metadata %>% dplyr::select(SecId, Name),
    by = "SecId"
  ) %>%
  dplyr::relocate(Name, .after = SecId)   # optional, nicer layout

k_levels <- cluster_labels$k_levels

cat("Cluster k-levels used: ", paste(k_levels, collapse = ", "), "\n")
cat("index_clusters_df rows: ", nrow(index_clusters_df), "\n")

############################################################
# 10. Build FULL date grid for target + donor indices
############################################################

idx_wide_donors <- idx_wide %>%
  dplyr::select(Date, all_of(donor_secid_order)) %>%
  arrange(Date)

target_query <- sprintf(
  'SELECT Date, "Monthly.Return" AS ret FROM mf_etf_returns WHERE SecId = "%s"',
  target_secid
)

target_full_df <- dbGetQuery(con_mf, target_query) %>%
  mutate(Date = as.Date(Date)) %>%
  arrange(Date)

full_dates <- sort(unique(c(idx_wide_donors$Date, target_full_df$Date)))

full_df <- tibble(Date = full_dates) %>%
  left_join(idx_wide_donors, by = "Date") %>%
  left_join(target_full_df,  by = "Date")

idx_mat_full    <- as.matrix(full_df[, donor_secid_order, drop = FALSE])
colnames(idx_mat_full) <- donor_secid_order
target_vec_full <- full_df$ret
dates_full      <- full_df$Date

cat("Full grid: ", length(dates_full), " dates x ",
    ncol(idx_mat_full), " donor indices\n")

############################################################
# 11. Build backfilled series
############################################################

backfill_df <- build_manager_backfill_from_indices(
  dates             = dates_full,
  target_vec        = target_vec_full,
  idx_mat           = idx_mat_full,
  donor_secid_order = donor_secid_order,
  index_metadata    = index_metadata
)

cat("\nSource type breakdown (target vs index):\n")
print(table(backfill_df$source_type, useNA = "ifany"))

############################################################
# 12. Join in:
#     (a) donor correlation to category avg
#     (b) donor hierarchy cluster IDs at each k-level
############################################################

# (a) correlation to category avg
backfill_df <- backfill_df %>%
  left_join(
    idx_cor_df %>%
      dplyr::select(SecId, cor_with_category) %>%
      rename(donor_cor_with_category = cor_with_category),
    by = c("donor_SecId" = "SecId")
  )

# (b) hierarchy cluster levels
cluster_df_renamed <- index_clusters_df
cluster_cols <- setdiff(names(cluster_df_renamed), "SecId")
names(cluster_df_renamed)[names(cluster_df_renamed) != "SecId"] <-
  paste0("donor_", cluster_cols)

backfill_df <- backfill_df %>%
  left_join(
    cluster_df_renamed,
    by = c("donor_SecId" = "SecId")
  )

############################################################
# 13. (Optional) Inspect results
############################################################

cat("\nTail of backfill_df:\n")
print(tail(backfill_df, 10))

cat("\nExample rows with donor usage (source_type == 'index'):\n")
print(
  backfill_df %>%
    dplyr::filter(source_type == "index") %>%
    head(20)
)

cat("\nindex_clusters_df (first few rows):\n")
print(head(index_clusters_df, 10))

# Objects of interest:
# - backfill_df: includes donor_SecId, donor_Name,
#   donor_cor_with_category, donor_cluster_kX columns.
# - index_clusters_df: SecId + cluster_k2, cluster_k3, ..., for all indices
#   that passed filtering & clustering.

