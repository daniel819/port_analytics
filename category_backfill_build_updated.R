################################################################################
# Category Backfill (MONTHLY)
# - robust alignment + safe correlations
# - pure-index backfill (stable)
# - donor selection: top N overall + top K per decade
# - min correlation threshold
# - filters donors with too few obs / zero variance to avoid failures
# - robust warning handling in the outer loop
################################################################################

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(lubridate)
  library(DBI)
  library(RSQLite)
})

################################################################################
# 0) Small helpers
################################################################################

safe_cor <- function(x, y, min_pairs = 12L) {
  ok <- is.finite(x) & is.finite(y)
  if (sum(ok) < min_pairs) return(NA_real_)
  
  xok <- x[ok]; yok <- y[ok]
  # avoid cor() warnings: constant series -> undefined correlation
  if (sd(xok) == 0 || sd(yok) == 0) return(NA_real_)
  
  cor(xok, yok)
}

safe_beta <- function(cat_comp, idx_series, min_pairs = 12L) {
  ok <- is.finite(cat_comp) & is.finite(idx_series)
  if (sum(ok) < min_pairs) return(NA_real_)
  
  x <- idx_series[ok]
  y <- cat_comp[ok]
  
  # avoid lm() instability / nonsense beta if either is constant
  if (sd(x) == 0 || sd(y) == 0) return(NA_real_)
  
  coef(lm(y ~ x))[2]
}

select_donors_overall_plus_decades <- function(
    idx_cor_df_overall,
    idx_cor_df_by_decade,
    top_N = 300L,
    top_per_decade = 10L,
    min_cor = 0.8,
    min_cor_decade = 0.8,
    prefer_positive = TRUE
) {
  overall <- idx_cor_df_overall %>%
    filter(is.finite(cor_with_category))
  
  if (prefer_positive) overall <- overall %>% filter(cor_with_category > 0)
  
  overall_sel <- overall %>%
    filter(cor_with_category >= min_cor) %>%
    arrange(desc(cor_with_category)) %>%
    slice_head(n = top_N) %>%      # <-- FIX: no min(top_N, n())
    pull(SecId)
  
  decade_sel <- idx_cor_df_by_decade %>%
    filter(is.finite(cor_decade)) %>%
    { if (prefer_positive) filter(., cor_decade > 0) else . } %>%
    filter(cor_decade >= min_cor_decade) %>%
    group_by(decade) %>%
    arrange(desc(cor_decade), .by_group = TRUE) %>%
    slice_head(n = top_per_decade) %>%
    ungroup() %>%
    pull(SecId)
  
  unique(c(overall_sel, decade_sel))
}

get_common_dates <- function(idx_wide, mgr_wide) {
  d1 <- as.numeric(as.Date(idx_wide$Date))
  d2 <- as.numeric(as.Date(mgr_wide$Date))
  cd_num <- sort(intersect(d1, d2))
  as.Date(cd_num, origin = "1970-01-01")
}

align_index_and_managers_wide <- function(idx_wide, mgr_wide) {
  idx_wide <- idx_wide %>% mutate(Date = as.Date(Date))
  mgr_wide <- mgr_wide %>% mutate(Date = as.Date(Date))
  
  common_dates <- get_common_dates(idx_wide, mgr_wide)
  if (length(common_dates) == 0) stop("align_index_and_managers_wide: 0 common dates.")
  
  idx_aligned <- idx_wide %>% filter(Date %in% common_dates) %>% arrange(Date)
  mgr_aligned <- mgr_wide %>% filter(Date %in% common_dates) %>% arrange(Date)
  
  idx_mat <- as.matrix(idx_aligned[, -1, drop = FALSE])
  mgr_mat <- as.matrix(mgr_aligned[, -1, drop = FALSE])
  colnames(idx_mat) <- colnames(idx_aligned)[-1]
  colnames(mgr_mat) <- colnames(mgr_aligned)[-1]
  
  storage.mode(idx_mat) <- "numeric"
  storage.mode(mgr_mat) <- "numeric"
  
  list(
    dates   = idx_aligned$Date,
    idx_mat = idx_mat,
    mgr_mat = mgr_mat
  )
}
index_history_stats <- function(idx_wide, secids) {
  idx_wide <- idx_wide %>% dplyr::mutate(Date = as.Date(Date)) %>% dplyr::arrange(Date)
  secids <- intersect(secids, setdiff(names(idx_wide), "Date"))
  if (length(secids) == 0) return(tibble::tibble(SecId=character(), first_date=as.Date(character()), n_ok=integer()))
  
  out <- lapply(secids, function(sec) {
    x <- idx_wide[[sec]]
    ok <- is.finite(x)
    n_ok <- sum(ok)
    first_date <- if (n_ok == 0) as.Date(NA) else min(idx_wide$Date[ok], na.rm = TRUE)
    tibble::tibble(SecId = sec, first_date = first_date, n_ok = n_ok)
  })
  
  dplyr::bind_rows(out)
}

build_donor_orders_min_corr_plus_history <- function(
    idx_wide,
    idx_cor_df_overall,       # tibble: SecId, cor_with_category (overlap window)
    donor_candidates_post,    # your selected donor set (e.g., 310)
    dates_corr,
    cat_comp,
    min_cor_post = 0.20,
    min_cor_pre  = NULL,      # can be lower than post
    min_pairs_pre = 120L,     # ~10 years monthly obs pre-inception
    prefer_positive = TRUE
) {
  idx_wide <- idx_wide %>% dplyr::mutate(Date = as.Date(Date)) %>% dplyr::arrange(Date)
  
  if (is.null(min_cor_pre)) min_cor_pre <- min_cor_post
  
  # category inception = first finite composite on overlap window
  cat_start_date <- suppressWarnings(min(as.Date(dates_corr)[is.finite(cat_comp)], na.rm = TRUE))
  if (!is.finite(as.numeric(cat_start_date))) cat_start_date <- min(idx_wide$Date, na.rm = TRUE)
  
  # ---- POST donors: restrict to your selected set ----
  post_tbl <- idx_cor_df_overall %>%
    dplyr::filter(SecId %in% donor_candidates_post, is.finite(cor_with_category))
  
  if (prefer_positive) post_tbl <- post_tbl %>% dplyr::filter(cor_with_category > 0)
  
  post_tbl <- post_tbl %>% dplyr::filter(cor_with_category >= min_cor_post)
  
  donor_order_post <- post_tbl %>%
    dplyr::arrange(dplyr::desc(cor_with_category)) %>%
    dplyr::pull(SecId)
  
  # ---- PRE donors: allow ALL indices (not just donor_candidates_post) ----
  all_idx_secids <- setdiff(names(idx_wide), "Date")
  
  pre_tbl <- idx_cor_df_overall %>%
    dplyr::filter(SecId %in% all_idx_secids, is.finite(cor_with_category))
  
  if (prefer_positive) pre_tbl <- pre_tbl %>% dplyr::filter(cor_with_category > 0)
  
  pre_tbl <- pre_tbl %>% dplyr::filter(cor_with_category >= min_cor_pre)
  
  if (nrow(pre_tbl) == 0) {
    return(list(
      cat_start_date    = cat_start_date,
      donor_order_post  = donor_order_post,
      donor_order_pre   = character(0)
    ))
  }
  
  # compute first_date and count of finite obs pre-inception for just the eligible pre set
  donor_hist <- lapply(pre_tbl$SecId, function(sec) {
    x <- idx_wide[[sec]]
    d <- idx_wide$Date
    ok <- is.finite(x)
    
    first_date <- if (any(ok)) min(d[ok]) else as.Date(NA)
    n_pre <- sum(ok & d < cat_start_date)
    
    tibble::tibble(SecId = sec, first_date = first_date, n_pre = as.integer(n_pre))
  }) %>% dplyr::bind_rows()
  
  pre_tbl2 <- pre_tbl %>% dplyr::left_join(donor_hist, by = "SecId")
  
  donor_order_pre <- pre_tbl2 %>%
    dplyr::filter(!is.na(first_date), first_date < cat_start_date, n_pre >= min_pairs_pre) %>%
    dplyr::arrange(first_date, dplyr::desc(cor_with_category), dplyr::desc(n_pre)) %>%
    dplyr::pull(SecId)
  
  list(
    cat_start_date    = cat_start_date,
    donor_order_post  = donor_order_post,
    donor_order_pre   = donor_order_pre
  )
}




compute_index_category_correlations_from_wide <- function(idx_wide, mgr_wide, min_pairs = 12L) {
  aligned <- align_index_and_managers_wide(idx_wide, mgr_wide)
  dates   <- aligned$dates
  idx_mat <- aligned$idx_mat
  mgr_mat <- aligned$mgr_mat
  
  cat("DEBUG *_from_wide: mgr_mat dims = ", nrow(mgr_mat), " x ", ncol(mgr_mat),
      " , idx_mat dims = ", nrow(idx_mat), " x ", ncol(idx_mat), "\n", sep="")
  
  # category composite: equal-weight manager avg each month
  cat_comp <- apply(mgr_mat, 1, function(x) {
    if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
  })
  
  idx_names <- colnames(idx_mat)
  cor_vec <- sapply(idx_names, function(sec) safe_cor(cat_comp, idx_mat[, sec], min_pairs = min_pairs))
  
  idx_cor_df <- tibble(
    SecId = idx_names,
    cor_with_category = as.numeric(cor_vec)
  ) %>% arrange(desc(cor_with_category))
  
  list(
    cat_composite = cat_comp,
    idx_cor_df    = idx_cor_df,
    dates         = dates,
    idx_mat       = idx_mat,
    mgr_mat       = mgr_mat
  )
}



build_pure_index_backfill_from_indices_dateaware <- function(
    dates,
    idx_mat,
    donor_order_post,
    donor_order_pre,
    cat_start_date,
    index_metadata
) {
  if (!is.matrix(idx_mat)) idx_mat <- as.matrix(idx_mat)
  storage.mode(idx_mat) <- "numeric"
  dates <- as.Date(dates)
  
  donors_post <- intersect(donor_order_post, colnames(idx_mat))
  donors_pre  <- intersect(donor_order_pre,  colnames(idx_mat))
  
  if (length(donors_post) == 0) stop("No overlap between donor_order_post and idx_mat columns.")
  
  n <- nrow(idx_mat)
  out_ret  <- rep(NA_real_, n)
  out_id   <- rep(NA_character_, n)
  out_name <- rep(NA_character_, n)
  
  for (i in seq_len(n)) {
    use_pre <- !is.na(cat_start_date) && !is.na(dates[i]) && dates[i] < cat_start_date
    donors_use <- if (use_pre && length(donors_pre) > 0) donors_pre else donors_post
    
    for (sec in donors_use) {
      v <- idx_mat[i, sec]
      if (!is.finite(v)) next
      
      out_ret[i] <- v
      out_id[i]  <- sec
      nm <- index_metadata$Name[index_metadata$SecId == sec]
      out_name[i] <- if (length(nm) > 0) nm[1] else NA_character_
      break
    }
  }
  
  tibble::tibble(
    Date = dates,
    backfilled_return = out_ret,
    donor_SecId = out_id,
    donor_Name  = out_name
  )
}




################################################################################
# 1) Rolling correlation series + trailing 3y (for metrics / diagnostics)
################################################################################

compute_rolling_corr_series <- function(cat_comp, idx_series, dates,
                                        window_months = 36L, min_pairs = 12L) {
  n <- length(cat_comp)
  if (n == 0 || length(idx_series) != n || length(dates) != n)
    stop("compute_rolling_corr_series: length mismatch.")
  
  out <- rep(NA_real_, n)
  if (all(is.na(cat_comp)) || all(is.na(idx_series))) return(out)
  
  for (i in seq_len(n)) {
    end_date   <- dates[i]
    start_date <- end_date %m-% months(window_months)
    mask <- dates > start_date & dates <= end_date & is.finite(cat_comp) & is.finite(idx_series)
    if (sum(mask) < min_pairs) next
    out[i] <- suppressWarnings(cor(cat_comp[mask], idx_series[mask]))
  }
  out
}

compute_trailing_corr_3y <- function(cat_comp, idx_series, dates, min_pairs = 12L) {
  if (length(cat_comp) != length(idx_series) || length(cat_comp) != length(dates))
    stop("compute_trailing_corr_3y: length mismatch.")
  
  if (all(is.na(cat_comp)) || all(is.na(idx_series))) return(NA_real_)
  
  end_date <- max(dates, na.rm = TRUE)
  start_3y <- end_date %m-% months(36)
  
  mask <- dates >= start_3y & is.finite(cat_comp) & is.finite(idx_series)
  if (sum(mask) < min_pairs) {
    mask <- is.finite(cat_comp) & is.finite(idx_series)
    if (sum(mask) < min_pairs) return(NA_real_)
  }
  suppressWarnings(cor(cat_comp[mask], idx_series[mask]))
}

################################################################################
# 2) Donor selection: top N overall + top K per decade + min corr
################################################################################

get_decade_label <- function(d) {
  y <- as.integer(format(d, "%Y"))
  paste0(floor(y / 10) * 10, "s")
}

compute_index_correlations_by_decade <- function(cat_comp, idx_mat, dates, min_pairs = 12L) {
  stopifnot(length(cat_comp) == nrow(idx_mat), length(dates) == nrow(idx_mat))
  decade <- vapply(dates, get_decade_label, character(1))
  
  idx_names <- colnames(idx_mat)
  decades   <- sort(unique(decade))
  
  out <- lapply(decades, function(dec) {
    mask <- decade == dec
    if (sum(mask) < min_pairs) return(NULL)
    
    cor_vec <- sapply(idx_names, function(sec) {
      safe_cor(cat_comp[mask], idx_mat[mask, sec], min_pairs = min_pairs)
    })
    
    tibble(
      decade = dec,
      SecId  = idx_names,
      cor_with_category = as.numeric(cor_vec)
    )
  })
  
  bind_rows(out)
}

select_donors_overall_plus_decades <- function(idx_cor_df_overall,
                                               idx_cor_df_by_decade,
                                               top_N = 300L,
                                               top_per_decade = 10L,
                                               min_cor = 0.0,
                                               min_cor_decade = NULL,
                                               prefer_positive = TRUE) {
  if (is.null(min_cor_decade)) min_cor_decade <- min_cor
  
  overall <- idx_cor_df_overall %>%
    filter(!is.na(cor_with_category)) %>%
    { if (prefer_positive) filter(., cor_with_category > 0) else . } %>%
    filter(cor_with_category >= min_cor) %>%
    arrange(desc(cor_with_category)) %>%
    slice_head(n = top_N) %>%
    pull(SecId)
  
  decade <- idx_cor_df_by_decade %>%
    filter(!is.na(cor_with_category)) %>%
    { if (prefer_positive) filter(., cor_with_category > 0) else . } %>%
    filter(cor_with_category >= min_cor_decade) %>%
    group_by(decade) %>%
    arrange(desc(cor_with_category), .by_group = TRUE) %>%
    slice_head(n = top_per_decade) %>%
    ungroup() %>%
    pull(SecId)
  
  unique(c(overall, decade))
}

################################################################################
# 3) Pure index backfill (stable method)
################################################################################

build_pure_index_backfill_from_indices <- function(dates, idx_mat, donor_secid_order, index_metadata) {
  if (!is.matrix(idx_mat)) idx_mat <- as.matrix(idx_mat)
  storage.mode(idx_mat) <- "numeric"
  
  donor_ids <- intersect(donor_secid_order, colnames(idx_mat))
  if (length(donor_ids) == 0) stop("build_pure_index_backfill_from_indices: no donors in idx_mat")
  
  n <- nrow(idx_mat)
  bf <- rep(NA_real_, n)
  donor_id <- rep(NA_character_, n)
  donor_name <- rep(NA_character_, n)
  
  for (i in seq_len(n)) {
    for (sec in donor_ids) {
      val <- idx_mat[i, sec]
      if (!is.finite(val)) next
      bf[i] <- val
      donor_id[i] <- sec
      nm <- index_metadata$Name[index_metadata$SecId == sec]
      donor_name[i] <- if (length(nm) > 0) nm[1] else NA_character_
      break
    }
  }
  
  tibble(
    Date = as.Date(dates),
    backfilled_return = bf,
    donor_SecId = donor_id,
    donor_Name  = donor_name
  )
}

################################################################################
# 4) Load index returns (WIDE, MONTHLY) once
################################################################################

load_index_returns_wide <- function(con_idx) {
  idx_df <- dbGetQuery(
    con_idx,
    'SELECT SecId, Date, "Monthly.Return" AS ret FROM index_returns'
  ) %>%
    mutate(Date = as.Date(Date)) %>%
    arrange(Date)
  
  idx_df %>%
    pivot_wider(id_cols = Date, names_from = SecId, values_from = ret) %>%
    arrange(Date)
}

################################################################################
# 5) Load category manager returns (WIDE, MONTHLY)
################################################################################

load_category_manager_returns_wide <- function(con_mf, category_name, use_unique_list = TRUE) {
  list_table_name <- if (use_unique_list) "mf_etf_list_unique" else "mf_etf_list_clean"
  mf_list <- dbReadTable(con_mf, list_table_name)
  
  if (!"Morningstar.Category" %in% names(mf_list)) {
    stop("Expected 'Morningstar.Category' column in ", list_table_name)
  }
  
  cat_list <- mf_list %>%
    filter(Morningstar.Category == category_name) %>%
    filter(!is.na(SecId), SecId != "") %>%
    distinct(SecId, .keep_all = TRUE)
  
  mgr_secids <- unique(cat_list$SecId)
  if (length(mgr_secids) == 0) {
    return(list(mgr_wide = tibble(Date = as.Date(character(0))), cat_list = cat_list))
  }
  
  # Query returns for those SecIds
  secid_sql <- paste0("'", mgr_secids, "'", collapse = ",")
  query <- paste0(
    'SELECT SecId, Date, "Monthly.Return" AS ret ',
    'FROM mf_etf_returns ',
    'WHERE SecId IN (', secid_sql, ')'
  )
  
  mgr_df <- dbGetQuery(con_mf, query) %>%
    mutate(Date = as.Date(Date)) %>%
    arrange(Date)
  
  mgr_wide <- mgr_df %>%
    pivot_wider(id_cols = Date, names_from = SecId, values_from = ret) %>%
    arrange(Date)
  
  list(mgr_wide = mgr_wide, cat_list = cat_list)
}

################################################################################
# 6) Build backfill for ONE category (WORKING VERSION)
################################################################################

build_category_backfill_for_one_category <- function(category_name,
                                                     idx_wide,
                                                     con_mf,
                                                     index_metadata,
                                                     # donor controls
                                                     top_N_overall  = 300L,
                                                     top_per_decade = 10L,
                                                     min_cor        = 0.8,
                                                     min_cor_decade = 0.8,
                                                     # pre-history controls
                                                     min_pairs_pre  = 120L,  # ~10 years monthly obs pre-inception
                                                     # other controls
                                                     min_pairs = 12L) {
  
  cat("===== CATEGORY:", category_name, "=====\n")
  
  # 1) Load managers
  cat_data <- load_category_manager_returns_wide(con_mf, category_name, use_unique_list = TRUE)
  mgr_wide <- cat_data$mgr_wide
  
  if (nrow(mgr_wide) == 0 || ncol(mgr_wide) <= 1) {
    warning("No manager data for category ", category_name)
    return(NULL)
  }
  
  # 2) Correlations on aligned window (idx vs category composite)
  cor_res <- compute_index_category_correlations_from_wide(idx_wide, mgr_wide, min_pairs = min_pairs)
  
  cat_comp     <- cor_res$cat_composite
  idx_cor_df   <- cor_res$idx_cor_df %>% dplyr::filter(is.finite(cor_with_category))
  dates_corr   <- as.Date(cor_res$dates)
  idx_mat_corr <- cor_res$idx_mat
  
  if (nrow(idx_cor_df) == 0) {
    warning("No usable index correlations for category ", category_name)
    return(NULL)
  }
  cat("Usable indices (non-NA corr to category): ", nrow(idx_cor_df), "\n")
  
  # 3) Per-decade correlations + donor set
  idx_cor_df_by_decade <- compute_index_correlations_by_decade(
    cat_comp   = cat_comp,
    idx_mat    = idx_mat_corr,
    dates      = dates_corr,
    min_pairs  = min_pairs
  )
  
  donor_secid_order <- select_donors_overall_plus_decades(
    idx_cor_df_overall   = idx_cor_df %>% dplyr::select(SecId, cor_with_category),
    idx_cor_df_by_decade = idx_cor_df_by_decade,
    top_N          = top_N_overall,
    top_per_decade = top_per_decade,
    min_cor        = min_cor,
    min_cor_decade = min_cor_decade,
    prefer_positive = TRUE
  )
  
  cat("Using ", length(donor_secid_order),
      " donors (", top_N_overall, " overall + ", top_per_decade,
      "/decade; min_cor ", min_cor, " / ", min_cor_decade, ").\n", sep = "")
  
  if (length(donor_secid_order) == 0) {
    warning("No donors survived min correlation thresholds for ", category_name)
    return(NULL)
  }
  
  # 4) Build full-date donor matrix from idx_wide
  # 4) Build donor orders (post vs pre) using min_cor and history
  donor_orders <- build_donor_orders_min_corr_plus_history(
    idx_wide              = idx_wide,
    idx_cor_df_overall    = idx_cor_df %>% dplyr::select(SecId, cor_with_category),
    donor_candidates_post = donor_secid_order,  # your 310 candidate donors
    dates_corr            = dates_corr,
    cat_comp              = cat_comp,
    min_cor_post          = min_cor,
    min_cor_pre           = min_cor_decade,     # or set lower, e.g. 0.10
    min_pairs_pre         = min_pairs_pre,
    prefer_positive       = TRUE
  )
  
  cat_start_date         <- donor_orders$cat_start_date
  donor_secid_order_post <- donor_orders$donor_order_post
  donor_secid_order_pre  <- donor_orders$donor_order_pre
  
  cat("Category inception (composite start): ", as.character(cat_start_date), "\n")
  cat("Post donors: ", length(donor_secid_order_post),
      " | Pre donors: ", length(donor_secid_order_pre), "\n")
  
  # Align cat composite onto full_dates later; build cat_comp_df now
  cat_comp_df <- tibble::tibble(Date = dates_corr, cat_comp = cat_comp)
  
  # 5) Build full-date donor matrix from idx_wide using union(post, pre)
  idx_wide <- idx_wide %>% dplyr::mutate(Date = as.Date(Date)) %>% dplyr::arrange(Date)
  
  donors_all <- unique(c(donor_secid_order_post, donor_secid_order_pre))
  donors_all <- intersect(donors_all, names(idx_wide))
  donors_all <- setdiff(donors_all, "Date")
  
  if (length(donors_all) == 0) {
    warning("No donors available in idx_wide after union(post, pre) for ", category_name)
    return(NULL)
  }
  
  idx_wide_donors <- idx_wide %>%
    dplyr::select(Date, dplyr::all_of(donors_all)) %>%
    dplyr::arrange(Date)
  
  full_dates <- sort(unique(idx_wide_donors$Date))
  full_df <- tibble::tibble(Date = full_dates) %>%
    dplyr::left_join(idx_wide_donors, by = "Date")
  
  idx_mat_full <- as.matrix(full_df[, donors_all, drop = FALSE])
  storage.mode(idx_mat_full) <- "numeric"
  colnames(idx_mat_full) <- donors_all
  
  # Filter donors: too few obs OR zero variance (global)
  ok_donor <- apply(idx_mat_full, 2, function(x) {
    xok <- x[is.finite(x)]
    if (length(xok) < min_pairs) return(FALSE)
    if (sd(xok) == 0) return(FALSE)
    TRUE
  })
  
  donors_all <- donors_all[ok_donor]
  idx_mat_full <- idx_mat_full[, donors_all, drop = FALSE]
  
  # Restrict post/pre orders to what survived
  donor_secid_order_post <- intersect(donor_secid_order_post, donors_all)
  donor_secid_order_pre  <- intersect(donor_secid_order_pre,  donors_all)
  
  if (length(donor_secid_order_post) == 0) {
    warning("All post donors filtered out; cannot backfill for ", category_name)
    return(NULL)
  }
  
  # 6) Align cat composite onto full_dates (reference only)
  cat_vec_full <- tibble::tibble(Date = full_dates) %>%
    dplyr::left_join(cat_comp_df, by = "Date") %>%
    dplyr::arrange(Date) %>%
    dplyr::pull(cat_comp)
  
  # 7) Run date-aware pure index backfill
  index_backfill_df <- build_pure_index_backfill_from_indices_dateaware(
    dates            = full_dates,
    idx_mat          = idx_mat_full,
    donor_order_post = donor_secid_order_post,
    donor_order_pre  = donor_secid_order_pre,
    cat_start_date   = cat_start_date,
    index_metadata   = index_metadata
  )
  
  backfill_df <- tibble::as_tibble(index_backfill_df) %>%
    dplyr::mutate(
      Morningstar.Category = category_name,
      cat_composite        = cat_vec_full,
      source_type          = ifelse(is.na(donor_SecId), NA_character_, "index")
    ) %>%
    dplyr::relocate(Morningstar.Category, .before = 1)
  
  # 7) Donor summary metrics (computed on corr-aligned window)
  used_donors <- unique(backfill_df$donor_SecId[!is.na(backfill_df$donor_SecId)])
  if (length(used_donors) == 0) {
    return(list(category_name = category_name,
                backfill_df = backfill_df,
                donor_summary = tibble::tibble()))
  }
  
  idx_mat_corr <- as.matrix(idx_mat_corr)
  storage.mode(idx_mat_corr) <- "numeric"
  
  cor3y_vec   <- setNames(rep(NA_real_, length(used_donors)), used_donors)
  corfull_vec <- setNames(rep(NA_real_, length(used_donors)), used_donors)
  beta_vec    <- setNames(rep(NA_real_, length(used_donors)), used_donors)
  p05_vec     <- setNames(rep(NA_real_, length(used_donors)), used_donors)
  p10_vec     <- setNames(rep(NA_real_, length(used_donors)), used_donors)
  
  for (sec in used_donors) {
    if (!sec %in% colnames(idx_mat_corr)) next
    idx_series <- idx_mat_corr[, sec]
    
    cor3y_vec[sec]   <- compute_trailing_corr_3y(cat_comp, idx_series, dates = dates_corr, min_pairs = min_pairs)
    corfull_vec[sec] <- safe_cor(cat_comp, idx_series, min_pairs = min_pairs)
    beta_vec[sec]    <- safe_beta(cat_comp, idx_series, min_pairs = min_pairs)
    
    roll3y <- compute_rolling_corr_series(cat_comp, idx_series, dates = dates_corr,
                                          window_months = 36L, min_pairs = min_pairs)
    if (!all(is.na(roll3y))) {
      qs <- suppressWarnings(quantile(roll3y, probs = c(0.05, 0.10), na.rm = TRUE))
      p05_vec[sec] <- qs[1]
      p10_vec[sec] <- qs[2]
    }
  }
  
  metrics_df <- tibble::tibble(
    donor_SecId       = used_donors,
    corr_3y_category  = as.numeric(cor3y_vec[used_donors]),
    cor_full_category = as.numeric(corfull_vec[used_donors]),
    beta_category     = as.numeric(beta_vec[used_donors]),
    roll3y_corr_p05   = as.numeric(p05_vec[used_donors]),
    roll3y_corr_p10   = as.numeric(p10_vec[used_donors])
  )
  
  donor_summary <- backfill_df %>%
    dplyr::filter(!is.na(donor_SecId)) %>%
    dplyr::group_by(donor_SecId) %>%
    dplyr::summarise(
      backfill_start_date = min(Date[is.finite(backfilled_return)]),
      backfill_end_date   = max(Date[is.finite(backfilled_return)]),
      n_months_used       = sum(is.finite(backfilled_return)),
      .groups = "drop"
    ) %>%
    dplyr::mutate(Morningstar.Category = category_name, .before = 1) %>%
    dplyr::left_join(index_metadata %>% dplyr::select(SecId, Name),
                     by = c("donor_SecId" = "SecId")) %>%
    dplyr::left_join(metrics_df, by = "donor_SecId") %>%
    dplyr::arrange(backfill_start_date) %>%
    dplyr::mutate(backfill_rank = dplyr::row_number()) %>%
    dplyr::relocate(backfill_rank, .after = Morningstar.Category)
  
  list(
    category_name = category_name,
    backfill_df   = backfill_df,
    donor_summary = donor_summary,
    donor_order_post = donor_secid_order_post,
    donor_order_pre  = donor_secid_order_pre,
    cat_start_date   = cat_start_date
  )
  
}

################################################################################
# 7) Driver loop over categories (robust warnings + errors)
################################################################################

# ---- DB paths ----
idx_db_path <- "mstar_index_data.sqlite"
mf_db_path  <- "mstar_mf_etf_data.sqlite"

con_idx <- dbConnect(SQLite(), idx_db_path)
con_mf  <- dbConnect(SQLite(), mf_db_path)

# load these once
idx_wide        <- load_index_returns_wide(con_idx)
index_metadata  <- dbReadTable(con_idx, "index_list_complete")
mf_list_all     <- dbReadTable(con_mf, "mf_etf_list_unique")
all_categories  <- sort(unique(mf_list_all$Morningstar.Category))

cat("idx_wide shape: ", nrow(idx_wide), " rows x ", ncol(idx_wide), " cols\n")
cat("Total categories: ", length(all_categories), "\n")

all_backfill_dfs    <- list()
all_donor_summaries <- list()

for (cat_name in all_categories) {
  cat("\n########## Running category:", cat_name, "##########\n")
  
  res <- tryCatch(
    {
      withCallingHandlers(
        build_category_backfill_for_one_category(
          category_name   = cat_name,
          idx_wide        = idx_wide,
          con_mf          = con_mf,
          index_metadata  = index_metadata,
          top_N_overall   = 300L,
          top_per_decade  = 10L,
          min_cor         = 0.8,
          min_cor_decade  = 0.8,
          min_pairs       = 12L
        ),
        warning = function(w) {
          cat("  ⚠️ WARNING:", conditionMessage(w), "\n")
          invokeRestart("muffleWarning")
        }
      )
    },
    error = function(e) {
      cat("  ❌ ERROR:", conditionMessage(e), "\n")
      return(NULL)
    }
  )
  
  if (is.null(res)) {
    cat("  ↩️ Skipping category.\n")
    next
  }
  
  all_backfill_dfs[[cat_name]]    <- res$backfill_df
  all_donor_summaries[[cat_name]] <- res$donor_summary
}

backfill_db_df     <- bind_rows(all_backfill_dfs)
donor_summary_db   <- bind_rows(all_donor_summaries)

cat("\n=== Finished building backfill DB ===\n")
cat("backfill_db_df rows: ", nrow(backfill_db_df), "\n")
cat("donor_summary_db rows: ", nrow(donor_summary_db), "\n")

# optional: write to sqlite / csv
# dbWriteTable(con_mf, "category_backfill_db", backfill_db_df, overwrite = TRUE)
# dbWriteTable(con_mf, "category_backfill_donor_summary", donor_summary_db, overwrite = TRUE)

# cleanup
# dbDisconnect(con_idx); dbDisconnect(con_mf)
