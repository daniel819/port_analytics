############################################################
# 0) Setup
############################################################

library(DBI)
library(RSQLite)
library(dplyr)
library(lubridate)
library(tibble)
library(purrr)
library(stringr)
library(slider)
library(tidyr)
library(readxl)

# Paths to your SQLite DBs (edit if needed)
index_db_path  <- "mstar_index_data.sqlite"
mf_etf_db_path <- "mstar_mf_etf_data.sqlite"

# Fama-French factors file
ff_xlsx_path   <- "inputs/data_reference_guide.xlsx"  # <-- edit if needed
ff_sheet_name  <- "fama_french_factors"

############################################################
# 1) Load index monthly returns from mstar_index_data
############################################################

con_idx <- dbConnect(RSQLite::SQLite(), index_db_path)

index_returns <- dbReadTable(con_idx, "index_returns") %>%
  as_tibble() %>%
  mutate(
    Date           = as.Date(Date),
    Monthly.Return = as.numeric(Monthly.Return) / 100
  )

dbDisconnect(con_idx)

############################################################
# 2) Load fund/ETF returns + master list from mstar_mf_etf_data
############################################################

con_mf <- dbConnect(RSQLite::SQLite(), mf_etf_db_path)

mf_etf_list_unique <- dbReadTable(con_mf, "mf_etf_list_unique") %>%
  as_tibble()

mf_etf_returns <- dbReadTable(con_mf, "mf_etf_returns") %>%
  as_tibble() %>%
  mutate(
    Date           = as.Date(Date),
    Monthly.Return = as.numeric(Monthly.Return) / 100
  )

dbDisconnect(con_mf)

names(mf_etf_list_unique) <- make.names(names(mf_etf_list_unique))

############################################################
# 2B) Load Fama-French factors (FF3) from Excel
############################################################

ff_factors <- read_excel(ff_xlsx_path, sheet = ff_sheet_name) %>%
  as_tibble()

# Normalize column names safely
names(ff_factors) <- make.names(names(ff_factors))

# Expecting: Date, Mkt.RF, SMB, HML, RF (after make.names)
# Convert Date + % -> decimal
ff_factors <- ff_factors %>%
  mutate(
    Date   = as.Date(Date),
    Mkt.RF = as.numeric(Mkt.RF) / 100,
    SMB    = as.numeric(SMB) / 100,
    HML    = as.numeric(HML) / 100,
    RF     = as.numeric(RF) / 100
  ) %>%
  select(Date, Mkt.RF, SMB, HML, RF)

############################################################
# 3) Build fund_info and join category index IDs
############################################################

fund_info <- mf_etf_list_unique %>%
  # Keep NAs and Yes; exclude only explicit "No"
  filter(is.na(Actively.Managed) | Actively.Managed != "No") %>%
  transmute(
    SecId,
    Name,
    Ticker,
    Morningstar.Category,
    Morningstar.Category.Broad.Group,
    Category_Index_SecId = Morningstar.Category.Index.Id,
    Morningstar.Index.Id,
    Investment.Type,
    Firm.Name
  )

fund_returns <- mf_etf_returns %>%
  inner_join(fund_info, by = "SecId") %>%
  filter(!is.na(Category_Index_SecId))

index_returns_small <- index_returns %>%
  select(
    Index_SecId  = SecId,
    Date,
    Index_Return = Monthly.Return
  )

fund_panel <- fund_returns %>%
  left_join(
    index_returns_small,
    by = c("Category_Index_SecId" = "Index_SecId", "Date" = "Date")
  ) %>%
  arrange(SecId, Date)

fund_panel_full <- fund_panel

############################################################
# 3B) Join FF factors onto the panel by Date
############################################################

fund_panel <- fund_panel %>%
  left_join(ff_factors, by = "Date")

############################################################
# 4) Rolling regressions:
#    A) Benchmark regression (your existing alpha/R2)
#    B) FF3 regression alpha (new)
############################################################

# ---- A) Benchmark rolling regression (unchanged) ----
compute_rolling_reg_fast <- function(df, window = 36L) {
  x <- df$Index_Return
  y <- df$Monthly.Return
  n <- length(x)
  w <- window
  
  alpha <- beta <- r_sq <- tracking_error <- rep(NA_real_, n)
  if (n < w) return(tibble(alpha, beta, r_sq, tracking_error))
  
  csx  <- c(0, cumsum(x))
  csy  <- c(0, cumsum(y))
  csxx <- c(0, cumsum(x * x))
  csyy <- c(0, cumsum(y * y))
  csxy <- c(0, cumsum(x * y))
  
  idx <- w:n
  
  Sx  <- csx[idx + 1]  - csx[idx + 1 - w]
  Sy  <- csy[idx + 1]  - csy[idx + 1 - w]
  Sxx <- csxx[idx + 1] - csxx[idx + 1 - w]
  Syy <- csyy[idx + 1] - csyy[idx + 1 - w]
  Sxy <- csxy[idx + 1] - csxy[idx + 1 - w]
  
  mean_x <- Sx / w
  mean_y <- Sy / w
  
  var_x  <- (Sxx - (Sx^2) / w) / (w - 1)
  var_y  <- (Syy - (Sy^2) / w) / (w - 1)
  cov_xy <- (Sxy - (Sx * Sy) / w) / (w - 1)
  
  beta_win  <- cov_xy / var_x
  alpha_win <- mean_y - beta_win * mean_x
  r_sq_win  <- (cov_xy^2) / (var_x * var_y)
  
  var_e  <- var_y + beta_win^2 * var_x - 2 * beta_win * cov_xy
  te_win <- sqrt(pmax(var_e, 0))
  
  alpha[idx]          <- alpha_win
  beta[idx]           <- beta_win
  r_sq[idx]           <- r_sq_win
  tracking_error[idx] <- te_win
  
  tibble(alpha, beta, r_sq, tracking_error)
}

# ---- B) FF3 rolling regression alpha (NEW, fast, cumulative-sum OLS) ----
rolling_ff3_alpha_fast <- function(df, window = 36L) {
  # y = fund excess return
  # X = [1, Mkt-RF, SMB, HML]
  # alpha = intercept
  
  df <- df %>% arrange(Date)
  
  y <- df$Monthly.Return - df$RF
  x1 <- df$Mkt.RF
  x2 <- df$SMB
  x3 <- df$HML
  
  n <- length(y)
  w <- window
  
  ff_alpha <- ff_r2 <- rep(NA_real_, n)
  if (n < w) return(tibble(ff_alpha = ff_alpha, ff_r2 = ff_r2))
  
  # If any missing in y or factors, we cannot use cumulative sums directly.
  # So: define "valid" rows and require full validity in each window.
  valid <- is.finite(y) & is.finite(x1) & is.finite(x2) & is.finite(x3)
  
  # We'll set invalid rows to 0 in sums, but also track count of valids
  y0  <- ifelse(valid, y,  0)
  x10 <- ifelse(valid, x1, 0)
  x20 <- ifelse(valid, x2, 0)
  x30 <- ifelse(valid, x3, 0)
  
  # cumulative sums
  cN   <- c(0, cumsum(as.integer(valid)))
  cY   <- c(0, cumsum(y0))
  cY2  <- c(0, cumsum(y0*y0))
  
  cX1  <- c(0, cumsum(x10))
  cX2  <- c(0, cumsum(x20))
  cX3  <- c(0, cumsum(x30))
  
  cX1X1 <- c(0, cumsum(x10*x10))
  cX2X2 <- c(0, cumsum(x20*x20))
  cX3X3 <- c(0, cumsum(x30*x30))
  
  cX1X2 <- c(0, cumsum(x10*x20))
  cX1X3 <- c(0, cumsum(x10*x30))
  cX2X3 <- c(0, cumsum(x20*x30))
  
  cX1Y <- c(0, cumsum(x10*y0))
  cX2Y <- c(0, cumsum(x20*y0))
  cX3Y <- c(0, cumsum(x30*y0))
  
  idx <- w:n
  
  # window sums helper
  win_sum <- function(cs) cs[idx + 1] - cs[idx + 1 - w]
  
  Nw   <- win_sum(cN)
  Sy   <- win_sum(cY)
  Sy2  <- win_sum(cY2)
  
  Sx1  <- win_sum(cX1)
  Sx2  <- win_sum(cX2)
  Sx3  <- win_sum(cX3)
  
  Sx1x1 <- win_sum(cX1X1)
  Sx2x2 <- win_sum(cX2X2)
  Sx3x3 <- win_sum(cX3X3)
  
  Sx1x2 <- win_sum(cX1X2)
  Sx1x3 <- win_sum(cX1X3)
  Sx2x3 <- win_sum(cX2X3)
  
  Sx1y <- win_sum(cX1Y)
  Sx2y <- win_sum(cX2Y)
  Sx3y <- win_sum(cX3Y)
  
  # Require full validity across the whole window
  full_window <- (Nw == w)
  
  # Pre-allocate results for idx positions
  alpha_win <- r2_win <- rep(NA_real_, length(idx))
  
  for (j in seq_along(idx)) {
    if (!full_window[j]) next
    
    # X'X for intercept + 3 factors
    XTX <- matrix(c(
      w,        Sx1[j],   Sx2[j],   Sx3[j],
      Sx1[j],   Sx1x1[j], Sx1x2[j], Sx1x3[j],
      Sx2[j],   Sx1x2[j], Sx2x2[j], Sx2x3[j],
      Sx3[j],   Sx1x3[j], Sx2x3[j], Sx3x3[j]
    ), nrow = 4, byrow = TRUE)
    
    XTy <- c(Sy[j], Sx1y[j], Sx2y[j], Sx3y[j])
    
    # Solve; handle singular
    b <- tryCatch(solve(XTX, XTy), error = function(e) rep(NA_real_, 4))
    if (anyNA(b)) next
    
    # SSE = sum(y^2) - b'X'y
    SSE <- Sy2[j] - sum(b * XTy)
    
    # SST = sum(y^2) - (sum(y)^2)/n
    SST <- Sy2[j] - (Sy[j]^2) / w
    
    # Guard edge cases
    if (!is.finite(SSE) || !is.finite(SST) || SST <= 0) next
    
    alpha_win[j] <- b[1]  # intercept = FF alpha (monthly)
    r2_win[j]    <- 1 - (SSE / SST)
  }
  
  ff_alpha[idx] <- alpha_win
  ff_r2[idx]    <- r2_win
  
  tibble(ff_alpha = ff_alpha, ff_r2 = ff_r2)
}

# ---- Add multi-horizon benchmark alpha + FF alpha in one pass ----
add_multi_horizon_alphas <- function(df) {
  reg_36  <- compute_rolling_reg_fast(df, 36L)
  reg_60  <- compute_rolling_reg_fast(df, 60L)
  reg_120 <- compute_rolling_reg_fast(df, 120L)
  
  ff_36   <- rolling_ff3_alpha_fast(df, 36L)
  ff_60   <- rolling_ff3_alpha_fast(df, 60L)
  ff_120  <- rolling_ff3_alpha_fast(df, 120L)
  
  bind_cols(
    df,
    reg_36 %>% rename(
      alpha_36m          = alpha,
      beta_36m           = beta,
      r_sq_36m           = r_sq,
      tracking_error_36m = tracking_error
    ),
    reg_60 %>% transmute(alpha_60m = alpha),
    reg_120 %>% transmute(alpha_120m = alpha),
    
    # FF3 rolling alpha (monthly)
    ff_36  %>% rename(ff3_alpha_36m = ff_alpha, ff3_r2_36m = ff_r2),
    ff_60  %>% transmute(ff3_alpha_60m  = ff_alpha),
    ff_120 %>% transmute(ff3_alpha_120m = ff_alpha)
  )
}

fund_panel_with_multi <- fund_panel %>%
  filter(!is.na(Monthly.Return), !is.na(Index_Return)) %>%
  group_by(SecId) %>%
  arrange(Date, .by_group = TRUE) %>%
  group_modify(~ add_multi_horizon_alphas(.x)) %>%
  ungroup()

############################################################
# 5A) Baseline forward 12-month realized alpha (no extension)
############################################################

fund_panel_with_fwd_base <- fund_panel_with_multi %>%
  group_by(SecId) %>%
  arrange(Date, .by_group = TRUE) %>%
  mutate(
    one_plus_alpha_month = (1 + Monthly.Return) / (1 + Index_Return),
    fwd_12m_alpha_base = slide_dbl(
      one_plus_alpha_month,
      ~ if (length(.x) < 12) NA_real_ else prod(.x[1:12], na.rm = TRUE) - 1,
      .before   = 0,
      .after    = 11,
      .complete = TRUE
    )
  ) %>%
  ungroup() %>%
  select(-one_plus_alpha_month)

############################################################
# 5B) Forward 12-month realized alpha with 12m extension
############################################################

add_fwd_alpha_with_extension <- function(df) {
  df <- df %>% arrange(Date)
  
  one_plus_alpha_real <- (1 + df$Monthly.Return) / (1 + df$Index_Return)
  alpha_real          <- one_plus_alpha_real - 1
  
  avg_alpha <- mean(alpha_real, na.rm = TRUE)
  if (is.nan(avg_alpha)) avg_alpha <- 0
  
  if (nrow(df) == 0) {
    df$fwd_12m_alpha_ext <- NA_real_
    return(df)
  }
  
  last_real_date <- max(df$Date)
  
  ext_rows <- map_dfr(1:12, function(h) {
    row <- df[nrow(df), ]
    row$Date                 <- last_real_date %m+% months(h)
    row$Monthly.Return       <- NA_real_
    row$Index_Return         <- NA_real_
    row$one_plus_alpha_month <- 1 + avg_alpha
    row
  })
  
  df$one_plus_alpha_month <- one_plus_alpha_real
  
  df_ext <- bind_rows(df, ext_rows) %>%
    arrange(Date) %>%
    mutate(
      fwd_12m_alpha_ext = slide_dbl(
        one_plus_alpha_month,
        ~ if (length(.x) < 12) NA_real_ else prod(.x[1:12], na.rm = TRUE) - 1,
        .before   = 0,
        .after    = 11,
        .complete = TRUE
      )
    )
  
  df_ext %>%
    filter(Date <= last_real_date) %>%
    select(-one_plus_alpha_month)
}

fund_panel_with_fwd_ext <- fund_panel_with_multi %>%
  group_by(SecId) %>%
  group_modify(~ add_fwd_alpha_with_extension(.x)) %>%
  ungroup()

############################################################
# 6) Category filters (your inclusion/exclusion approach)
############################################################

included_patterns <- c(
  "Large Blend","Large Growth","Large Value",
  "Mid-Cap Blend","Mid-Cap Growth","Mid-Cap Value",
  "Small Blend","Small Growth","Small Value",
  "Foreign Large Blend","Foreign Large Growth","Foreign Large Value",
  "Foreign Small/Mid Blend","Foreign Small/Mid Growth","Foreign Small/Mid Value",
  "Global Large-Stock Blend","Global Large-Stock Growth","Global Large-Stock Value",
  "Global Small/Mid Stock",
  "Intermediate Core Bond","Core Bond","Global Bond","Emerging Markets Bond",
  "High Yield Bond","Bank Loan"
)
include_regex <- str_c("(", str_c(included_patterns, collapse = "|"), ")")

excluded_patterns <- c(
  "Inverse","Leverage","Leveraged","Target","Miscellaneous",
  "Muni",
  "Short Government","Intermediate Government","Long Government",
  "Mortgage","Inflation-Protected","Ultra Short","Global Bond-USD Hedged",
  "Multistrategy","Allocation",
  "Equity Energy","Equity Financial","Equity Health","Equity Technology",
  "Equity Utilities","Equity Industrials","Equity Precious Metals","Equity Real Estate"
)
exclude_regex <- str_c("\\b(", str_c(excluded_patterns, collapse = "|"), ")\\b")

############################################################
# 7) analysis_df for grids (baseline vs extension)
############################################################

analysis_df_base <- fund_panel_with_fwd_base %>%
  filter(
    str_detect(Morningstar.Category, regex(include_regex, ignore_case = TRUE)),
    !str_detect(Morningstar.Category, regex(exclude_regex, ignore_case = TRUE))
  )

analysis_df_ext <- fund_panel_with_fwd_ext %>%
  filter(
    str_detect(Morningstar.Category, regex(include_regex, ignore_case = TRUE)),
    !str_detect(Morningstar.Category, regex(exclude_regex, ignore_case = TRUE))
  )

############################################################
# 8) Double-sort grid builder (works for ANY alpha column)
############################################################

build_double_sort_grid <- function(df, alpha_col,
                                   r2_col = "r_sq_36m",
                                   fwd_alpha_col = "fwd_12m_alpha_base") {
  
  df_q <- df %>%
    filter(
      !is.na(.data[[alpha_col]]),
      !is.na(.data[[r2_col]]),
      !is.na(.data[[fwd_alpha_col]])
    ) %>%
    group_by(Morningstar.Category) %>%
    mutate(
      alpha_q = ntile(.data[[alpha_col]], 5L),
      r2_q    = ntile(.data[[r2_col]],  5L)
    ) %>%
    ungroup()
  
  cell_stats <- df_q %>%
    group_by(r2_q, alpha_q) %>%
    summarise(
      n_obs          = n(),
      mean_fwd_alpha = mean(.data[[fwd_alpha_col]], na.rm = TRUE),
      .groups        = "drop"
    )
  
  core <- cell_stats %>%
    select(r2_q, alpha_q, mean_fwd_alpha) %>%
    pivot_wider(
      id_cols      = r2_q,
      names_from   = alpha_q,
      values_from  = mean_fwd_alpha,
      names_prefix = "AlphaQ"
    ) %>%
    arrange(r2_q)
  
  row_avgs <- df_q %>%
    group_by(r2_q) %>%
    summarise(RowAvg = mean(.data[[fwd_alpha_col]], na.rm = TRUE), .groups = "drop")
  
  with_rows <- core %>%
    left_join(row_avgs, by = "r2_q") %>%
    mutate(r2_label = paste0("R2_Q", r2_q)) %>%
    select(r2_label, starts_with("AlphaQ"), RowAvg)
  
  col_avgs <- df_q %>%
    group_by(alpha_q) %>%
    summarise(ColAvg = mean(.data[[fwd_alpha_col]], na.rm = TRUE), .groups = "drop")
  
  bottom_row <- col_avgs %>%
    pivot_wider(names_from = alpha_q, values_from = ColAvg, names_prefix = "AlphaQ") %>%
    mutate(
      r2_label = "All R2",
      RowAvg   = mean(c_across(starts_with("AlphaQ")), na.rm = TRUE)
    ) %>%
    select(r2_label, starts_with("AlphaQ"), RowAvg)
  
  bind_rows(with_rows, bottom_row) %>%
    mutate(r2_label = factor(r2_label, levels = c(paste0("R2_Q", 1:5), "All R2"))) %>%
    arrange(r2_label)
}

############################################################
# 8A) Existing benchmark-based alpha grids (predicting benchmark fwd alpha)
############################################################

grid_bmk_3y_base  <- build_double_sort_grid(analysis_df_base, "alpha_36m",  fwd_alpha_col = "fwd_12m_alpha_base")
grid_bmk_5y_base  <- build_double_sort_grid(analysis_df_base, "alpha_60m",  fwd_alpha_col = "fwd_12m_alpha_base")
grid_bmk_10y_base <- build_double_sort_grid(analysis_df_base, "alpha_120m", fwd_alpha_col = "fwd_12m_alpha_base")

grid_bmk_3y_ext   <- build_double_sort_grid(analysis_df_ext,  "alpha_36m",  fwd_alpha_col = "fwd_12m_alpha_ext")
grid_bmk_5y_ext   <- build_double_sort_grid(analysis_df_ext,  "alpha_60m",  fwd_alpha_col = "fwd_12m_alpha_ext")
grid_bmk_10y_ext  <- build_double_sort_grid(analysis_df_ext,  "alpha_120m", fwd_alpha_col = "fwd_12m_alpha_ext")

############################################################
# 8B) NEW: Fama-French alpha grids (predicting benchmark fwd alpha)
############################################################

grid_ff3_3y_base  <- build_double_sort_grid(analysis_df_base, "ff3_alpha_36m",  fwd_alpha_col = "fwd_12m_alpha_base")
grid_ff3_5y_base  <- build_double_sort_grid(analysis_df_base, "ff3_alpha_60m",  fwd_alpha_col = "fwd_12m_alpha_base")
grid_ff3_10y_base <- build_double_sort_grid(analysis_df_base, "ff3_alpha_120m", fwd_alpha_col = "fwd_12m_alpha_base")

grid_ff3_3y_ext   <- build_double_sort_grid(analysis_df_ext,  "ff3_alpha_36m",  fwd_alpha_col = "fwd_12m_alpha_ext")
grid_ff3_5y_ext   <- build_double_sort_grid(analysis_df_ext,  "ff3_alpha_60m",  fwd_alpha_col = "fwd_12m_alpha_ext")
grid_ff3_10y_ext  <- build_double_sort_grid(analysis_df_ext,  "ff3_alpha_120m", fwd_alpha_col = "fwd_12m_alpha_ext")

############################################################
# Done: you now have BOTH alpha definitions as predictors:
# - benchmark regression alpha_* (your original)
# - ff3_alpha_* (new)
# both predicting benchmark-relative fwd 12m alpha
############################################################


############################################################
# 9) Manager skill scoring (extend to FF factors too)
############################################################

# NOTE: you moved to inclusion/exclusion rules earlier.
# For scoring, I recommend using the same include/exclude filters you use in analysis_df_*,
# NOT banned_regex (which may not exist now).
# If you want "all categories except banned" instead, swap the filter block accordingly.

scoring_df <- fund_panel_with_multi %>%
  filter(
    str_detect(Morningstar.Category, regex(include_regex, ignore_case = TRUE)),
    !str_detect(Morningstar.Category, regex(exclude_regex, ignore_case = TRUE))
  ) %>%
  filter(
    !is.na(alpha_36m), !is.na(r_sq_36m),
    !is.na(ff3_alpha_36m), !is.na(ff3_r2_36m)
  )

percentile_rank <- function(x) {
  n <- sum(!is.na(x))
  if (n <= 1L) return(rep(0.5, length(x)))
  r <- rank(x, ties.method = "average", na.last = "keep")
  (r - 1) / (n - 1)
}

scored_panel <- scoring_df %>%
  group_by(Morningstar.Category, Date) %>%
  mutate(
    # ---- Benchmark-based activity/skill ----
    r2_pct_raw    = percentile_rank(r_sq_36m),
    r2_pct_inv    = 1 - r2_pct_raw,              # higher = more active (lower R²)
    alpha_pct     = percentile_rank(alpha_36m),  # higher = better trailing alpha
    activity_skill_score_bmk = (r2_pct_inv + alpha_pct) / 2,
    
    # ---- FF3-based activity/skill ----
    ff_r2_pct_raw = percentile_rank(ff3_r2_36m),
    ff_r2_pct_inv = 1 - ff_r2_pct_raw,
    ff_alpha_pct  = percentile_rank(ff3_alpha_36m),
    activity_skill_score_ff3 = (ff_r2_pct_inv + ff_alpha_pct) / 2,
    
    # Optional: combo score (equal-weight the two “views”)
    activity_skill_score_combo = (activity_skill_score_bmk + activity_skill_score_ff3) / 2
  ) %>%
  ungroup()

# Latest observation per manager (true last date, not last with fwd alpha)
latest_scores <- scored_panel %>%
  group_by(SecId) %>%
  filter(Date == max(Date, na.rm = TRUE)) %>%
  ungroup()

# Rank within category: benchmark score
latest_scores_ranked_bmk <- latest_scores %>%
  group_by(Morningstar.Category) %>%
  arrange(desc(activity_skill_score_bmk), .by_group = TRUE) %>%
  mutate(category_rank_bmk = row_number()) %>%
  ungroup()

# Rank within category: FF3 score
latest_scores_ranked_ff3 <- latest_scores %>%
  group_by(Morningstar.Category) %>%
  arrange(desc(activity_skill_score_ff3), .by_group = TRUE) %>%
  mutate(category_rank_ff3 = row_number()) %>%
  ungroup()

# Rank within category: combo score
latest_scores_ranked_combo <- latest_scores %>%
  group_by(Morningstar.Category) %>%
  arrange(desc(activity_skill_score_combo), .by_group = TRUE) %>%
  mutate(category_rank_combo = row_number()) %>%
  ungroup()

# Example: top 20 in US Fund Small Growth (FF3)
# latest_scores_ranked_ff3 %>%
#   filter(Morningstar.Category == "US Fund Small Growth") %>%
#   select(Date, Morningstar.Category, SecId, Name, Ticker,
#          ff_r2_pct_inv, ff_alpha_pct, activity_skill_score_ff3, category_rank_ff3) %>%
#   arrange(category_rank_ff3) %>%
#   head(20)


############################################################
# 10) Category-level summary stats + correlations (extend to FF3)
############################################################

winsorize <- function(x, p = 0.01) {
  if (all(is.na(x))) return(x)
  lo <- quantile(x, probs = p,     na.rm = TRUE, type = 7)
  hi <- quantile(x, probs = 1 - p, na.rm = TRUE, type = 7)
  pmin(pmax(x, lo), hi)
}

safe_cor <- function(x, y, min_pairs = 10L) {
  ok <- is.finite(x) & is.finite(y)
  if (sum(ok) < min_pairs) return(NA_real_)
  if (sd(x[ok]) == 0 || sd(y[ok]) == 0) return(NA_real_)
  suppressWarnings(cor(x[ok], y[ok]))
}

summarise_by_category <- function(df,
                                  fwd_col   = "fwd_12m_alpha_base",
                                  win_p     = 0.01,
                                  min_pairs = 10L) {
  df %>%
    group_by(Morningstar.Category) %>%
    summarise(
      n_obs = n(),
      
      # Forward 12m alpha distribution (BENCH-relative outcome)
      fwd_mean   = mean(.data[[fwd_col]], na.rm = TRUE),
      fwd_median = median(.data[[fwd_col]], na.rm = TRUE),
      fwd_sd     = sd(.data[[fwd_col]], na.rm = TRUE),
      fwd_wmean  = mean(winsorize(.data[[fwd_col]], p = win_p), na.rm = TRUE),
      
      # Trailing benchmark-regression alpha (monthly)
      a36_mean   = mean(alpha_36m, na.rm = TRUE),
      a36_median = median(alpha_36m, na.rm = TRUE),
      a36_sd     = sd(alpha_36m, na.rm = TRUE),
      
      a60_mean   = mean(alpha_60m, na.rm = TRUE),
      a60_median = median(alpha_60m, na.rm = TRUE),
      a60_sd     = sd(alpha_60m, na.rm = TRUE),
      
      a120_mean   = mean(alpha_120m, na.rm = TRUE),
      a120_median = median(alpha_120m, na.rm = TRUE),
      a120_sd     = sd(alpha_120m, na.rm = TRUE),
      
      # NEW: Trailing FF3 alpha (monthly)
      ff36_mean   = mean(ff3_alpha_36m, na.rm = TRUE),
      ff36_median = median(ff3_alpha_36m, na.rm = TRUE),
      ff36_sd     = sd(ff3_alpha_36m, na.rm = TRUE),
      
      ff60_mean   = mean(ff3_alpha_60m, na.rm = TRUE),
      ff60_median = median(ff3_alpha_60m, na.rm = TRUE),
      ff60_sd     = sd(ff3_alpha_60m, na.rm = TRUE),
      
      ff120_mean   = mean(ff3_alpha_120m, na.rm = TRUE),
      ff120_median = median(ff3_alpha_120m, na.rm = TRUE),
      ff120_sd     = sd(ff3_alpha_120m, na.rm = TRUE),
      
      # Correlations to forward alpha (safe)
      corr_36   = safe_cor(alpha_36m,        .data[[fwd_col]], min_pairs = min_pairs),
      corr_60   = safe_cor(alpha_60m,        .data[[fwd_col]], min_pairs = min_pairs),
      corr_120  = safe_cor(alpha_120m,       .data[[fwd_col]], min_pairs = min_pairs),
      
      # NEW: FF3 alpha correlations to forward alpha
      corr_ff36  = safe_cor(ff3_alpha_36m,   .data[[fwd_col]], min_pairs = min_pairs),
      corr_ff60  = safe_cor(ff3_alpha_60m,   .data[[fwd_col]], min_pairs = min_pairs),
      corr_ff120 = safe_cor(ff3_alpha_120m,  .data[[fwd_col]], min_pairs = min_pairs),
      
      # paired counts (debug)
      n_pairs_36    = sum(is.finite(alpha_36m)        & is.finite(.data[[fwd_col]])),
      n_pairs_60    = sum(is.finite(alpha_60m)        & is.finite(.data[[fwd_col]])),
      n_pairs_120   = sum(is.finite(alpha_120m)       & is.finite(.data[[fwd_col]])),
      n_pairs_ff36  = sum(is.finite(ff3_alpha_36m)    & is.finite(.data[[fwd_col]])),
      n_pairs_ff60  = sum(is.finite(ff3_alpha_60m)    & is.finite(.data[[fwd_col]])),
      n_pairs_ff120 = sum(is.finite(ff3_alpha_120m)   & is.finite(.data[[fwd_col]])),
      
      .groups = "drop"
    ) %>%
    arrange(desc(n_obs))
}

# Baseline summaries (uses fwd_12m_alpha_base)
category_summary_base <- summarise_by_category(
  analysis_df_base,
  fwd_col   = "fwd_12m_alpha_base",
  win_p     = 0.01,
  min_pairs = 25L
)

# Extension summaries (uses fwd_12m_alpha_ext)
category_summary_ext <- summarise_by_category(
  analysis_df_ext,
  fwd_col   = "fwd_12m_alpha_ext",
  win_p     = 0.01,
  min_pairs = 25L
)


latest_scores_ranked_ff3=latest_scores_ranked_ff3 %>% group_by(Morningstar.Category)%>% mutate(pctile_cat=category_rank_ff3/max(category_rank_ff3))

latest_scores_ranked_ff3 %>%
  filter(grepl("Hartford", Name)) %>%
  ungroup() %>%
  summarise(mean_pctile = mean(pctile_cat, na.rm = TRUE))





################NEW - INCLUDES CUSTOM FAMA FRENCH FACTORS AND A MARKET BASED MODEL #####




############################################################
# 0) Setup
############################################################

library(DBI)
library(RSQLite)
library(dplyr)
library(lubridate)
library(tibble)
library(purrr)
library(stringr)
library(slider)
library(tidyr)
library(readxl)

# Paths
index_db_path  <- "mstar_index_data.sqlite"
mf_etf_db_path <- "mstar_mf_etf_data.sqlite"
ff_xlsx_path   <- "inputs/data_reference_guide.xlsx"

############################################################
# Helpers: date parsing + sheet reading + safe ops
############################################################

parse_mdy_any <- function(x) {
  # Handles Date, POSIXt, Excel serial numerics, and m/d/Y strings
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x))
  if (is.numeric(x)) return(as.Date(x, origin = "1899-12-30"))  # Excel origin
  # character
  x <- as.character(x)
  suppressWarnings(as.Date(x, format = "%m/%d/%Y"))
}

ff_read_sheet <- function(path, sheet) {
  df <- read_excel(path, sheet = sheet) %>% as_tibble()
  names(df) <- make.names(names(df))
  # find a Date-like column
  date_col <- dplyr::coalesce(
    if ("Date" %in% names(df)) "Date" else NA_character_,
    if ("DATE" %in% names(df)) "DATE" else NA_character_,
    if ("date" %in% names(df)) "date" else NA_character_
  )
  if (is.na(date_col)) {
    # fall back: first column
    date_col <- names(df)[1]
  }
  df <- df %>%
    rename(Date = all_of(date_col)) %>%
    mutate(Date = parse_mdy_any(Date)) %>%
    filter(!is.na(Date))
  df
}

winsorize <- function(x, p = 0.01) {
  if (all(is.na(x))) return(x)
  lo <- quantile(x, probs = p,     na.rm = TRUE, type = 7)
  hi <- quantile(x, probs = 1 - p, na.rm = TRUE, type = 7)
  pmin(pmax(x, lo), hi)
}

safe_cor <- function(x, y, min_pairs = 10L) {
  ok <- is.finite(x) & is.finite(y)
  if (sum(ok) < min_pairs) return(NA_real_)
  if (sd(x[ok]) == 0 || sd(y[ok]) == 0) return(NA_real_)
  suppressWarnings(cor(x[ok], y[ok]))
}

percentile_rank <- function(x) {
  n <- sum(!is.na(x))
  if (n <= 1L) return(rep(0.5, length(x)))
  r <- rank(x, ties.method = "average", na.last = "keep")
  (r - 1) / (n - 1)
}

############################################################
# 1) Load index monthly returns
############################################################

con_idx <- dbConnect(RSQLite::SQLite(), index_db_path)

index_returns <- dbReadTable(con_idx, "index_returns") %>%
  as_tibble() %>%
  mutate(
    Date           = as.Date(Date),
    Monthly.Return = as.numeric(Monthly.Return) / 100
  )

dbDisconnect(con_idx)

index_returns_small <- index_returns %>%
  select(Index_SecId = SecId, Date, Index_Return = Monthly.Return)

############################################################
# 2) Load fund/ETF returns + master list
############################################################

con_mf <- dbConnect(RSQLite::SQLite(), mf_etf_db_path)

mf_etf_list_unique <- dbReadTable(con_mf, "mf_etf_list_unique") %>% as_tibble()
mf_etf_returns <- dbReadTable(con_mf, "mf_etf_returns") %>%
  as_tibble() %>%
  mutate(
    Date           = as.Date(Date),
    Monthly.Return = as.numeric(Monthly.Return) / 100
  )

dbDisconnect(con_mf)

names(mf_etf_list_unique) <- make.names(names(mf_etf_list_unique))

fund_info <- mf_etf_list_unique %>%
  # Keep NAs and Yes; exclude only explicit "No"
  filter(is.na(Actively.Managed) | Actively.Managed != "No") %>%
  transmute(
    SecId,
    Name,
    Ticker,
    Morningstar.Category,
    Morningstar.Category.Broad.Group,
    Category_Index_SecId = Morningstar.Category.Index.Id,
    Morningstar.Index.Id,
    Investment.Type,
    Firm.Name
  )

fund_returns <- mf_etf_returns %>%
  inner_join(fund_info, by = "SecId") %>%
  filter(!is.na(Category_Index_SecId))

fund_panel <- fund_returns %>%
  left_join(
    index_returns_small,
    by = c("Category_Index_SecId" = "Index_SecId", "Date" = "Date")
  ) %>%
  arrange(SecId, Date)

############################################################
# 3) Benchmark rolling regression: alpha, beta, R², TE
############################################################

compute_rolling_reg_fast <- function(df, window = 36L) {
  x <- df$Index_Return
  y <- df$Monthly.Return
  n <- length(x)
  w <- window
  
  alpha <- beta <- r_sq <- tracking_error <- rep(NA_real_, n)
  if (n < w) return(tibble(alpha, beta, r_sq, tracking_error))
  
  csx  <- c(0, cumsum(x))
  csy  <- c(0, cumsum(y))
  csxx <- c(0, cumsum(x * x))
  csyy <- c(0, cumsum(y * y))
  csxy <- c(0, cumsum(x * y))
  
  idx <- w:n
  
  Sx  <- csx[idx + 1]  - csx[idx + 1 - w]
  Sy  <- csy[idx + 1]  - csy[idx + 1 - w]
  Sxx <- csxx[idx + 1] - csxx[idx + 1 - w]
  Syy <- csyy[idx + 1] - csyy[idx + 1 - w]
  Sxy <- csxy[idx + 1] - csxy[idx + 1 - w]
  
  mean_x <- Sx / w
  mean_y <- Sy / w
  
  var_x  <- (Sxx - (Sx^2) / w) / (w - 1)
  var_y  <- (Syy - (Sy^2) / w) / (w - 1)
  cov_xy <- (Sxy - (Sx * Sy) / w) / (w - 1)
  
  beta_win  <- cov_xy / var_x
  alpha_win <- mean_y - beta_win * mean_x
  r_sq_win  <- (cov_xy^2) / (var_x * var_y)
  
  var_e  <- var_y + beta_win^2 * var_x - 2 * beta_win * cov_xy
  te_win <- sqrt(pmax(var_e, 0))
  
  alpha[idx]          <- alpha_win
  beta[idx]           <- beta_win
  r_sq[idx]           <- r_sq_win
  tracking_error[idx] <- te_win
  
  tibble(alpha, beta, r_sq, tracking_error)
}

add_bmk_multi_horizon <- function(df) {
  reg_36  <- compute_rolling_reg_fast(df, 36L)
  reg_60  <- compute_rolling_reg_fast(df, 60L)
  reg_120 <- compute_rolling_reg_fast(df, 120L)
  
  bind_cols(
    df,
    reg_36 %>% rename(
      alpha_36m          = alpha,
      beta_36m           = beta,
      r_sq_36m           = r_sq,
      tracking_error_36m = tracking_error
    ),
    reg_60 %>% transmute(alpha_60m = alpha),
    reg_120 %>% transmute(alpha_120m = alpha)
  )
}

fund_panel_bmk <- fund_panel %>%
  filter(!is.na(Monthly.Return), !is.na(Index_Return)) %>%
  group_by(SecId) %>%
  arrange(Date, .by_group = TRUE) %>%
  group_modify(~ add_bmk_multi_horizon(.x)) %>%
  ungroup()

############################################################
# 4) Forward 12-month benchmark-relative alpha (baseline + extension)
############################################################

# 4A) Baseline forward 12m alpha (needs 12 real months ahead)
fund_panel_with_fwd_base <- fund_panel_bmk %>%
  group_by(SecId) %>%
  arrange(Date, .by_group = TRUE) %>%
  mutate(
    one_plus_alpha_month = (1 + Monthly.Return) / (1 + Index_Return),
    fwd_12m_alpha_base = slide_dbl(
      one_plus_alpha_month,
      ~ if (length(.x) < 12) NA_real_ else prod(.x[1:12], na.rm = TRUE) - 1,
      .before = 0, .after = 11, .complete = TRUE
    )
  ) %>%
  ungroup() %>%
  select(-one_plus_alpha_month)

# 4B) Extension forward 12m alpha (adds 12 synthetic months at end)
add_fwd_alpha_with_extension <- function(df) {
  df <- df %>% arrange(Date)
  
  one_plus_alpha_real <- (1 + df$Monthly.Return) / (1 + df$Index_Return)
  alpha_real          <- one_plus_alpha_real - 1
  
  avg_alpha <- mean(alpha_real, na.rm = TRUE)
  if (is.nan(avg_alpha)) avg_alpha <- 0
  
  if (nrow(df) == 0) {
    df$fwd_12m_alpha_ext <- NA_real_
    return(df)
  }
  
  last_real_date <- max(df$Date)
  
  ext_rows <- map_dfr(1:12, function(h) {
    row <- df[nrow(df), ]
    row$Date                 <- last_real_date %m+% months(h)
    row$Monthly.Return       <- NA_real_
    row$Index_Return         <- NA_real_
    row$one_plus_alpha_month <- 1 + avg_alpha
    row
  })
  
  df$one_plus_alpha_month <- one_plus_alpha_real
  
  df_ext <- bind_rows(df, ext_rows) %>%
    arrange(Date) %>%
    mutate(
      fwd_12m_alpha_ext = slide_dbl(
        one_plus_alpha_month,
        ~ if (length(.x) < 12) NA_real_ else prod(.x[1:12], na.rm = TRUE) - 1,
        .before = 0, .after = 11, .complete = TRUE
      )
    )
  
  df_ext %>%
    filter(Date <= last_real_date) %>%
    select(-one_plus_alpha_month)
}

fund_panel_with_fwd_ext <- fund_panel_bmk %>%
  group_by(SecId) %>%
  group_modify(~ add_fwd_alpha_with_extension(.x)) %>%
  ungroup()

############################################################
# 5) Load factor sheets + standardize columns
############################################################

# --- FF3-style sheets (US / Intl / Global): Date, Mkt-RF, SMB, HML, RF (percent -> decimal)
ff_us <- ff_read_sheet(ff_xlsx_path, "fama_french_factors") %>%
  mutate(
    Mkt.RF = as.numeric(Mkt.RF) / 100,
    SMB    = as.numeric(SMB) / 100,
    HML    = as.numeric(HML) / 100,
    RF     = as.numeric(RF) / 100
  ) %>%
  select(Date, Mkt.RF, SMB, HML, RF)

ff_intl <- ff_read_sheet(ff_xlsx_path, "fama_french_intl_factors") %>%
  mutate(
    Mkt.RF = as.numeric(Mkt.RF) / 100,
    SMB    = as.numeric(SMB) / 100,
    HML    = as.numeric(HML) / 100,
    RF     = as.numeric(RF) / 100
  ) %>%
  select(Date, Mkt.RF, SMB, HML, RF)

ff_global <- ff_read_sheet(ff_xlsx_path, "fama_french_global_factors") %>%
  mutate(
    Mkt.RF = as.numeric(Mkt.RF) / 100,
    SMB    = as.numeric(SMB) / 100,
    HML    = as.numeric(HML) / 100,
    RF     = as.numeric(RF) / 100
  ) %>%
  select(Date, Mkt.RF, SMB, HML, RF)

# --- EM FF5 sheet: Date, Mkt-RF, SMB, HML, RMW, CMA, RF (percent -> decimal), -99.99 sentinel => NA
ff_em <- ff_read_sheet(ff_xlsx_path, "fama_french_em_factors") %>%
  mutate(across(where(is.numeric), ~ ifelse(.x == -99.99, NA_real_, .x))) %>%
  mutate(
    Mkt.RF = as.numeric(Mkt.RF) / 100,
    SMB    = as.numeric(SMB) / 100,
    HML    = as.numeric(HML) / 100,
    RMW    = as.numeric(RMW) / 100,
    CMA    = as.numeric(CMA) / 100,
    RF     = as.numeric(RF) / 100
  ) %>%
  select(Date, Mkt.RF, SMB, HML, RMW, CMA, RF)

# --- Market-based stock factors: Date, Market, Foreign Dev, Foreign EM, Value Growth (already in % units? looks like percent not decimal)
# Your sample: 0.2451, 2.34, 3.65 ... treat as PERCENT and /100 to decimal.
mb_stock <- ff_read_sheet(ff_xlsx_path, "market_based_stock_factors") %>%
  rename(
    MB_Market      = Market,
    MB_ForeignDev  = Foreign.Dev,
    MB_ForeignEM   = Foreign.EM,
    MB_ValueGrowth = Value.Growth
  ) %>%
  mutate(
    MB_Market      = as.numeric(MB_Market) / 100,
    MB_ForeignDev  = as.numeric(MB_ForeignDev) / 100,
    MB_ForeignEM   = as.numeric(MB_ForeignEM) / 100,
    MB_ValueGrowth = as.numeric(MB_ValueGrowth) / 100,
    RF             = 0
  ) %>%
  select(Date, MB_Market, MB_ForeignDev, MB_ForeignEM, MB_ValueGrowth, RF)

# --- Bond factors: Date, US Intermediate Term, US HY (these look already decimal returns)
bond_factors <- ff_read_sheet(ff_xlsx_path, "bond_factors") %>%
  rename(
    BF_Interm = US.Intermediate.Term,
    BF_HY     = US.HY
  ) %>%
  mutate(
    BF_Interm = as.numeric(BF_Interm),
    BF_HY     = as.numeric(BF_HY),
    RF        = 0
  ) %>%
  select(Date, BF_Interm, BF_HY, RF)

############################################################
# 6) Generic rolling factor alpha (k-factor) — works for FF3/FF5/MB/Bond
############################################################

rolling_factor_alpha_fast <- function(df,
                                      window = 36L,
                                      factor_cols,
                                      rf_col = "RF",
                                      y_col  = "Monthly.Return") {
  df <- df %>% arrange(Date)
  
  y <- df[[y_col]] - df[[rf_col]]
  X <- as.matrix(df[, factor_cols, drop = FALSE])
  
  n <- length(y)
  w <- window
  k <- length(factor_cols)
  
  out_alpha <- out_r2 <- rep(NA_real_, n)
  if (n < w) return(tibble(f_alpha = out_alpha, f_r2 = out_r2))
  
  valid <- is.finite(y) & apply(is.finite(X), 1, all)
  
  y0 <- ifelse(valid, y, 0)
  X0 <- X
  X0[!valid, ] <- 0
  
  cN  <- c(0, cumsum(as.integer(valid)))
  cY  <- c(0, cumsum(y0))
  cY2 <- c(0, cumsum(y0 * y0))
  
  cX  <- lapply(seq_len(k), function(j) c(0, cumsum(X0[, j])))
  cX2 <- lapply(seq_len(k), function(j) c(0, cumsum(X0[, j] * X0[, j])))
  cXY <- lapply(seq_len(k), function(j) c(0, cumsum(X0[, j] * y0)))
  
  cXX <- vector("list", k)
  for (i in seq_len(k)) {
    cXX[[i]] <- vector("list", k)
    for (j in i:k) {
      cXX[[i]][[j]] <- c(0, cumsum(X0[, i] * X0[, j]))
    }
  }
  
  idx <- w:n
  win_sum <- function(cs) cs[idx + 1] - cs[idx + 1 - w]
  
  Nw  <- win_sum(cN)
  Sy  <- win_sum(cY)
  Sy2 <- win_sum(cY2)
  
  Sx   <- lapply(cX,  win_sum)
  Sx2  <- lapply(cX2, win_sum)
  Sxy  <- lapply(cXY, win_sum)
  
  full_window <- (Nw == w)
  
  alpha_win <- r2_win <- rep(NA_real_, length(idx))
  
  for (t in seq_along(idx)) {
    if (!full_window[t]) next
    
    XTX <- matrix(0, nrow = k + 1, ncol = k + 1)
    XTy <- rep(0, k + 1)
    
    XTX[1, 1] <- w
    XTy[1]    <- Sy[t]
    
    for (j in seq_len(k)) {
      XTX[1, j + 1] <- Sx[[j]][t]
      XTX[j + 1, 1] <- Sx[[j]][t]
      XTy[j + 1]    <- Sxy[[j]][t]
    }
    
    for (i in seq_len(k)) {
      XTX[i + 1, i + 1] <- Sx2[[i]][t]
      if (i < k) {
        for (j in (i + 1):k) {
          Sxixj <- win_sum(cXX[[i]][[j]])[t]
          XTX[i + 1, j + 1] <- Sxixj
          XTX[j + 1, i + 1] <- Sxixj
        }
      }
    }
    
    b <- tryCatch(solve(XTX, XTy), error = function(e) rep(NA_real_, k + 1))
    if (anyNA(b)) next
    
    SSE <- Sy2[t] - sum(b * XTy)
    SST <- Sy2[t] - (Sy[t]^2) / w
    if (!is.finite(SSE) || !is.finite(SST) || SST <= 0) next
    
    alpha_win[t] <- b[1]
    r2_win[t]    <- 1 - (SSE / SST)
  }
  
  out_alpha[idx] <- alpha_win
  out_r2[idx]    <- r2_win
  
  tibble(f_alpha = out_alpha, f_r2 = out_r2)
}

add_factor_multi_horizon <- function(df, factor_cols, prefix) {
  f36  <- rolling_factor_alpha_fast(df, 36L,  factor_cols = factor_cols)
  f60  <- rolling_factor_alpha_fast(df, 60L,  factor_cols = factor_cols)
  f120 <- rolling_factor_alpha_fast(df, 120L, factor_cols = factor_cols)
  
  bind_cols(
    df,
    f36  %>% rename(!!paste0(prefix, "_alpha_36m") := f_alpha,
                    !!paste0(prefix, "_r2_36m")    := f_r2),
    f60  %>% transmute(!!paste0(prefix, "_alpha_60m")  := f_alpha),
    f120 %>% transmute(!!paste0(prefix, "_alpha_120m") := f_alpha)
  )
}

############################################################
# 7) Build factor predictors:
#    A) FF-by-category (bond/em/intl/global/us)
#    B) Market-based (bond vs mb_stock)
############################################################

# --- A) FF-by-category selection (priority: bond > emerging > foreign > global > us) ---
fund_panel_ff <- fund_panel_bmk %>%
  mutate(
    cat_lc = str_to_lower(Morningstar.Category),
    ff_set = case_when(
      str_detect(cat_lc, "bond")     ~ "bond",
      str_detect(cat_lc, "emerging") ~ "em",
      str_detect(cat_lc, "foreign")  ~ "intl",
      str_detect(cat_lc, "global")   ~ "global",
      TRUE                           ~ "us"
    )
  ) %>%
  select(-cat_lc)

ff_us_joined     <- fund_panel_ff %>% filter(ff_set == "us")     %>% left_join(ff_us,     by = "Date")
ff_intl_joined   <- fund_panel_ff %>% filter(ff_set == "intl")   %>% left_join(ff_intl,   by = "Date")
ff_global_joined <- fund_panel_ff %>% filter(ff_set == "global") %>% left_join(ff_global, by = "Date")
ff_em_joined     <- fund_panel_ff %>% filter(ff_set == "em")     %>% left_join(ff_em,     by = "Date")
ff_bond_joined   <- fund_panel_ff %>% filter(ff_set == "bond")   %>% left_join(bond_factors, by = "Date")

compute_ff_block <- function(df, factor_cols) {
  df %>%
    group_by(SecId) %>%
    arrange(Date, .by_group = TRUE) %>%
    group_modify(~ add_factor_multi_horizon(.x, factor_cols = factor_cols, prefix = "ff")) %>%
    ungroup()
}

ff_us_out     <- compute_ff_block(ff_us_joined,     c("Mkt.RF","SMB","HML"))
ff_intl_out   <- compute_ff_block(ff_intl_joined,   c("Mkt.RF","SMB","HML"))
ff_global_out <- compute_ff_block(ff_global_joined, c("Mkt.RF","SMB","HML"))
ff_em_out     <- compute_ff_block(ff_em_joined,     c("Mkt.RF","SMB","HML","RMW","CMA"))
ff_bond_out   <- compute_ff_block(ff_bond_joined,   c("BF_Interm","BF_HY"))

fund_panel_with_ff <- bind_rows(ff_us_out, ff_intl_out, ff_global_out, ff_em_out, ff_bond_out) %>%
  select(SecId, Date,
         ff_alpha_36m, ff_r2_36m, ff_alpha_60m, ff_alpha_120m)

# --- B) Market-based selection (bond vs mb_stock) ---
fund_panel_mb <- fund_panel_bmk %>%
  mutate(
    cat_lc = str_to_lower(Morningstar.Category),
    mb_set = if_else(str_detect(cat_lc, "bond"), "bond", "stock")
  ) %>%
  select(-cat_lc)

mb_stock_joined <- fund_panel_mb %>% filter(mb_set == "stock") %>% left_join(mb_stock, by = "Date")
mb_bond_joined  <- fund_panel_mb %>% filter(mb_set == "bond")  %>% left_join(bond_factors, by = "Date")

mb_stock_out <- mb_stock_joined %>%
  group_by(SecId) %>%
  arrange(Date, .by_group = TRUE) %>%
  group_modify(~ add_factor_multi_horizon(.x,
                                          factor_cols = c("MB_Market","MB_ForeignDev","MB_ForeignEM","MB_ValueGrowth"),
                                          prefix = "mb")) %>%
  ungroup()

mb_bond_out <- mb_bond_joined %>%
  group_by(SecId) %>%
  arrange(Date, .by_group = TRUE) %>%
  group_modify(~ add_factor_multi_horizon(.x,
                                          factor_cols = c("BF_Interm","BF_HY"),
                                          prefix = "mb")) %>%
  ungroup()

fund_panel_with_mb <- bind_rows(mb_stock_out, mb_bond_out) %>%
  select(SecId, Date,
         mb_alpha_36m, mb_r2_36m, mb_alpha_60m, mb_alpha_120m)

############################################################
# 8) Attach factor predictors onto baseline/ext panels
############################################################

fund_panel_with_fwd_base <- fund_panel_with_fwd_base %>%
  left_join(fund_panel_with_ff, by = c("SecId","Date")) %>%
  left_join(fund_panel_with_mb, by = c("SecId","Date"))

fund_panel_with_fwd_ext <- fund_panel_with_fwd_ext %>%
  left_join(fund_panel_with_ff, by = c("SecId","Date")) %>%
  left_join(fund_panel_with_mb, by = c("SecId","Date"))

############################################################
# 9) Category filters (your inclusion/exclusion approach)
############################################################

included_patterns <- c(
  "Large Blend","Large Growth","Large Value",
  "Mid-Cap Blend","Mid-Cap Growth","Mid-Cap Value",
  "Small Blend","Small Growth","Small Value",
  "Foreign Large Blend","Foreign Large Growth","Foreign Large Value",
  "Foreign Small/Mid Blend","Foreign Small/Mid Growth","Foreign Small/Mid Value",
  "Global Large-Stock Blend","Global Large-Stock Growth","Global Large-Stock Value",
  "Global Small/Mid Stock",
  "Intermediate Core Bond","Core Bond","Global Bond","Emerging Markets Bond",
  "High Yield Bond","Bank Loan"
)
include_regex <- str_c("(", str_c(included_patterns, collapse = "|"), ")")

excluded_patterns <- c(
  "Inverse","Leverage","Leveraged","Target","Miscellaneous",
  "Muni",
  "Short Government","Intermediate Government","Long Government",
  "Mortgage","Inflation-Protected","Ultra Short","Global Bond-USD Hedged",
  "Multistrategy","Allocation",
  "Equity Energy","Equity Financial","Equity Health","Equity Technology",
  "Equity Utilities","Equity Industrials","Equity Precious Metals","Equity Real Estate"
)
exclude_regex <- str_c("\\b(", str_c(excluded_patterns, collapse = "|"), ")\\b")

analysis_df_base <- fund_panel_with_fwd_base %>%
  filter(
    str_detect(Morningstar.Category, regex(include_regex, ignore_case = TRUE)),
    !str_detect(Morningstar.Category, regex(exclude_regex, ignore_case = TRUE))
  )

analysis_df_ext <- fund_panel_with_fwd_ext %>%
  filter(
    str_detect(Morningstar.Category, regex(include_regex, ignore_case = TRUE)),
    !str_detect(Morningstar.Category, regex(exclude_regex, ignore_case = TRUE))
  )

############################################################
# 10) Double-sort grid builder (works for ANY predictor alpha col)
############################################################

build_double_sort_grid <- function(df, alpha_col,
                                   r2_col,
                                   fwd_alpha_col) {
  
  df_q <- df %>%
    filter(
      !is.na(.data[[alpha_col]]),
      !is.na(.data[[r2_col]]),
      !is.na(.data[[fwd_alpha_col]])
    ) %>%
    group_by(Morningstar.Category) %>%
    mutate(
      alpha_q = ntile(.data[[alpha_col]], 5L),
      r2_q    = ntile(.data[[r2_col]],   5L)
    ) %>%
    ungroup()
  
  cell_stats <- df_q %>%
    group_by(r2_q, alpha_q) %>%
    summarise(
      n_obs          = n(),
      mean_fwd_alpha = mean(.data[[fwd_alpha_col]], na.rm = TRUE),
      .groups        = "drop"
    )
  
  core <- cell_stats %>%
    select(r2_q, alpha_q, mean_fwd_alpha) %>%
    pivot_wider(
      id_cols      = r2_q,
      names_from   = alpha_q,
      values_from  = mean_fwd_alpha,
      names_prefix = "AlphaQ"
    ) %>%
    arrange(r2_q)
  
  row_avgs <- df_q %>%
    group_by(r2_q) %>%
    summarise(RowAvg = mean(.data[[fwd_alpha_col]], na.rm = TRUE), .groups = "drop")
  
  with_rows <- core %>%
    left_join(row_avgs, by = "r2_q") %>%
    mutate(r2_label = paste0("R2_Q", r2_q)) %>%
    select(r2_label, starts_with("AlphaQ"), RowAvg)
  
  col_avgs <- df_q %>%
    group_by(alpha_q) %>%
    summarise(ColAvg = mean(.data[[fwd_alpha_col]], na.rm = TRUE), .groups = "drop")
  
  bottom_row <- col_avgs %>%
    pivot_wider(names_from = alpha_q, values_from = ColAvg, names_prefix = "AlphaQ") %>%
    mutate(
      r2_label = "All R2",
      RowAvg   = mean(c_across(starts_with("AlphaQ")), na.rm = TRUE)
    ) %>%
    select(r2_label, starts_with("AlphaQ"), RowAvg)
  
  bind_rows(with_rows, bottom_row) %>%
    mutate(r2_label = factor(r2_label, levels = c(paste0("R2_Q", 1:5), "All R2"))) %>%
    arrange(r2_label)
}

############################################################
# 11) Build grids
############################################################

# --- Benchmark predictor (alpha_* vs r_sq_36m), outcome = fwd benchmark-relative alpha ---
grid_bmk_3y_base  <- build_double_sort_grid(analysis_df_base, "alpha_36m",  r2_col="r_sq_36m", fwd_alpha_col="fwd_12m_alpha_base")
grid_bmk_5y_base  <- build_double_sort_grid(analysis_df_base, "alpha_60m",  r2_col="r_sq_36m", fwd_alpha_col="fwd_12m_alpha_base")
grid_bmk_10y_base <- build_double_sort_grid(analysis_df_base, "alpha_120m", r2_col="r_sq_36m", fwd_alpha_col="fwd_12m_alpha_base")

grid_bmk_3y_ext   <- build_double_sort_grid(analysis_df_ext,  "alpha_36m",  r2_col="r_sq_36m", fwd_alpha_col="fwd_12m_alpha_ext")
grid_bmk_5y_ext   <- build_double_sort_grid(analysis_df_ext,  "alpha_60m",  r2_col="r_sq_36m", fwd_alpha_col="fwd_12m_alpha_ext")
grid_bmk_10y_ext  <- build_double_sort_grid(analysis_df_ext,  "alpha_120m", r2_col="r_sq_36m", fwd_alpha_col="fwd_12m_alpha_ext")

# --- FF-by-category predictor (ff_alpha_* vs ff_r2_36m), outcome = fwd benchmark-relative alpha ---
grid_ff_3y_base   <- build_double_sort_grid(analysis_df_base, "ff_alpha_36m",  r2_col="ff_r2_36m", fwd_alpha_col="fwd_12m_alpha_base")
grid_ff_5y_base   <- build_double_sort_grid(analysis_df_base, "ff_alpha_60m",  r2_col="ff_r2_36m", fwd_alpha_col="fwd_12m_alpha_base")
grid_ff_10y_base  <- build_double_sort_grid(analysis_df_base, "ff_alpha_120m", r2_col="ff_r2_36m", fwd_alpha_col="fwd_12m_alpha_base")

grid_ff_3y_ext    <- build_double_sort_grid(analysis_df_ext,  "ff_alpha_36m",  r2_col="ff_r2_36m", fwd_alpha_col="fwd_12m_alpha_ext")
grid_ff_5y_ext    <- build_double_sort_grid(analysis_df_ext,  "ff_alpha_60m",  r2_col="ff_r2_36m", fwd_alpha_col="fwd_12m_alpha_ext")
grid_ff_10y_ext   <- build_double_sort_grid(analysis_df_ext,  "ff_alpha_120m", r2_col="ff_r2_36m", fwd_alpha_col="fwd_12m_alpha_ext")

# --- Market-based predictor (mb_alpha_* vs mb_r2_36m), outcome = fwd benchmark-relative alpha ---
grid_mb_3y_base   <- build_double_sort_grid(analysis_df_base, "mb_alpha_36m",  r2_col="mb_r2_36m", fwd_alpha_col="fwd_12m_alpha_base")
grid_mb_5y_base   <- build_double_sort_grid(analysis_df_base, "mb_alpha_60m",  r2_col="mb_r2_36m", fwd_alpha_col="fwd_12m_alpha_base")
grid_mb_10y_base  <- build_double_sort_grid(analysis_df_base, "mb_alpha_120m", r2_col="mb_r2_36m", fwd_alpha_col="fwd_12m_alpha_base")

grid_mb_3y_ext    <- build_double_sort_grid(analysis_df_ext,  "mb_alpha_36m",  r2_col="mb_r2_36m", fwd_alpha_col="fwd_12m_alpha_ext")
grid_mb_5y_ext    <- build_double_sort_grid(analysis_df_ext,  "mb_alpha_60m",  r2_col="mb_r2_36m", fwd_alpha_col="fwd_12m_alpha_ext")
grid_mb_10y_ext   <- build_double_sort_grid(analysis_df_ext,  "mb_alpha_120m", r2_col="mb_r2_36m", fwd_alpha_col="fwd_12m_alpha_ext")

############################################################
# 12) Manager scoring (trailing-only, latest observation per manager)
############################################################

scoring_df <- fund_panel_bmk %>%
  left_join(fund_panel_with_ff, by = c("SecId","Date")) %>%
  left_join(fund_panel_with_mb, by = c("SecId","Date")) %>%
  filter(
    str_detect(Morningstar.Category, regex(include_regex, ignore_case = TRUE)),
    !str_detect(Morningstar.Category, regex(exclude_regex, ignore_case = TRUE))
  ) %>%
  filter(
    !is.na(alpha_36m), !is.na(r_sq_36m),
    !is.na(ff_alpha_36m), !is.na(ff_r2_36m),
    !is.na(mb_alpha_36m), !is.na(mb_r2_36m)
  )

scored_panel <- scoring_df %>%
  group_by(Morningstar.Category, Date) %>%
  mutate(
    # Benchmark-based
    r2_pct_inv_bmk = 1 - percentile_rank(r_sq_36m),
    alpha_pct_bmk  = percentile_rank(alpha_36m),
    score_bmk      = (r2_pct_inv_bmk + alpha_pct_bmk) / 2,
    
    # FF-by-category
    r2_pct_inv_ff  = 1 - percentile_rank(ff_r2_36m),
    alpha_pct_ff   = percentile_rank(ff_alpha_36m),
    score_ff       = (r2_pct_inv_ff + alpha_pct_ff) / 2,
    
    # Market-based
    r2_pct_inv_mb  = 1 - percentile_rank(mb_r2_36m),
    alpha_pct_mb   = percentile_rank(mb_alpha_36m),
    score_mb       = (r2_pct_inv_mb + alpha_pct_mb) / 2,
    
    # Optional combo
    score_combo    = (score_bmk + score_ff + score_mb) / 3
  ) %>%
  ungroup()

latest_scores <- scored_panel %>%
  group_by(SecId) %>%
  filter(Date == max(Date, na.rm = TRUE)) %>%
  ungroup()

latest_scores_ranked <- latest_scores %>%
  group_by(Morningstar.Category) %>%
  mutate(
    rank_bmk   = min_rank(desc(score_bmk)),
    rank_ff    = min_rank(desc(score_ff)),
    rank_mb    = min_rank(desc(score_mb)),
    rank_combo = min_rank(desc(score_combo)),
    pctile_combo = rank_combo / max(rank_combo)
  ) %>%
  ungroup()

############################################################
# 13) Category summary stats (baseline vs extension), incl. FF + MB predictors
############################################################

summarise_by_category <- function(df,
                                  fwd_col,
                                  win_p = 0.01,
                                  min_pairs = 25L) {
  df %>%
    group_by(Morningstar.Category) %>%
    summarise(
      n_obs = n(),
      
      # Outcome
      fwd_mean   = mean(.data[[fwd_col]], na.rm = TRUE),
      fwd_median = median(.data[[fwd_col]], na.rm = TRUE),
      fwd_sd     = sd(.data[[fwd_col]], na.rm = TRUE),
      fwd_wmean  = mean(winsorize(.data[[fwd_col]], p = win_p), na.rm = TRUE),
      
      # Benchmark predictor alphas (monthly)
      a36_mean   = mean(alpha_36m, na.rm = TRUE),
      a60_mean   = mean(alpha_60m, na.rm = TRUE),
      a120_mean  = mean(alpha_120m, na.rm = TRUE),
      
      # FF-by-category predictor alphas (monthly)
      ff36_mean  = mean(ff_alpha_36m, na.rm = TRUE),
      ff60_mean  = mean(ff_alpha_60m, na.rm = TRUE),
      ff120_mean = mean(ff_alpha_120m, na.rm = TRUE),
      
      # Market-based predictor alphas (monthly)
      mb36_mean  = mean(mb_alpha_36m, na.rm = TRUE),
      mb60_mean  = mean(mb_alpha_60m, na.rm = TRUE),
      mb120_mean = mean(mb_alpha_120m, na.rm = TRUE),
      
      # Correlations to outcome
      corr_bmk36  = safe_cor(alpha_36m,       .data[[fwd_col]], min_pairs),
      corr_ff36   = safe_cor(ff_alpha_36m,    .data[[fwd_col]], min_pairs),
      corr_mb36   = safe_cor(mb_alpha_36m,    .data[[fwd_col]], min_pairs),
      
      # Correlations to outcome
      corr_bmk60  = safe_cor(alpha_60m,       .data[[fwd_col]], min_pairs),
      corr_ff60   = safe_cor(ff_alpha_60m,    .data[[fwd_col]], min_pairs),
      corr_mb60   = safe_cor(mb_alpha_60m,    .data[[fwd_col]], min_pairs),
      
      # Correlations to outcome
      corr_bmk120  = safe_cor(alpha_120m,       .data[[fwd_col]], min_pairs),
      corr_ff120   = safe_cor(ff_alpha_120m,    .data[[fwd_col]], min_pairs),
      corr_mb120   = safe_cor(mb_alpha_120m,    .data[[fwd_col]], min_pairs),
      
      
      n_pairs_bmk36 = sum(is.finite(alpha_36m)    & is.finite(.data[[fwd_col]])),
      n_pairs_ff36  = sum(is.finite(ff_alpha_36m) & is.finite(.data[[fwd_col]])),
      n_pairs_mb36  = sum(is.finite(mb_alpha_36m) & is.finite(.data[[fwd_col]])),
      
      n_pairs_bmk60 = sum(is.finite(alpha_60m)    & is.finite(.data[[fwd_col]])),
      n_pairs_ff60  = sum(is.finite(ff_alpha_60m) & is.finite(.data[[fwd_col]])),
      n_pairs_mb60  = sum(is.finite(mb_alpha_60m) & is.finite(.data[[fwd_col]])),
     
      n_pairs_bmk120 = sum(is.finite(alpha_120m)    & is.finite(.data[[fwd_col]])),
      n_pairs_ff120  = sum(is.finite(ff_alpha_120m) & is.finite(.data[[fwd_col]])),
      n_pairs_mb120  = sum(is.finite(mb_alpha_120m) & is.finite(.data[[fwd_col]])),
      
      .groups = "drop"
    ) %>%
    arrange(desc(n_obs))
}

category_summary_base <- analysis_df_base %>%
  filter(!is.na(fwd_12m_alpha_base)) %>%
  summarise_by_category(fwd_col = "fwd_12m_alpha_base", win_p = 0.01, min_pairs = 25L)

category_summary_ext <- analysis_df_ext %>%
  filter(!is.na(fwd_12m_alpha_ext)) %>%
  summarise_by_category(fwd_col = "fwd_12m_alpha_ext", win_p = 0.01, min_pairs = 25L)

############################################################
# 14) Example: Hartford average percentile (combo ranks)
############################################################

hartford_avg <- latest_scores_ranked %>%
  filter(grepl("Hartford", Name)) %>%
  ungroup() %>%
  summarise(mean_pctile_combo = mean(pctile_combo, na.rm = TRUE))

############################################################
# DONE: objects you now have
# - fund_panel_with_fwd_base, fund_panel_with_fwd_ext
# - grids: grid_bmk_* , grid_ff_* , grid_mb_*
# - latest manager ranks: latest_scores_ranked
# - category summaries: category_summary_base, category_summary_ext
# - hartford_avg
############################################################
library(dplyr)
library(stringr)

analysis_df_base <- fund_panel_with_fwd_base %>%
  filter(
    str_detect(Morningstar.Category, regex(include_regex, ignore_case = TRUE)),
    !str_detect(Morningstar.Category, regex(exclude_regex, ignore_case = TRUE))
  )

library(tidyr)
library(purrr)
library(tibble)

alpha_at_horizon <- function(alpha_col_36m, alpha_suf) sub("36m", alpha_suf, alpha_col_36m)

models <- tibble(
  model_id  = c("bmk", "ff", "mb"),
  label     = c("Benchmark", "FF", "MarketBased"),
  alpha_36m = c("alpha_36m",     "ff_alpha_36m",  "mb_alpha_36m"),
  r2_36m    = c("r_sq_36m",      "ff_r2_36m",     "mb_r2_36m")
)

horizons <- tibble(
  horizon_id = c("3y", "5y", "10y"),
  alpha_suf  = c("36m", "60m", "120m")
)

combos <- tidyr::crossing(models, horizons) %>%
  mutate(
    alpha_col   = map2_chr(alpha_36m, alpha_suf, alpha_at_horizon),
    r2_col      = r2_36m,                      # only 36m R² exists (by design)
    fwd_col     = "fwd_12m_alpha_base",
    model_label = paste(label, "|", toupper(horizon_id))
  )

# Keep only combos where required columns exist
cols_present <- names(analysis_df_base)
combos_ok <- combos %>%
  filter(alpha_col %in% cols_present,
         r2_col    %in% cols_present,
         fwd_col   %in% cols_present)

if (nrow(combos_ok) == 0) stop("No valid combos found — check column names and analysis_df_base.")

eff_all <- combos_ok %>%
  mutate(
    eff = pmap(
      list(alpha_col, r2_col, fwd_col, model_label),
      ~ compute_effectiveness_ts_safe(
        analysis_df_base,
        alpha_col   = ..1,
        r2_col      = ..2,
        fwd_col     = ..3,
        model_label = ..4,
        min_pairs   = 25L
      )
    )
  ) %>%
  select(model_id, label, horizon_id, alpha_col, r2_col, model_label, eff) %>%
  tidyr::unnest(eff, names_sep = "__") %>%
  rename(
    Date         = eff__Date,
    n_categories = eff__n_categories,
    corr_alpha   = eff__corr_alpha,
    corr_r2inv   = eff__corr_r2inv,
    corr_combo   = eff__corr_combo
  )

eff_all %>% count(label, horizon_id)

library(dplyr)
library(tidyr)
library(ggplot2)

# --- reshape once ---
eff_long <- eff_all %>%
  mutate(
    horizon_id = factor(horizon_id, levels = c("3y","5y","10y")),
    label      = factor(label, levels = c("Benchmark","FF","MarketBased"))
  ) %>%
  select(Date, label, horizon_id, corr_alpha, corr_r2inv, corr_combo) %>%
  pivot_longer(
    cols = c(corr_alpha, corr_r2inv, corr_combo),
    names_to = "metric",
    values_to = "value"
  ) %>%
  mutate(
    metric = recode(metric,
                    corr_alpha = "Alpha signal",
                    corr_r2inv = "R² signal (inverted)",
                    corr_combo = "Combo"
    )
  )

# =========================================================
# PAGE 1: Horizon (color) — facet by model and metric
# =========================================================
p_horizon <- ggplot(eff_long, aes(Date, value, color = horizon_id)) +
  geom_hline(yintercept = 0, linewidth = 0.4, alpha = 0.5) +
  geom_line(linewidth = 0.9, alpha = 0.9) +
  facet_grid(label ~ metric, scales = "free_y") +
  labs(
    title = "Signal effectiveness over time",
    subtitle = "Color = trailing horizon (3y/5y/10y). Facets: model × metric.",
    x = NULL, y = "Cross-sectional correlation",
    color = "Horizon"
  ) +
  theme_minimal(base_size = 12)

print(p_horizon)

# =========================================================
# PAGE 2: Metric (color) — facet by model and horizon
# =========================================================
p_metric <- ggplot(eff_long, aes(Date, value, color = metric)) +
  geom_hline(yintercept = 0, linewidth = 0.4, alpha = 0.5) +
  geom_line(linewidth = 0.9, alpha = 0.9) +
  facet_grid(label ~ horizon_id, scales = "free_y") +
  labs(
    title = "Signal effectiveness over time",
    subtitle = "Color = metric. Facets: model × trailing horizon.",
    x = NULL, y = "Cross-sectional correlation",
    color = "Metric"
  ) +
  theme_minimal(base_size = 12)

print(p_metric)



db_path <- "predicting_manager_alpha.sqlite"
con <- dbConnect(SQLite(), db_path)

# (Re)write metadata tables
dbWriteTable(con, "latest_scores_ranked", latest_scores_ranked,      overwrite = TRUE, row.names = FALSE)
dbWriteTable(con, "scoring_df(time_series)", scoring_df, overwrite = TRUE, row.names = FALSE)
dbWriteTable(con, "category_summary_base", category_summary_base, overwrite = TRUE, row.names = FALSE)
dbWriteTable(con, "category_summary_ext", category_summary_ext, overwrite = TRUE, row.names = FALSE)

dbWriteTable(con, "scored_panel(time_series_mgr_results)", scored_panel, overwrite = TRUE, row.names = FALSE)
dbWriteTable(con, "aggregate_factor_effectiveness_time_series(wide)", eff_all, overwrite = TRUE, row.names = FALSE)
dbWriteTable(con, "aggregate_factor_effectiveness_time_series(long)", eff_long, overwrite = TRUE, row.names = FALSE)

dbDisconnect(con)








