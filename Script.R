# ============================================================
# CONFIGURATIONAL FIT INDEX (CFI)

# ============================================================



# ============================================================
# 0. PACKAGES
# ============================================================

required_packages <- c(
  "QCA",
  "dplyr",
  "ggplot2",
  "tidyr",
  "fmsb",
  "readr"
)

for (p in required_packages) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p)
  }
  library(p, character.only = TRUE)
}

# ============================================================
# 1. GLOBAL SETTINGS
# ============================================================

set.seed(20261007)

# Number of bootstrap replications
BOOTSTRAP_R <- 2000

# Baseline calibration anchors
BASE_ANCHORS <- c(1.5, 3.0, 4.5)

# Baseline weak-conjunction parameter
BASE_Q <- 0.30

# Expanded quantile sensitivity
QUANTILES <- c(0.20, 0.25, 0.30, 0.35, 0.40, 0.45)

# Calibration sensitivity
ANCHOR_SETS <- list(
  A1 = c(1.5, 3.0, 4.5),   # baseline
  A2 = c(2.0, 3.0, 4.0),   # conservative
  A3 = c(1.5, 3.5, 4.5)    # stricter satisfaction threshold
)


# ============================================================
# 2. FILE PATHS AND DATA IMPORT
# ============================================================

library(readr)

data <- read_csv(
  "Clean_KSRTC.csv",
  show_col_types = FALSE
)

# Define output folder
out_path <- "Output"

# Create folder if it does not exist
if (!dir.exists(out_path)) {
  dir.create(out_path, recursive = TRUE)
}

cat("Dataset successfully imported.\n")
cat("Respondents:", nrow(data), "\n")
cat("Variables:", ncol(data), "\n")
cat("Output folder:", normalizePath(out_path), "\n")

# ============================================================
# 4. ITEM CLASSIFICATION
# ============================================================

# ------------------------------------------------------------
# Accessibility: two-layer structure
# ------------------------------------------------------------

access_necessary <- c(
  "Accessibility_1",
  "Accessibility_2",
  "Accessibility_3",
  "Accessibility_7"
)

access_quality <- c(
  "Accessibility_4",
  "Accessibility_5",
  "Accessibility_6"
)


# ------------------------------------------------------------
# Other constructs
# ------------------------------------------------------------

reliability_items <- paste0("Reliability_", 1:3)

busstop_items <- paste0("Amenities_", 1:7)

comfort_items <- paste0("Comfort_", 1:8)

staff_items <- paste0("Staff_Behaviour_", 1:3)

ticketing_items <- paste0("Ticketing_Option_", 1:4)

safety_items <- paste0("Safety_", 1:5)

env_items <- paste0("Environmental_", 1:3)

transfer_items <- paste0("Transfer_", 1:5)


# ------------------------------------------------------------
# All indicators
# ------------------------------------------------------------

all_items <- c(
  access_necessary,
  access_quality,
  reliability_items,
  busstop_items,
  comfort_items,
  staff_items,
  ticketing_items,
  safety_items,
  env_items,
  transfer_items
)


# ============================================================
# 5. DATA VALIDATION
# ============================================================

missing_cols <- setdiff(all_items, colnames(data))

if (length(missing_cols) > 0) {
  stop(
    paste(
      "The following required columns are missing:",
      paste(missing_cols, collapse = ", ")
    )
  )
}

if (!"Overall" %in% colnames(data)) {
  stop("The Overall satisfaction variable is missing.")
}

cat("\nAll required variables are present.\n")


# ============================================================
# 6. DOMAIN STRUCTURE
# ============================================================

domains <- list(
  SERVICE_QUALITY = c(
    "RELIABILITY",
    "COMFORT",
    "STAFF"
  ),
  
  ACCESS_INFRA = c(
    "ACCESSIBILITY",
    "BUS_STOP"
  ),
  
  SAFETY_ENV = c(
    "SAFETY",
    "ENVIRONMENTAL"
  ),
  
  SYSTEM_EASE = c(
    "TICKETING",
    "TRANSFERS"
  )
)


# ============================================================
# 7. FUZZY CALIBRATION FUNCTION
# ============================================================

calibrate_items <- function(
    raw_data,
    anchors = BASE_ANCHORS
) {
  
  fuzzy <- as.data.frame(
    lapply(
      raw_data[, all_items, drop = FALSE],
      function(x) {
        QCA::calibrate(
          x,
          thresholds = anchors
        )
      }
    )
  )
  
  return(fuzzy)
}


# ============================================================
# 8. BASELINE FUZZY CALIBRATION
# ============================================================

fuzzy_items <- calibrate_items(
  data,
  anchors = BASE_ANCHORS
)


# ============================================================
# 9. CONSTRUCT-LEVEL AGGREGATION
# ============================================================
#
# Theory-driven aggregation:
#
# Accessibility:
#   necessary component = minimum
#   quality component   = arithmetic mean
#   combined using      = minimum
#
# Reliability:
#   minimum
#
# Bus stop:
#   lower quantile
#
# Comfort:
#   arithmetic mean
#
# Staff:
#   minimum
#
# Ticketing:
#   arithmetic mean
#
# Safety:
#   minimum
#
# Environment:
#   arithmetic mean
#
# Transfers:
#   lower quantile
#
# Equal weighting is retained for mean-based constructs as
# the baseline specification. Weight sensitivity is examined
# separately rather than changing the theoretical CFI.
# ============================================================

aggregate_constructs <- function(
    fuzzy_data,
    q = BASE_Q,
    weights = NULL
) {
  
  # ----------------------------------------------------------
  # Accessibility
  # ----------------------------------------------------------
  
  access_necessary_score <- apply(
    fuzzy_data[, access_necessary, drop = FALSE],
    1,
    min
  )
  
  if (is.null(weights) ||
      is.null(weights$ACCESS_QUALITY)) {
    
    access_quality_score <- rowMeans(
      fuzzy_data[, access_quality, drop = FALSE]
    )
    
  } else {
    
    access_quality_score <- as.numeric(
      as.matrix(
        fuzzy_data[, access_quality, drop = FALSE]
      ) %*%
        weights$ACCESS_QUALITY
    )
  }
  
  ACCESSIBILITY <- pmin(
    access_necessary_score,
    access_quality_score
  )
  
  
  # ----------------------------------------------------------
  # Reliability - strict conjunctive
  # ----------------------------------------------------------
  
  RELIABILITY <- apply(
    fuzzy_data[, reliability_items, drop = FALSE],
    1,
    min
  )
  
  
  # ----------------------------------------------------------
  # Bus Stop Infrastructure - weak conjunction
  # ----------------------------------------------------------
  
  BUS_STOP <- apply(
    fuzzy_data[, busstop_items, drop = FALSE],
    1,
    quantile,
    probs = q,
    na.rm = TRUE
  )
  
  
  # ----------------------------------------------------------
  # Comfort - compensatory
  # ----------------------------------------------------------
  
  if (is.null(weights) ||
      is.null(weights$COMFORT)) {
    
    COMFORT <- rowMeans(
      fuzzy_data[, comfort_items, drop = FALSE]
    )
    
  } else {
    
    COMFORT <- as.numeric(
      as.matrix(
        fuzzy_data[, comfort_items, drop = FALSE]
      ) %*%
        weights$COMFORT
    )
  }
  
  
  # ----------------------------------------------------------
  # Staff Behaviour - conjunctive
  # ----------------------------------------------------------
  
  STAFF <- apply(
    fuzzy_data[, staff_items, drop = FALSE],
    1,
    min
  )
  
  
  # ----------------------------------------------------------
  # Ticketing - compensatory
  # ----------------------------------------------------------
  
  if (is.null(weights) ||
      is.null(weights$TICKETING)) {
    
    TICKETING <- rowMeans(
      fuzzy_data[, ticketing_items, drop = FALSE]
    )
    
  } else {
    
    TICKETING <- as.numeric(
      as.matrix(
        fuzzy_data[, ticketing_items, drop = FALSE]
      ) %*%
        weights$TICKETING
    )
  }
  
  
  # ----------------------------------------------------------
  # Safety - strict conjunctive
  # ----------------------------------------------------------
  
  SAFETY <- apply(
    fuzzy_data[, safety_items, drop = FALSE],
    1,
    min
  )
  
  
  # ----------------------------------------------------------
  # Environmental Impact - compensatory
  # ----------------------------------------------------------
  
  if (is.null(weights) ||
      is.null(weights$ENVIRONMENTAL)) {
    
    ENVIRONMENTAL <- rowMeans(
      fuzzy_data[, env_items, drop = FALSE]
    )
    
  } else {
    
    ENVIRONMENTAL <- as.numeric(
      as.matrix(
        fuzzy_data[, env_items, drop = FALSE]
      ) %*%
        weights$ENVIRONMENTAL
    )
  }
  
  
  # ----------------------------------------------------------
  # Transfers - weak conjunction
  # ----------------------------------------------------------
  
  TRANSFERS <- apply(
    fuzzy_data[, transfer_items, drop = FALSE],
    1,
    quantile,
    probs = q,
    na.rm = TRUE
  )
  
  
  # ----------------------------------------------------------
  # Return construct scores
  # ----------------------------------------------------------
  
  constructs <- data.frame(
    ACCESSIBILITY = ACCESSIBILITY,
    RELIABILITY = RELIABILITY,
    BUS_STOP = BUS_STOP,
    COMFORT = COMFORT,
    STAFF = STAFF,
    TICKETING = TICKETING,
    SAFETY = SAFETY,
    ENVIRONMENTAL = ENVIRONMENTAL,
    TRANSFERS = TRANSFERS
  )
  
  return(constructs)
}


# ============================================================
# 10. DOMAIN-LEVEL AND SYSTEM-LEVEL CFI
# ============================================================

compute_cfi <- function(
    constructs
) {
  
  domain_scores <- as.data.frame(
    lapply(
      domains,
      function(v) {
        
        apply(
          constructs[, v, drop = FALSE],
          1,
          min
        )
      }
    )
  )
  
  CFI <- apply(
    domain_scores,
    1,
    max
  )
  
  return(
    list(
      domain_scores = domain_scores,
      CFI = CFI
    )
  )
}


# ============================================================
# 11. MASTER CFI FUNCTION
# ============================================================
#
# This function is used throughout the revised analysis so
# that baseline, sensitivity and bootstrap calculations all
# use exactly the same computational architecture.
# ============================================================

run_cfi <- function(
    raw_data,
    anchors = BASE_ANCHORS,
    q = BASE_Q,
    weights = NULL
) {
  
  fuzzy <- calibrate_items(
    raw_data,
    anchors = anchors
  )
  
  constructs <- aggregate_constructs(
    fuzzy_data = fuzzy,
    q = q,
    weights = weights
  )
  
  cfi_result <- compute_cfi(
    constructs
  )
  
  return(
    list(
      fuzzy_items = fuzzy,
      constructs = constructs,
      domain_scores = cfi_result$domain_scores,
      CFI = cfi_result$CFI
    )
  )
}


# ============================================================
# 12. BASELINE CFI
# ============================================================

baseline <- run_cfi(
  raw_data = data,
  anchors = BASE_ANCHORS,
  q = BASE_Q
)

fuzzy_items <- baseline$fuzzy_items

constructs_base <- baseline$constructs

domain_scores <- baseline$domain_scores

INDEX_STRUCTURED <- baseline$CFI


# ============================================================
# 13. BENCHMARK INDICES
# ============================================================

# ------------------------------------------------------------
# Fully compensatory arithmetic mean
# ------------------------------------------------------------

INDEX_MEAN <- rowMeans(
  constructs_base
)


# ------------------------------------------------------------
# OWA
# ------------------------------------------------------------

ordered_vals <- t(
  apply(
    constructs_base,
    1,
    sort,
    decreasing = TRUE
  )
)

owa_weights <- seq(
  ncol(constructs_base),
  1
) /
  sum(
    seq(
      ncol(constructs_base),
      1
    )
  )

INDEX_OWA <- as.numeric(
  ordered_vals %*% owa_weights
)


# ------------------------------------------------------------
# Geometric mean
# ------------------------------------------------------------
#
# Included as an additional benchmark because it is
# less compensatory than the arithmetic mean while remaining
# mathematically distinct from the CFI.
# ------------------------------------------------------------

INDEX_GEOMEAN <- apply(
  constructs_base,
  1,
  function(x) {
    
    x <- pmax(
      x,
      1e-10
    )
    
    exp(
      mean(
        log(x)
      )
    )
  }
)


# ============================================================
# 14. FINAL BASELINE DATASET
# ============================================================

final_indices <- data.frame(
  
  ID = seq_len(nrow(data)),
  
  INDEX_STRUCTURED = INDEX_STRUCTURED,
  
  INDEX_MEAN = INDEX_MEAN,
  
  INDEX_OWA = INDEX_OWA,
  
  INDEX_GEOMEAN = INDEX_GEOMEAN,
  
  SATISFACTION = data$Overall
)


# ============================================================
# 15. SAVE BASELINE RESULTS
# ============================================================

write.csv(
  fuzzy_items,
  file.path(
    out_path,
    "01_Fuzzy_Items_ItemLevel.csv"
  ),
  row.names = FALSE
)

write.csv(
  constructs_base,
  file.path(
    out_path,
    "02_Fuzzy_Constructs_q0.30.csv"
  ),
  row.names = FALSE
)

write.csv(
  domain_scores,
  file.path(
    out_path,
    "03_Domain_Scores_q0.30.csv"
  ),
  row.names = FALSE
)

write.csv(
  final_indices,
  file.path(
    out_path,
    "04_Final_Fuzzy_Indices.csv"
  ),
  row.names = FALSE
)


# ============================================================
# 16. DESCRIPTIVE STATISTICS
# ============================================================

index_descriptives <- final_indices %>%
  
  select(
    INDEX_STRUCTURED,
    INDEX_MEAN,
    INDEX_OWA,
    INDEX_GEOMEAN,
    SATISFACTION
  ) %>%
  
  summarise(
    across(
      everything(),
      list(
        mean = ~ mean(.x, na.rm = TRUE),
        sd = ~ sd(.x, na.rm = TRUE),
        min = ~ min(.x, na.rm = TRUE),
        median = ~ median(.x, na.rm = TRUE),
        max = ~ max(.x, na.rm = TRUE)
      )
    )
  )

write.csv(
  index_descriptives,
  file.path(
    out_path,
    "05_Index_Descriptives.csv"
  ),
  row.names = FALSE
)


# ============================================================
# 17. QUANTILE SENSITIVITY
# ============================================================

quantile_results <- data.frame(
  ID = seq_len(nrow(data))
)

quantile_summary <- list()

for (q in QUANTILES) {
  
  result_q <- run_cfi(
    raw_data = data,
    anchors = BASE_ANCHORS,
    q = q
  )
  
  index_name <- paste0(
    "CFI_q",
    sprintf(
      "%.2f",
      q
    )
  )
  
  quantile_results[[index_name]] <-
    result_q$CFI
  
  quantile_summary[[index_name]] <-
    result_q$CFI
  
}


write.csv(
  quantile_results,
  file.path(
    out_path,
    "06_Quantile_Sensitivity_Indices.csv"
  ),
  row.names = FALSE
)


# ============================================================
# 18. QUANTILE SENSITIVITY METRICS
# ============================================================


quantile_metrics <- data.frame(
  ID = seq_len(nrow(data))
)

# ------------------------------------------------------------
# Extract baseline CFI
# ------------------------------------------------------------

baseline_name <- paste0(
  "CFI_q",
  sprintf("%.2f", BASE_Q)
)

if (!baseline_name %in% names(quantile_results)) {
  stop(
    paste(
      "Baseline quantile column not found:",
      baseline_name
    )
  )
}

baseline_CFI <- quantile_results[[baseline_name]]

quantile_metrics$Baseline_CFI <- baseline_CFI

# ------------------------------------------------------------
# Calculate sensitivity metrics for non-baseline quantiles
# ------------------------------------------------------------

for (q in QUANTILES) {
  
  # Skip baseline quantile
  if (isTRUE(all.equal(q, BASE_Q))) {
    next
  }
  
  # Identify the current quantile column
  index_name <- paste0(
    "CFI_q",
    sprintf("%.2f", q)
  )
  
  # Check whether the quantile result exists
  if (!index_name %in% names(quantile_results)) {
    warning(
      paste(
        "Quantile result not found:",
        index_name
      )
    )
    next
  }
  
  # Extract CFI values
  current_CFI <- quantile_results[[index_name]]
  
  # Difference from baseline
  difference_name <- paste0(
    "Difference_q",
    sprintf("%.2f", q)
  )
  
  quantile_metrics[[difference_name]] <-
    current_CFI - baseline_CFI
  
  # Absolute difference from baseline
  absolute_difference_name <- paste0(
    "Absolute_Difference_q",
    sprintf("%.2f", q)
  )
  
  quantile_metrics[[absolute_difference_name]] <-
    abs(current_CFI - baseline_CFI)
  
  # Percentage change from baseline
  percentage_name <- paste0(
    "Percentage_Change_q",
    sprintf("%.2f", q)
  )
  
  quantile_metrics[[percentage_name]] <- ifelse(
    !is.na(baseline_CFI) & baseline_CFI != 0,
    100 * (current_CFI - baseline_CFI) / baseline_CFI,
    NA_real_
  )
}

# ------------------------------------------------------------
# Summarise sensitivity across observations
# ------------------------------------------------------------

sensitivity_columns <- grep(
  "^Difference_q|^Absolute_Difference_q|^Percentage_Change_q",
  names(quantile_metrics),
  value = TRUE
)

quantile_sensitivity_summary <- data.frame()

for (q in QUANTILES) {
  
  if (isTRUE(all.equal(q, BASE_Q))) {
    next
  }
  
  suffix <- sprintf("%.2f", q)
  
  difference_name <- paste0(
    "Difference_q",
    suffix
  )
  
  absolute_difference_name <- paste0(
    "Absolute_Difference_q",
    suffix
  )
  
  percentage_name <- paste0(
    "Percentage_Change_q",
    suffix
  )
  
  if (!all(c(
    difference_name,
    absolute_difference_name,
    percentage_name
  ) %in% names(quantile_metrics))) {
    next
  }
  
  quantile_sensitivity_summary <- rbind(
    quantile_sensitivity_summary,
    data.frame(
      Quantile = q,
      Mean_Difference = mean(
        quantile_metrics[[difference_name]],
        na.rm = TRUE
      ),
      Mean_Absolute_Difference = mean(
        quantile_metrics[[absolute_difference_name]],
        na.rm = TRUE
      ),
      RMSE = sqrt(
        mean(
          quantile_metrics[[difference_name]]^2,
          na.rm = TRUE
        )
      ),
      Mean_Percentage_Change = mean(
        quantile_metrics[[percentage_name]],
        na.rm = TRUE
      ),
      Maximum_Absolute_Difference = max(
        quantile_metrics[[absolute_difference_name]],
        na.rm = TRUE
      )
    )
  )
}

# ------------------------------------------------------------
# Save results
# ------------------------------------------------------------

write.csv(
  quantile_metrics,
  file.path(
    out_path,
    "07_Quantile_Sensitivity_Metrics_Individual.csv"
  ),
  row.names = FALSE
)

write.csv(
  quantile_sensitivity_summary,
  file.path(
    out_path,
    "08_Quantile_Sensitivity_Summary.csv"
  ),
  row.names = FALSE
)

# ------------------------------------------------------------
# Display results
# ------------------------------------------------------------

cat("\nQuantile sensitivity metrics calculated successfully.\n")

print(quantile_sensitivity_summary)



# ============================================================
# 19. CALIBRATION ANCHOR SENSITIVITY
# ============================================================


anchor_results <- data.frame(
  ID = seq_len(nrow(data))
)

for (nm in names(ANCHOR_SETS)) {
  
  result_anchor <- run_cfi(
    raw_data = data,
    anchors = ANCHOR_SETS[[nm]],
    q = BASE_Q
  )
  
  # Store CFI results for the current anchor set
  anchor_results[[paste0("CFI_", nm)]] <- result_anchor$CFI
}

# Inspect results
print(anchor_results)

# Calculate summary statistics for each anchor set
anchor_columns <- grep(
  "^CFI_",
  names(anchor_results),
  value = TRUE
)

anchor_sensitivity_summary <- data.frame(
  Anchor_Set = anchor_columns,
  Mean_CFI = sapply(
    anchor_results[anchor_columns],
    mean,
    na.rm = TRUE
  ),
  SD_CFI = sapply(
    anchor_results[anchor_columns],
    sd,
    na.rm = TRUE
  ),
  Min_CFI = sapply(
    anchor_results[anchor_columns],
    min,
    na.rm = TRUE
  ),
  Max_CFI = sapply(
    anchor_results[anchor_columns],
    max,
    na.rm = TRUE
  ),
  row.names = NULL
)

print(anchor_sensitivity_summary)


# ============================================================
# 20. CALIBRATION ANCHOR ROBUSTNESS METRICS
# ============================================================


anchor_metrics <- data.frame()

for (nm in names(ANCHOR_SETS)) {
  
  # Extract CFI values for the current anchor set
  current <- anchor_results[[paste0("CFI_", nm)]]
  
  anchor_metrics <- rbind(
    anchor_metrics,
    data.frame(
      
      Anchor_Set = nm,
      
      Anchors = paste(
        ANCHOR_SETS[[nm]],
        collapse = "-"
      ),
      
      Spearman_vs_Baseline = cor(
        current,
        INDEX_STRUCTURED,
        method = "spearman",
        use = "complete.obs"
      ),
      
      Kendall_vs_Baseline = cor(
        current,
        INDEX_STRUCTURED,
        method = "kendall",
        use = "complete.obs"
      ),
      
      RMSE_vs_Baseline = sqrt(
        mean(
          (current - INDEX_STRUCTURED)^2,
          na.rm = TRUE
        )
      ),
      
      MAE_vs_Baseline = mean(
        abs(current - INDEX_STRUCTURED),
        na.rm = TRUE
      ),
      
      Mean_Absolute_Rank_Change = mean(
        abs(
          rank(-current, na.last = "keep") -
            rank(-INDEX_STRUCTURED, na.last = "keep")
        ),
        na.rm = TRUE
      )
    )
  )
}

# Export calibration anchor robustness metrics
write.csv(
  anchor_metrics,
  file.path(
    out_path,
    "09_Anchor_Sensitivity_Metrics.csv"
  ),
  row.names = FALSE
)

# Display results
print(anchor_metrics)

# ============================================================
# 21. INCREMENTAL VALIDITY:
#     CFI VS CONVENTIONAL BENCHMARKS
# ============================================================

final_indices <- final_indices %>%
  
  mutate(
    
    DIFF_CFI_MEAN =
      INDEX_STRUCTURED -
      INDEX_MEAN,
    
    DIFF_CFI_OWA =
      INDEX_STRUCTURED -
      INDEX_OWA,
    
    DIFF_CFI_GEOMEAN =
      INDEX_STRUCTURED -
      INDEX_GEOMEAN
    
  )


write.csv(
  final_indices,
  file.path(
    out_path,
    "10_Final_Indices_With_Discrepancies.csv"
  ),
  row.names = FALSE
)


# ============================================================
# 22. CORRELATION ANALYSIS
# ============================================================

index_only <- final_indices %>%
  
  select(
    INDEX_STRUCTURED,
    INDEX_MEAN,
    INDEX_OWA,
    INDEX_GEOMEAN
  )


spearman_correlations <- cor(
  index_only,
  method = "spearman",
  use = "complete.obs"
)

kendall_correlations <- cor(
  index_only,
  method = "kendall",
  use = "complete.obs"
)


write.csv(
  spearman_correlations,
  file.path(
    out_path,
    "11_Spearman_Correlations.csv"
  )
)

write.csv(
  kendall_correlations,
  file.path(
    out_path,
    "12_Kendall_Correlations.csv"
  )
)


# ============================================================
# 23. RMSE AND MAE
# ============================================================

rmse_function <- function(
    x,
    y
) {
  
  sqrt(
    mean(
      (
        x - y
      )^2,
      na.rm = TRUE
    )
  )
}


mae_function <- function(
    x,
    y
) {
  
  mean(
    abs(
      x - y
    ),
    na.rm = TRUE
  )
}


benchmark_metrics <- data.frame(
  
  Comparison = c(
    "CFI vs Mean",
    "CFI vs OWA",
    "CFI vs Geometric Mean"
  ),
  
  Spearman = c(
    
    cor(
      INDEX_STRUCTURED,
      INDEX_MEAN,
      method = "spearman",
      use = "complete.obs"
    ),
    
    cor(
      INDEX_STRUCTURED,
      INDEX_OWA,
      method = "spearman",
      use = "complete.obs"
    ),
    
    cor(
      INDEX_STRUCTURED,
      INDEX_GEOMEAN,
      method = "spearman",
      use = "complete.obs"
    )
  ),
  
  Kendall = c(
    
    cor(
      INDEX_STRUCTURED,
      INDEX_MEAN,
      method = "kendall",
      use = "complete.obs"
    ),
    
    cor(
      INDEX_STRUCTURED,
      INDEX_OWA,
      method = "kendall",
      use = "complete.obs"
    ),
    
    cor(
      INDEX_STRUCTURED,
      INDEX_GEOMEAN,
      method = "kendall",
      use = "complete.obs"
    )
  ),
  
  RMSE = c(
    
    rmse_function(
      INDEX_STRUCTURED,
      INDEX_MEAN
    ),
    
    rmse_function(
      INDEX_STRUCTURED,
      INDEX_OWA
    ),
    
    rmse_function(
      INDEX_STRUCTURED,
      INDEX_GEOMEAN
    )
  ),
  
  MAE = c(
    
    mae_function(
      INDEX_STRUCTURED,
      INDEX_MEAN
    ),
    
    mae_function(
      INDEX_STRUCTURED,
      INDEX_OWA
    ),
    
    mae_function(
      INDEX_STRUCTURED,
      INDEX_GEOMEAN
    )
  )
)


write.csv(
  benchmark_metrics,
  file.path(
    out_path,
    "13_Benchmark_Comparison_Metrics.csv"
  ),
  row.names = FALSE
)


# ============================================================
# 24. RANK-CHANGE ANALYSIS
# ============================================================

rank_cfi <- rank(
  -INDEX_STRUCTURED,
  ties.method = "average"
)

rank_mean <- rank(
  -INDEX_MEAN,
  ties.method = "average"
)

rank_owa <- rank(
  -INDEX_OWA,
  ties.method = "average"
)

rank_geomean <- rank(
  -INDEX_GEOMEAN,
  ties.method = "average"
)


rank_change <- data.frame(
  
  ID = seq_len(nrow(data)),
  
  Rank_CFI = rank_cfi,
  
  Rank_Mean = rank_mean,
  
  Rank_OWA = rank_owa,
  
  Rank_GeometricMean = rank_geomean,
  
  Rank_Change_CFI_vs_Mean =
    rank_cfi - rank_mean,
  
  Rank_Change_CFI_vs_OWA =
    rank_cfi - rank_owa,
  
  Rank_Change_CFI_vs_GeometricMean =
    rank_cfi - rank_geomean
)


write.csv(
  rank_change,
  file.path(
    out_path,
    "14_Rank_Changes.csv"
  ),
  row.names = FALSE
)


# ============================================================
# 25. SUMMARY OF RANK CHANGES
# ============================================================

rank_summary <- data.frame(
  
  Comparison = c(
    "CFI vs Mean",
    "CFI vs OWA",
    "CFI vs Geometric Mean"
  ),
  
  Mean_Absolute_Rank_Change = c(
    
    mean(
      abs(
        rank_change$Rank_Change_CFI_vs_Mean
      ),
      na.rm = TRUE
    ),
    
    mean(
      abs(
        rank_change$Rank_Change_CFI_vs_OWA
      ),
      na.rm = TRUE
    ),
    
    mean(
      abs(
        rank_change$Rank_Change_CFI_vs_GeometricMean
      ),
      na.rm = TRUE
    )
  ),
  
  Median_Absolute_Rank_Change = c(
    
    median(
      abs(
        rank_change$Rank_Change_CFI_vs_Mean
      ),
      na.rm = TRUE
    ),
    
    median(
      abs(
        rank_change$Rank_Change_CFI_vs_OWA
      ),
      na.rm = TRUE
    ),
    
    median(
      abs(
        rank_change$Rank_Change_CFI_vs_GeometricMean
      ),
      na.rm = TRUE
    )
  ),
  
  Maximum_Absolute_Rank_Change = c(
    
    max(
      abs(
        rank_change$Rank_Change_CFI_vs_Mean
      ),
      na.rm = TRUE
    ),
    
    max(
      abs(
        rank_change$Rank_Change_CFI_vs_OWA
      ),
      na.rm = TRUE
    ),
    
    max(
      abs(
        rank_change$Rank_Change_CFI_vs_GeometricMean
      ),
      na.rm = TRUE
    )
  ),
  
  Percent_Rank_Changed = c(
    
    mean(
      rank_change$Rank_Change_CFI_vs_Mean != 0,
      na.rm = TRUE
    ) * 100,
    
    mean(
      rank_change$Rank_Change_CFI_vs_OWA != 0,
      na.rm = TRUE
    ) * 100,
    
    mean(
      rank_change$Rank_Change_CFI_vs_GeometricMean != 0,
      na.rm = TRUE
    ) * 100
  )
)


write.csv(
  rank_summary,
  file.path(
    out_path,
    "15_Rank_Change_Summary.csv"
  ),
  row.names = FALSE
)


# ============================================================
# 26. RECLASSIFICATION ANALYSIS
# ============================================================

# ------------------------------------------------------------
# Function for tertile classification
# ------------------------------------------------------------

tertile_class <- function(x) {
  
  q <- quantile(
    x,
    probs = c(
      0,
      1 / 3,
      2 / 3,
      1
    ),
    na.rm = TRUE
  )
  
  # Ensure unique break points
  q <- unique(q)
  
  if (length(q) < 4) {
    
    return(
      factor(
        rep(
          NA_character_,
          length(x)
        ),
        levels = c(
          "Low",
          "Medium",
          "High"
        )
      )
    )
  }
  
  cut(
    x,
    breaks = q,
    include.lowest = TRUE,
    labels = c(
      "Low",
      "Medium",
      "High"
    )
  )
}


final_indices$CFI_Class <-
  tertile_class(
    final_indices$INDEX_STRUCTURED
  )

final_indices$Mean_Class <-
  tertile_class(
    final_indices$INDEX_MEAN
  )

final_indices$OWA_Class <-
  tertile_class(
    final_indices$INDEX_OWA
  )


# ------------------------------------------------------------
# CFI vs Mean
# ------------------------------------------------------------

classification_CFI_Mean <- table(
  CFI = final_indices$CFI_Class,
  Mean = final_indices$Mean_Class
)


write.csv(
  as.data.frame(
    classification_CFI_Mean
  ),
  file.path(
    out_path,
    "16_Reclassification_CFI_vs_Mean.csv"
  ),
  row.names = FALSE
)


# ------------------------------------------------------------
# CFI vs OWA
# ------------------------------------------------------------

classification_CFI_OWA <- table(
  CFI = final_indices$CFI_Class,
  OWA = final_indices$OWA_Class
)


write.csv(
  as.data.frame(
    classification_CFI_OWA
  ),
  file.path(
    out_path,
    "17_Reclassification_CFI_vs_OWA.csv"
  ),
  row.names = FALSE
)


# ------------------------------------------------------------
# Reclassification percentages
# ------------------------------------------------------------

reclassification_summary <- data.frame(
  
  Comparison = c(
    "CFI vs Mean",
    "CFI vs OWA"
  ),
  
  Percent_Reclassified = c(
    
    mean(
      final_indices$CFI_Class !=
        final_indices$Mean_Class,
      na.rm = TRUE
    ) * 100,
    
    mean(
      final_indices$CFI_Class !=
        final_indices$OWA_Class,
      na.rm = TRUE
    ) * 100
  )
)


write.csv(
  reclassification_summary,
  file.path(
    out_path,
    "18_Reclassification_Summary.csv"
  ),
  row.names = FALSE
)


# ============================================================
# 27. CONFIGURATION-SPECIFIC DISCREPANCY ANALYSIS
# ============================================================

# ------------------------------------------------------------
# Add construct and domain scores to final dataset
# ------------------------------------------------------------

configuration_data <- data.frame(
  
  ID = seq_len(nrow(data)),
  
  INDEX_CFI = INDEX_STRUCTURED,
  
  INDEX_MEAN = INDEX_MEAN,
  
  INDEX_OWA = INDEX_OWA,
  
  DIFF_CFI_MEAN =
    INDEX_STRUCTURED -
    INDEX_MEAN,
  
  DIFF_CFI_OWA =
    INDEX_STRUCTURED -
    INDEX_OWA,
  
  constructs_base,
  
  domain_scores
)


# ------------------------------------------------------------
# Largest negative discrepancies
# ------------------------------------------------------------

largest_negative <- configuration_data %>%
  
  arrange(
    DIFF_CFI_MEAN
  ) %>%
  
  slice_head(
    n = min(
      20,
      nrow(configuration_data)
    )
  )


write.csv(
  largest_negative,
  file.path(
    out_path,
    "19_Largest_Negative_CFI_Discrepancies.csv"
  ),
  row.names = FALSE
)


# ------------------------------------------------------------
# Largest positive discrepancies
# ------------------------------------------------------------

largest_positive <- configuration_data %>%
  
  arrange(
    desc(
      DIFF_CFI_MEAN
    )
  ) %>%
  
  slice_head(
    n = min(
      20,
      nrow(configuration_data)
    )
  )


write.csv(
  largest_positive,
  file.path(
    out_path,
    "20_Largest_Positive_CFI_Discrepancies.csv"
  ),
  row.names = FALSE
)


# ============================================================
# 28. CONFIGURATION INTERPRETATION
# ============================================================

configuration_summary <- configuration_data %>%
  
  mutate(
    
    Interpretation = case_when(
      
      DIFF_CFI_MEAN < -0.10 ~
        "CFI lower than compensatory mean; possible bottleneck effect",
      
      DIFF_CFI_MEAN > 0.10 ~
        "CFI higher than compensatory mean; possible alternative pathway effect",
      
      TRUE ~
        "CFI broadly similar to compensatory mean"
    )
  )


write.csv(
  configuration_summary,
  file.path(
    out_path,
    "21_Configuration_Interpretation.csv"
  ),
  row.names = FALSE
)


# ============================================================
# 29. DOMAIN BOTTLENECK IDENTIFICATION
# ============================================================

domain_names <- names(domains)


configuration_data$Limiting_Domain <-
  apply(
    domain_scores,
    1,
    function(x) {
      
      names(x)[
        which.min(x)
      ]
    }
  )


# Highest-performing domain under disjunctive system logic
configuration_data$Dominant_Domain <-
  apply(
    domain_scores,
    1,
    function(x) {
      
      names(x)[
        which.max(x)
      ]
    }
  )


write.csv(
  configuration_data,
  file.path(
    out_path,
    "22_Configuration_With_Domain_Bottlenecks.csv"
  ),
  row.names = FALSE
)


# ============================================================
# 30. DOMAIN BOTTLENECK FREQUENCY
# ============================================================

domain_bottleneck_frequency <- as.data.frame(
  table(
    configuration_data$Limiting_Domain
  )
)

names(
  domain_bottleneck_frequency
) <- c(
  "Domain",
  "Frequency"
)

domain_bottleneck_frequency$Percent <-
  100 *
  domain_bottleneck_frequency$Frequency /
  nrow(configuration_data)


write.csv(
  domain_bottleneck_frequency,
  file.path(
    out_path,
    "23_Domain_Bottleneck_Frequency.csv"
  ),
  row.names = FALSE
)


# ============================================================
# 31. ITEM-LEVEL BOTTLENECK ANALYSIS
# ============================================================

# ------------------------------------------------------------
# Function to identify minimum item
# ------------------------------------------------------------

identify_min_item <- function(
    fuzzy_data,
    items
) {
  
  apply(
    fuzzy_data[, items, drop = FALSE],
    1,
    function(x) {
      
      items[
        which.min(x)
      ]
    }
  )
}


item_bottlenecks <- data.frame(
  
  ID = seq_len(nrow(data)),
  
  Reliability_Bottleneck =
    identify_min_item(
      fuzzy_items,
      reliability_items
    ),
  
  Staff_Bottleneck =
    identify_min_item(
      fuzzy_items,
      staff_items
    ),
  
  Safety_Bottleneck =
    identify_min_item(
      fuzzy_items,
      safety_items
    ),
  
  Accessibility_Necessary_Bottleneck =
    identify_min_item(
      fuzzy_items,
      access_necessary
    )
)


write.csv(
  item_bottlenecks,
  file.path(
    out_path,
    "24_Item_Level_Bottlenecks.csv"
  ),
  row.names = FALSE
)


# ============================================================
# 32. ITEM BOTTLENECK FREQUENCY TABLES
# ============================================================

write.csv(
  as.data.frame(
    table(
      item_bottlenecks$Reliability_Bottleneck
    )
  ),
  file.path(
    out_path,
    "25_Reliability_Bottleneck_Frequency.csv"
  ),
  row.names = FALSE
)

write.csv(
  as.data.frame(
    table(
      item_bottlenecks$Staff_Bottleneck
    )
  ),
  file.path(
    out_path,
    "26_Staff_Bottleneck_Frequency.csv"
  ),
  row.names = FALSE
)

write.csv(
  as.data.frame(
    table(
      item_bottlenecks$Safety_Bottleneck
    )
  ),
  file.path(
    out_path,
    "27_Safety_Bottleneck_Frequency.csv"
  ),
  row.names = FALSE
)


# ============================================================
# 33. WEIGHTING SENSITIVITY
# ============================================================
#
# Baseline:
#   Equal weights.
#
# Alternative:
#   Entropy-derived weights for mean-based constructs.
#
# The entropy-weighted version is NOT the primary CFI.
# It is used only to examine whether the results are
# sensitive to the equal-weight assumption.
# ============================================================


# ------------------------------------------------------------
# Entropy weight function
# ------------------------------------------------------------

entropy_weights <- function(
    matrix_data
) {
  
  X <- as.matrix(
    matrix_data
  )
  
  # Replace missing values by column means
  for (j in seq_len(ncol(X))) {
    
    if (anyNA(X[, j])) {
      
      X[is.na(X[, j]), j] <-
        mean(
          X[, j],
          na.rm = TRUE
        )
    }
  }
  
  # Shift to avoid zero values
  X <- X + 1e-10
  
  P <- sweep(
    X,
    2,
    colSums(X),
    "/"
  )
  
  n <- nrow(X)
  
  k <- 1 /
    log(n)
  
  entropy <- -k *
    colSums(
      P *
        log(P)
    )
  
  divergence <- 1 -
    entropy
  
  if (sum(divergence) == 0) {
    
    weights <- rep(
      1 / ncol(X),
      ncol(X)
    )
    
  } else {
    
    weights <-
      divergence /
      sum(divergence)
  }
  
  names(weights) <-
    colnames(X)
  
  return(weights)
}


# ------------------------------------------------------------
# Calculate entropy weights
# ------------------------------------------------------------

weight_sets <- list(
  
  ACCESS_QUALITY =
    entropy_weights(
      fuzzy_items[
        ,
        access_quality,
        drop = FALSE
      ]
    ),
  
  COMFORT =
    entropy_weights(
      fuzzy_items[
        ,
        comfort_items,
        drop = FALSE
      ]
    ),
  
  TICKETING =
    entropy_weights(
      fuzzy_items[
        ,
        ticketing_items,
        drop = FALSE
      ]
    ),
  
  ENVIRONMENTAL =
    entropy_weights(
      fuzzy_items[
        ,
        env_items,
        drop = FALSE
      ]
    )
)


# ------------------------------------------------------------
# Save weights
# ------------------------------------------------------------

weight_table <- do.call(
  rbind,
  lapply(
    names(weight_sets),
    function(nm) {
      
      data.frame(
        Construct = nm,
        Item = names(
          weight_sets[[nm]]
        ),
        Weight = as.numeric(
          weight_sets[[nm]]
        )
      )
    }
  )
)


write.csv(
  weight_table,
  file.path(
    out_path,
    "28_Entropy_Weights.csv"
  ),
  row.names = FALSE
)


# ------------------------------------------------------------
# Entropy-weighted CFI
# ------------------------------------------------------------

entropy_result <- run_cfi(
  raw_data = data,
  anchors = BASE_ANCHORS,
  q = BASE_Q,
  weights = weight_sets
)

INDEX_CFI_ENTROPY <-
  entropy_result$CFI


# ------------------------------------------------------------
# Weighting sensitivity metrics
# ------------------------------------------------------------

weighting_sensitivity <- data.frame(
  
  Comparison =
    "Equal-weight CFI vs Entropy-weighted CFI",
  
  Spearman =
    cor(
      INDEX_STRUCTURED,
      INDEX_CFI_ENTROPY,
      method = "spearman",
      use = "complete.obs"
    ),
  
  Kendall =
    cor(
      INDEX_STRUCTURED,
      INDEX_CFI_ENTROPY,
      method = "kendall",
      use = "complete.obs"
    ),
  
  RMSE =
    rmse_function(
      INDEX_STRUCTURED,
      INDEX_CFI_ENTROPY
    ),
  
  MAE =
    mae_function(
      INDEX_STRUCTURED,
      INDEX_CFI_ENTROPY
    ),
  
  Mean_Absolute_Rank_Change =
    mean(
      abs(
        rank(-INDEX_STRUCTURED) -
          rank(-INDEX_CFI_ENTROPY)
      ),
      na.rm = TRUE
    ),
  
  Percent_Rank_Changed =
    mean(
      rank(-INDEX_STRUCTURED) !=
        rank(-INDEX_CFI_ENTROPY),
      na.rm = TRUE
    ) * 100
)


write.csv(
  weighting_sensitivity,
  file.path(
    out_path,
    "29_Weighting_Sensitivity.csv"
  ),
  row.names = FALSE
)


# ============================================================
# 34. BOOTSTRAP UNCERTAINTY
# ============================================================
#
# The bootstrap resamples respondents and reruns the full
# CFI pipeline.
#
# This estimates sampling uncertainty in:
#   - mean CFI
#   - mean benchmark scores
#   - mean observed satisfaction
#
# It does NOT interpret fuzzy membership itself as a fuzzy
# number representing measurement uncertainty.
# ============================================================

cat("\nStarting bootstrap analysis...\n")
cat("Replications:", BOOTSTRAP_R, "\n")


bootstrap_results <- data.frame(
  
  Replicate = seq_len(
    BOOTSTRAP_R
  ),
  
  Mean_CFI = NA_real_,
  
  Mean_MeanIndex = NA_real_,
  
  Mean_OWA = NA_real_,
  
  Mean_GeometricMean = NA_real_,
  
  Mean_Satisfaction = NA_real_
)


n <- nrow(data)


for (b in seq_len(BOOTSTRAP_R)) {
  
  # Resample respondents
  boot_indices <- sample(
    seq_len(n),
    size = n,
    replace = TRUE
  )
  
  boot_data <- data[
    boot_indices,
    ,
    drop = FALSE
  ]
  
  
  # Run full CFI
  boot_result <- run_cfi(
    raw_data = boot_data,
    anchors = BASE_ANCHORS,
    q = BASE_Q
  )
  
  
  boot_constructs <-
    boot_result$constructs
  
  
  boot_cfi <-
    boot_result$CFI
  
  
  boot_mean <-
    rowMeans(
      boot_constructs
    )
  
  
  boot_ordered <-
    t(
      apply(
        boot_constructs,
        1,
        sort,
        decreasing = TRUE
      )
    )
  
  
  boot_owa <- as.numeric(
    boot_ordered %*% owa_weights
  )
  
  
  boot_geomean <-
    apply(
      boot_constructs,
      1,
      function(x) {
        
        x <- pmax(
          x,
          1e-10
        )
        
        exp(
          mean(
            log(x)
          )
        )
      }
    )
  
  
  bootstrap_results$Mean_CFI[b] <-
    mean(
      boot_cfi,
      na.rm = TRUE
    )
  
  bootstrap_results$Mean_MeanIndex[b] <-
    mean(
      boot_mean,
      na.rm = TRUE
    )
  
  bootstrap_results$Mean_OWA[b] <-
    mean(
      boot_owa,
      na.rm = TRUE
    )
  
  bootstrap_results$Mean_GeometricMean[b] <-
    mean(
      boot_geomean,
      na.rm = TRUE
    )
  
  bootstrap_results$Mean_Satisfaction[b] <-
    mean(
      boot_data$Overall,
      na.rm = TRUE
    )
  
  
  if (b %% 100 == 0) {
    
    cat(
      "Completed bootstrap:",
      b,
      "/",
      BOOTSTRAP_R,
      "\n"
    )
  }
}


write.csv(
  bootstrap_results,
  file.path(
    out_path,
    "30_Bootstrap_Results.csv"
  ),
  row.names = FALSE
)


# ============================================================
# 35. BOOTSTRAP 95% CONFIDENCE INTERVALS
# ============================================================

bootstrap_CI <- function(
    x
) {
  
  c(
    Estimate = mean(
      x,
      na.rm = TRUE
    ),
    
    Bootstrap_SD = sd(
      x,
      na.rm = TRUE
    ),
    
    CI_2.5 = quantile(
      x,
      0.025,
      na.rm = TRUE
    ),
    
    CI_97.5 = quantile(
      x,
      0.975,
      na.rm = TRUE
    )
  )
}


bootstrap_summary <- rbind(
  
  CFI =
    bootstrap_CI(
      bootstrap_results$Mean_CFI
    ),
  
  Mean_Index =
    bootstrap_CI(
      bootstrap_results$Mean_MeanIndex
    ),
  
  OWA =
    bootstrap_CI(
      bootstrap_results$Mean_OWA
    ),
  
  Geometric_Mean =
    bootstrap_CI(
      bootstrap_results$Mean_GeometricMean
    ),
  
  Satisfaction =
    bootstrap_CI(
      bootstrap_results$Mean_Satisfaction
    )
)


bootstrap_summary <- as.data.frame(
  bootstrap_summary
)

bootstrap_summary$Index <-
  rownames(
    bootstrap_summary
  )

rownames(
  bootstrap_summary
) <- NULL


write.csv(
  bootstrap_summary,
  file.path(
    out_path,
    "31_Bootstrap_95CI_Summary.csv"
  ),
  row.names = FALSE
)


# ============================================================
# 36. AXIOMATIC VALIDATION
# ============================================================

# ------------------------------------------------------------
# Boundedness
# ------------------------------------------------------------

boundedness_check <- data.frame(
  
  Property = "Boundedness",
  
  Minimum_CFI = min(
    INDEX_STRUCTURED,
    na.rm = TRUE
  ),
  
  Maximum_CFI = max(
    INDEX_STRUCTURED,
    na.rm = TRUE
  ),
  
  Satisfies_0_1 = all(
    INDEX_STRUCTURED >= 0 &
      INDEX_STRUCTURED <= 1,
    na.rm = TRUE
  )
)


# ------------------------------------------------------------
# Idempotency
# ------------------------------------------------------------

test_values <- seq(
  0,
  1,
  length.out = 101
)

idempotency_results <- data.frame(
  
  Operator = c(
    "Minimum",
    "Arithmetic Mean",
    "Quantile",
    "Maximum"
  ),
  
  Maximum_Deviation = c(
    
    max(
      abs(
        pmin(test_values, test_values) -
          test_values
      )
    ),
    
    max(
      abs(
        rowMeans(
          cbind(test_values, test_values)
        ) -
          test_values
      )
    ),
    
    max(
      abs(
        apply(
          cbind(test_values, test_values),
          1,
          quantile,
          probs = BASE_Q
        ) -
          test_values
      )
    ),
    
    max(
      abs(
        pmax(test_values, test_values) -
          test_values
      )
    )
  )
)


# ------------------------------------------------------------
# Direct monotonicity test for actual CFI architecture
# ------------------------------------------------------------

set.seed(20261007)

actual_monotonicity_tests <- 5000

actual_monotonicity_pass <- logical(
  actual_monotonicity_tests
)

# Verify that construct names are available
if (is.null(names(constructs_base)) ||
    any(names(constructs_base) == "") ||
    anyDuplicated(names(constructs_base))) {
  stop(
    "constructs_base must have unique, non-empty construct names."
  )
}

construct_names <- names(constructs_base)

# Check that compute_cfi() expects the same constructs.
# If compute_cfi() uses additional or different columns,
# its required input structure must be used here.
if (length(construct_names) != 9) {
  stop(
    paste(
      "Expected 9 constructs in constructs_base, but found",
      length(construct_names),
      ". Review the number of constructs before running this test."
    )
  )
}

for (i in seq_len(actual_monotonicity_tests)) {
  
  # Generate baseline construct scores
  x <- runif(
    length(construct_names),
    min = 0,
    max = 1
  )
  
  # Increase each construct score or leave it unchanged
  increment <- runif(
    length(construct_names),
    min = 0,
    max = 1
  )
  
  y <- pmin(
    x + increment,
    1
  )
  
  # Assign the actual construct names
  names(x) <- construct_names
  names(y) <- construct_names
  
  # Convert to one-row data frames
  x_df <- as.data.frame(
    as.list(x),
    check.names = FALSE
  )
  
  y_df <- as.data.frame(
    as.list(y),
    check.names = FALSE
  )
  
  # Calculate CFI using the actual architecture
  cfi_x_result <- compute_cfi(x_df)
  cfi_y_result <- compute_cfi(y_df)
  
  # Extract CFI values
  cfi_x <- cfi_x_result$CFI
  cfi_y <- cfi_y_result$CFI
  
  if (length(cfi_x) != 1 || length(cfi_y) != 1 ||
      !is.finite(cfi_x) || !is.finite(cfi_y)) {
    stop(
      paste(
        "compute_cfi() did not return one finite CFI value",
        "in iteration", i
      )
    )
  }
  
  # Allow a small numerical tolerance
  actual_monotonicity_pass[i] <-
    cfi_y >= cfi_x - 1e-12
}


# ------------------------------------------------------------
# Summarise axiomatic validation
# ------------------------------------------------------------

axiomatic_summary <- data.frame(
  
  Property = c(
    "Boundedness",
    "Idempotency",
    "Monotonicity"
  ),
  
  Result = c(
    
    boundedness_check$Satisfies_0_1,
    
    all(
      idempotency_results$Maximum_Deviation < 1e-12
    ),
    
    all(
      actual_monotonicity_pass
    )
  )
)


# ------------------------------------------------------------
# Export validation results
# ------------------------------------------------------------

write.csv(
  boundedness_check,
  file.path(
    out_path,
    "32_Axiom_Boundedness.csv"
  ),
  row.names = FALSE
)

write.csv(
  idempotency_results,
  file.path(
    out_path,
    "33_Axiom_Idempotency.csv"
  ),
  row.names = FALSE
)

write.csv(
  axiomatic_summary,
  file.path(
    out_path,
    "34_Axiomatic_Validation_Summary.csv"
  ),
  row.names = FALSE
)


# ------------------------------------------------------------
# Display results
# ------------------------------------------------------------

print(boundedness_check)
print(idempotency_results)
print(axiomatic_summary)

cat(
  "\nMonotonicity test passed:",
  sum(actual_monotonicity_pass),
  "out of",
  actual_monotonicity_tests,
  "tests\n"
)

# ============================================================
# 37. PARETO DOMINANCE CHECK
# ============================================================

# If all construct memberships in y are greater than or equal
# to x, the resulting CFI should not decrease.

pareto_tests <- 5000

pareto_pass <- logical(
  pareto_tests
)

for (i in seq_len(pareto_tests)) {
  
  x <- runif(
    9,
    0,
    1
  )
  
  y <- pmin(
    x + runif(
      9,
      0,
      1
    ),
    1
  )
  
  
  x_df <- as.data.frame(
    t(x)
  )
  
  y_df <- as.data.frame(
    t(y)
  )
  
  names(x_df) <-
    names(constructs_base)
  
  names(y_df) <-
    names(constructs_base)
  
  
  cfi_x <-
    compute_cfi(
      x_df
    )$CFI
  
  cfi_y <-
    compute_cfi(
      y_df
    )$CFI
  
  
  pareto_pass[i] <-
    cfi_y >= cfi_x
}


pareto_summary <- data.frame(
  
  Test = "Pareto dominance",
  
  Number_of_Tests =
    pareto_tests,
  
  Number_Passing =
    sum(
      pareto_pass
    ),
  
  Percent_Passing =
    mean(
      pareto_pass
    ) * 100
)


write.csv(
  pareto_summary,
  file.path(
    out_path,
    "35_Pareto_Dominance_Test.csv"
  ),
  row.names = FALSE
)


# ============================================================
# 38. CONSTRUCT-LEVEL CONTRACTION ANALYSIS
# ============================================================

groups_map <- list(
  
  ACCESSIBILITY = c(
    access_necessary,
    access_quality
  ),
  
  RELIABILITY =
    reliability_items,
  
  BUS_STOP =
    busstop_items,
  
  COMFORT =
    comfort_items,
  
  STAFF =
    staff_items,
  
  TICKETING =
    ticketing_items,
  
  SAFETY =
    safety_items,
  
  ENVIRONMENTAL =
    env_items,
  
  TRANSFERS =
    transfer_items
)


linear_averages <- sapply(
  
  groups_map,
  
  function(cols) {
    
    mean(
      colMeans(
        fuzzy_items[
          ,
          cols,
          drop = FALSE
        ],
        na.rm = TRUE
      ),
      na.rm = TRUE
    )
  }
)


structured_scores <-
  colMeans(
    constructs_base,
    na.rm = TRUE
  )


contraction_table <- data.frame(
  
  Construct =
    names(
      structured_scores
    ),
  
  Linear_Average =
    as.numeric(
      linear_averages
    ),
  
  Structured_CFI =
    as.numeric(
      structured_scores
    )
)


contraction_table$Contraction <-
  contraction_table$Structured_CFI -
  contraction_table$Linear_Average


write.csv(
  contraction_table,
  file.path(
    out_path,
    "36_Construct_Contraction_Analysis.csv"
  ),
  row.names = FALSE
)


# ============================================================
# 39. DOMAIN-LEVEL BOTTLENECK VISUALIZATION
# ============================================================

# ------------------------------------------------------------
# Calculate mean construct and domain scores
# ------------------------------------------------------------

construct_means <- colMeans(
  constructs_base,
  na.rm = TRUE
)

domain_means <- colMeans(
  domain_scores,
  na.rm = TRUE
)


# ------------------------------------------------------------
# Map domains to their constituent constructs
# ------------------------------------------------------------

domain_viz_map <- domains

bottleneck_data <- list()


# ------------------------------------------------------------
# Prepare bottleneck visualization data
# ------------------------------------------------------------

for (d_name in names(domain_viz_map)) {
  
  for (c_name in domain_viz_map[[d_name]]) {
    
    if (!c_name %in% names(construct_means)) {
      warning(
        paste(
          "Construct", c_name,
          "not found in constructs_base; skipped."
        )
      )
      next
    }
    
    bottleneck_data[[length(bottleneck_data) + 1]] <-
      data.frame(
        
        Domain = d_name,
        
        Category = c_name,
        
        Score = unname(
          construct_means[c_name]
        ),
        
        Type = "Constituent Construct",
        
        stringsAsFactors = FALSE
      )
  }
  
  
  # Add the aggregated domain score
  if (d_name %in% names(domain_means)) {
    
    bottleneck_data[[length(bottleneck_data) + 1]] <-
      data.frame(
        
        Domain = d_name,
        
        Category = paste0(
          "Result: ",
          d_name
        ),
        
        Score = unname(
          domain_means[d_name]
        ),
        
        Type = "Aggregated Domain",
        
        stringsAsFactors = FALSE
      )
  }
}


# ------------------------------------------------------------
# Combine data
# ------------------------------------------------------------

if (length(bottleneck_data) == 0) {
  stop(
    paste(
      "No bottleneck data were generated.",
      "Check domains, constructs_base, and domain_scores."
    )
  )
}

df_bottleneck <- do.call(
  rbind,
  bottleneck_data
)

# Remove rows with missing or non-finite scores
df_bottleneck <- df_bottleneck[
  is.finite(df_bottleneck$Score),
  ,
  drop = FALSE
]

if (nrow(df_bottleneck) == 0) {
  stop(
    "No valid scores are available for the bottleneck visualization."
  )
}


# ------------------------------------------------------------
# Create domain-level bottleneck plot
# ------------------------------------------------------------

p_domain <- ggplot(
  df_bottleneck,
  aes(
    x = reorder(
      Category,
      Score
    ),
    y = Score,
    fill = Type
  )
) +
  
  geom_bar(
    stat = "identity",
    width = 0.7
  ) +
  
  facet_wrap(
    ~ Domain,
    scales = "free_x"
  ) +
  
  theme_minimal() +
  
  labs(
    
    title = "Domain-Level Necessity and Bottleneck Effects",
    
    subtitle = paste(
      "Comparison of constituent construct scores",
      "and aggregated domain scores"
    ),
    
    x = "Service Construct",
    
    y = "Mean Fuzzy Membership",
    
    fill = "Score Type"
  ) +
  
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )


# ------------------------------------------------------------
# Save plot
# ------------------------------------------------------------

ggsave(
  filename = file.path(
    out_path,
    "37_Plot_Domain_Bottlenecks.png"
  ),
  plot = p_domain,
  width = 11,
  height = 7,
  dpi = 300
)


# ------------------------------------------------------------
# Display results
# ------------------------------------------------------------

print(df_bottleneck)
print(p_domain)

# ============================================================
# 40. CFI VS MEAN DISCREPANCY PLOT
# ============================================================

p_discrepancy <- ggplot(
  final_indices,
  aes(
    x = INDEX_MEAN,
    y = INDEX_STRUCTURED
  )
) +
  
  geom_point(
    alpha = 0.5
  ) +
  
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed"
  ) +
  
  theme_minimal() +
  
  labs(
    
    title =
      "Configurational Fit Index versus Compensatory Mean",
    
    subtitle =
      "Deviations from the 45-degree line indicate configuration-sensitive differences",
    
    x =
      "Compensatory Mean Index",
    
    y =
      "Configurational Fit Index"
  )


ggsave(
  file.path(
    out_path,
    "38_Plot_CFI_vs_Mean.png"
  ),
  p_discrepancy,
  width = 9,
  height = 6
)


# ============================================================
# 41. CFI-MEAN DISCREPANCY DISTRIBUTION
# ============================================================

p_diff <- ggplot(
  final_indices,
  aes(
    x = DIFF_CFI_MEAN
  )
) +
  
  geom_histogram(
    bins = 30
  ) +
  
  geom_vline(
    xintercept = 0,
    linetype = "dashed"
  ) +
  
  theme_minimal() +
  
  labs(
    
    title =
      "Distribution of CFI–Mean Differences",
    
    subtitle =
      "Positive and negative differences indicate configuration-sensitive departures from compensation",
    
    x =
      "CFI − Mean",
    
    y =
      "Number of Respondents"
  )


ggsave(
  file.path(
    out_path,
    "39_Plot_CFI_Mean_Discrepancy.png"
  ),
  p_diff,
  width = 9,
  height = 6
)


# ============================================================
# 42. RANK REORDERING PLOT
# ============================================================

p_rank <- ggplot(
  rank_change,
  aes(
    x = Rank_Mean,
    y = Rank_CFI
  )
) +
  
  geom_point(
    alpha = 0.5
  ) +
  
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed"
  ) +
  
  theme_minimal() +
  
  labs(
    
    title =
      "Rank Reordering under Configurational Aggregation",
    
    subtitle =
      "Departure from the diagonal indicates changes in respondent ordering",
    
    x =
      "Rank under Compensatory Mean",
    
    y =
      "Rank under CFI"
  )


ggsave(
  file.path(
    out_path,
    "40_Plot_Rank_Reordering.png"
  ),
  p_rank,
  width = 9,
  height = 6
)


# ============================================================
# 43. METHOD DISPERSION COMPARISON
# ============================================================

final_indices_long <- final_indices %>%
  
  select(
    INDEX_STRUCTURED,
    INDEX_MEAN,
    INDEX_OWA,
    INDEX_GEOMEAN
  ) %>%
  
  pivot_longer(
    cols = everything(),
    names_to = "Method",
    values_to = "Score"
  )


p_box <- ggplot(
  final_indices_long,
  aes(
    x = Method,
    y = Score
  )
) +
  
  geom_boxplot(
    alpha = 0.7
  ) +
  
  theme_minimal() +
  
  labs(
    
    title =
      "Distribution of Index Scores Across Aggregation Methods",
    
    subtitle =
      "Configurational aggregation may produce greater dispersion through stronger sensitivity to internal structure",
    
    x =
      "Index Type",
    
    y =
      "Index Value"
  )


ggsave(
  file.path(
    out_path,
    "41_Plot_Method_Comparison_Boxplots.png"
  ),
  p_box,
  width = 9,
  height = 6
)


# ============================================================
# 44. CALIBRATION DISTRIBUTION PLOT
# ============================================================

anchor_long <- anchor_results %>%
  
  pivot_longer(
    cols = starts_with("CFI_"),
    names_to = "AnchorSet",
    values_to = "Score"
  )


p_anchor <- ggplot(
  anchor_long,
  aes(
    x = Score,
    group = AnchorSet
  )
) +
  
  geom_density(
    alpha = 0.4
  ) +
  
  theme_minimal() +
  
  labs(
    
    title =
      "CFI Distribution under Alternative Calibration Anchors",
    
    subtitle =
      "Distributional overlap indicates robustness to calibration assumptions",
    
    x =
      "CFI",
    
    y =
      "Density"
  )


ggsave(
  file.path(
    out_path,
    "42_Plot_Anchor_Sensitivity.png"
  ),
  p_anchor,
  width = 9,
  height = 6
)


# ============================================================
# 45. QUANTILE SENSITIVITY PLOT
# ============================================================

quantile_long <- quantile_results %>%
  
  pivot_longer(
    cols = starts_with("CFI_q"),
    names_to = "Quantile",
    values_to = "CFI"
  ) %>%
  
  mutate(
    
    q =
      as.numeric(
        sub(
          "CFI_q",
          "",
          Quantile
        )
      )
  )


p_quantile <- ggplot(
  quantile_long,
  aes(
    x = q,
    y = CFI
  )
) +
  
  geom_boxplot(
    aes(
      group = q
    )
  ) +
  
  theme_minimal() +
  
  labs(
    
    title =
      "Sensitivity of CFI to the Weak-Conjunction Parameter",
    
    subtitle =
      "Distribution of CFI under alternative quantile specifications",
    
    x =
      "Quantile Parameter (q)",
    
    y =
      "Configurational Fit Index"
  )


ggsave(
  file.path(
    out_path,
    "43_Plot_Quantile_Sensitivity.png"
  ),
  p_quantile,
  width = 9,
  height = 6
)


# ============================================================
# 46. SAFETY-ENVIRONMENT ASYMMETRY
# ============================================================

asymmetry_df <- data.frame(
  
  Safety =
    constructs_base$SAFETY,
  
  Environmental =
    constructs_base$ENVIRONMENTAL,
  
  Domain_Membership =
    domain_scores$SAFETY_ENV
)


p_asymmetry <- ggplot(
  asymmetry_df,
  aes(
    x = Environmental,
    y = Safety
  )
) +
  
  geom_point(
    alpha = 0.5
  ) +
  
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed"
  ) +
  
  theme_minimal() +
  
  labs(
    
    title =
      "Safety and Environmental Configuration",
    
    subtitle =
      "The domain score is constrained by the weaker of the two constructs",
    
    x =
      "Environmental Membership",
    
    y =
      "Safety Membership"
  )


ggsave(
  file.path(
    out_path,
    "44_Plot_Safety_Environmental_Asymmetry.png"
  ),
  p_asymmetry,
  width = 9,
  height = 6
)


# ============================================================
# 47. SATISFACTION ASSOCIATION
# ============================================================

satisfaction_correlations <- data.frame(
  
  Index = c(
    "CFI",
    "Mean",
    "OWA",
    "Geometric Mean"
  ),
  
  Spearman = c(
    
    cor(
      INDEX_STRUCTURED,
      data$Overall,
      method = "spearman",
      use = "complete.obs"
    ),
    
    cor(
      INDEX_MEAN,
      data$Overall,
      method = "spearman",
      use = "complete.obs"
    ),
    
    cor(
      INDEX_OWA,
      data$Overall,
      method = "spearman",
      use = "complete.obs"
    ),
    
    cor(
      INDEX_GEOMEAN,
      data$Overall,
      method = "spearman",
      use = "complete.obs"
    )
  ),
  
  Kendall = c(
    
    cor(
      INDEX_STRUCTURED,
      data$Overall,
      method = "kendall",
      use = "complete.obs"
    ),
    
    cor(
      INDEX_MEAN,
      data$Overall,
      method = "kendall",
      use = "complete.obs"
    ),
    
    cor(
      INDEX_OWA,
      data$Overall,
      method = "kendall",
      use = "complete.obs"
    ),
    
    cor(
      INDEX_GEOMEAN,
      data$Overall,
      method = "kendall",
      use = "complete.obs"
    )
  )
)


write.csv(
  satisfaction_correlations,
  file.path(
    out_path,
    "45_Satisfaction_Validity_Correlations.csv"
  ),
  row.names = FALSE
)


# ============================================================
# 48. HIGH-DISCREPANCY CASE PROFILE
# ============================================================

top_negative_profile <- largest_negative %>%
  
  select(
    ID,
    INDEX_CFI,
    INDEX_MEAN,
    INDEX_OWA,
    DIFF_CFI_MEAN,
    all_of(
      names(
        constructs_base
      )
    ),
    all_of(
      names(
        domain_scores
      )
    ),
    Limiting_Domain =
      any_of(
        "Limiting_Domain"
      )
  )


# Add limiting domain explicitly
top_negative_profile$Limiting_Domain <-
  configuration_data$Limiting_Domain[
    match(
      top_negative_profile$ID,
      configuration_data$ID
    )
  ]


write.csv(
  top_negative_profile,
  file.path(
    out_path,
    "46_Top_Negative_Configuration_Profile.csv"
  ),
  row.names = FALSE
)


top_positive_profile <- largest_positive %>%
  
  select(
    ID,
    INDEX_CFI,
    INDEX_MEAN,
    INDEX_OWA,
    DIFF_CFI_MEAN,
    all_of(
      names(
        constructs_base
      )
    ),
    all_of(
      names(
        domain_scores
      )
    )
  )


top_positive_profile$Dominant_Domain <-
  configuration_data$Dominant_Domain[
    match(
      top_positive_profile$ID,
      configuration_data$ID
    )
  ]


write.csv(
  top_positive_profile,
  file.path(
    out_path,
    "47_Top_Positive_Configuration_Profile.csv"
  ),
  row.names = FALSE
)


# ============================================================
# 49. RADAR DIAGNOSTIC
# ============================================================

high_row <-
  which.max(
    INDEX_STRUCTURED
  )


valid_rows <-
  which(
    INDEX_STRUCTURED > 0.1
  )


if (length(valid_rows) > 0) {
  
  low_row <-
    valid_rows[
      which.min(
        INDEX_STRUCTURED[
          valid_rows
        ]
      )
    ]
  
} else {
  
  low_row <-
    which.min(
      INDEX_STRUCTURED
    )
}


high_fit <-
  constructs_base[
    high_row,
    ,
    drop = FALSE
  ]


low_fit <-
  constructs_base[
    low_row,
    ,
    drop = FALSE
  ]


radar_data <- rbind(
  
  rep(
    1,
    ncol(
      constructs_base
    )
  ),
  
  rep(
    0,
    ncol(
      constructs_base
    )
  ),
  
  high_fit,
  
  low_fit
)


rownames(
  radar_data
) <- c(
  "Maximum",
  "Minimum",
  "High Fit Case",
  "Bottlenecked Case"
)


png(
  file.path(
    out_path,
    "48_Plot_Radar_Diagnostic.png"
  ),
  width = 900,
  height = 900
)


fmsb::radarchart(
  radar_data,
  plwd = 3,
  plty = 1,
  title =
    "Service Quality Profiles: High-Fit and Bottlenecked Cases"
)


dev.off()


# ============================================================
# 50. REPRODUCIBILITY INFORMATION
# ============================================================

# ------------------------------------------------------------
# R session information
# ------------------------------------------------------------

writeLines(
  capture.output(
    sessionInfo()
  ),
  file.path(
    out_path,
    "49_R_SessionInfo.txt"
  )
)


# ------------------------------------------------------------
# Package versions
# ------------------------------------------------------------

package_version_table <- data.frame(
  
  Package = required_packages,
  
  Version = sapply(
    required_packages,
    function(p) {
      
      as.character(
        packageVersion(p)
      )
    }
  )
)


write.csv(
  package_version_table,
  file.path(
    out_path,
    "50_Package_Versions.csv"
  ),
  row.names = FALSE
)


# ------------------------------------------------------------
# Analytical parameters
# ------------------------------------------------------------

analysis_parameters <- data.frame(
  
  Parameter = c(
    "Calibration method",
    "Baseline calibration anchors",
    "Baseline q",
    "Quantile sensitivity values",
    "Bootstrap replications",
    "Primary aggregation logic",
    "Domain aggregation",
    "System aggregation",
    "Primary benchmark 1",
    "Primary benchmark 2",
    "Additional benchmark"
  ),
  
  Value = c(
    
    "QCA direct fuzzy-set calibration",
    
    paste(
      BASE_ANCHORS,
      collapse = ", "
    ),
    
    BASE_Q,
    
    paste(
      QUANTILES,
      collapse = ", "
    ),
    
    BOOTSTRAP_R,
    
    "Theory-driven min / mean / quantile",
    
    "Minimum across domain constituents",
    
    "Maximum across domains",
    
    "Arithmetic mean",
    
    "OWA",
    
    "Geometric mean"
  )
)


write.csv(
  analysis_parameters,
  file.path(
    out_path,
    "51_Analysis_Parameters.csv"
  ),
  row.names = FALSE
)


# ============================================================
# 51. FINAL REVIEWER-RESPONSE SUMMARY TABLE
# ============================================================

reviewer_response_summary <- data.frame(
  
  Analysis = c(
    
    "Fuzzy calibration",
    
    "Quantile sensitivity",
    
    "Calibration anchor sensitivity",
    
    "Spearman correlation",
    
    "Kendall tau",
    
    "RMSE",
    
    "MAE",
    
    "Rank-change analysis",
    
    "Reclassification",
    
    "Configuration-specific discrepancy",
    
    "Bottleneck analysis",
    
    "Weight sensitivity",
    
    "Alternative benchmark",
    
    "Bootstrap uncertainty",
    
    "Axiomatic validation",
    
    "Reproducibility"
  ),
  
  Included = c(
    
    TRUE,
    
    TRUE,
    
    TRUE,
    
    TRUE,
    
    TRUE,
    
    TRUE,
    
    TRUE,
    
    TRUE,
    
    TRUE,
    
    TRUE,
    
    TRUE,
    
    TRUE,
    
    TRUE,
    
    TRUE,
    
    TRUE,
    
    TRUE
  ),
  
  Output_File = c(
    
    "01_Fuzzy_Items_ItemLevel.csv",
    
    "06_Quantile_Sensitivity_Indices.csv",
    
    "08_Anchor_Sensitivity_Indices.csv",
    
    "11_Spearman_Correlations.csv",
    
    "12_Kendall_Correlations.csv",
    
    "13_Benchmark_Comparison_Metrics.csv",
    
    "13_Benchmark_Comparison_Metrics.csv",
    
    "15_Rank_Change_Summary.csv",
    
    "18_Reclassification_Summary.csv",
    
    "21_Configuration_Interpretation.csv",
    
    "23_Domain_Bottleneck_Frequency.csv",
    
    "29_Weighting_Sensitivity.csv",
    
    "13_Benchmark_Comparison_Metrics.csv",
    
    "31_Bootstrap_95CI_Summary.csv",
    
    "34_Axiomatic_Validation_Summary.csv",
    
    "49_R_SessionInfo.txt"
  )
)


write.csv(
  reviewer_response_summary,
  file.path(
    out_path,
    "52_Reviewer_Response_Analysis_Summary.csv"
  ),
  row.names = FALSE
)


# ============================================================
# 52. FINAL CONSOLE SUMMARY
# ============================================================

cat("\n")
cat("============================================================\n")
cat("       REVISED CFI ANALYSIS COMPLETED SUCCESSFULLY\n")
cat("============================================================\n")

cat("\nBaseline CFI:")
cat(
  "\nMean = ",
  round(
    mean(
      INDEX_STRUCTURED,
      na.rm = TRUE
    ),
    4
  )
)

cat(
  "\nSD = ",
  round(
    sd(
      INDEX_STRUCTURED,
      na.rm = TRUE
    ),
    4
  )
)

cat(
  "\nMinimum = ",
  round(
    min(
      INDEX_STRUCTURED,
      na.rm = TRUE
    ),
    4
  )
)

cat(
  "\nMaximum = ",
  round(
    max(
      INDEX_STRUCTURED,
      na.rm = TRUE
    ),
    4
  )
)


cat("\n\nCFI vs Mean:")
cat(
  "\nSpearman = ",
  round(
    cor(
      INDEX_STRUCTURED,
      INDEX_MEAN,
      method = "spearman",
      use = "complete.obs"
    ),
    4
  )
)

cat(
  "\nKendall = ",
  round(
    cor(
      INDEX_STRUCTURED,
      INDEX_MEAN,
      method = "kendall",
      use = "complete.obs"
    ),
    4
  )
)

cat(
  "\nRMSE = ",
  round(
    rmse_function(
      INDEX_STRUCTURED,
      INDEX_MEAN
    ),
    4
  )
)

cat(
  "\nMAE = ",
  round(
    mae_function(
      INDEX_STRUCTURED,
      INDEX_MEAN
    ),
    4
  )
)

cat(
  "\nPercent rank changed = ",
  round(
    mean(
      rank_cfi != rank_mean,
      na.rm = TRUE
    ) * 100,
    2
  ),
  "%"
)


cat(
  "\n\nCFI vs OWA:"
)

cat(
  "\nSpearman = ",
  round(
    cor(
      INDEX_STRUCTURED,
      INDEX_OWA,
      method = "spearman",
      use = "complete.obs"
    ),
    4
  )
)

cat(
  "\nKendall = ",
  round(
    cor(
      INDEX_STRUCTURED,
      INDEX_OWA,
      method = "kendall",
      use = "complete.obs"
    ),
    4
  )
)


cat(
  "\n\nCFI vs Entropy-weighted CFI:"
)

cat(
  "\nSpearman = ",
  round(
    weighting_sensitivity$Spearman,
    4
  )
)

cat(
  "\nKendall = ",
  round(
    weighting_sensitivity$Kendall,
    4
  )
)

cat(
  "\nMean absolute rank change = ",
  round(
    weighting_sensitivity$Mean_Absolute_Rank_Change,
    2
  )
)


cat(
  "\n\nBootstrap replications = ",
  BOOTSTRAP_R
)


cat(
  "\nResults saved to:\n",
  out_path
)

cat("\n")
cat("============================================================\n")
cat("                  END OF ANALYSIS\n")
cat("============================================================\n")


save_csv <- function(x, name, ...) {
  write.csv(x, file.path(out_path, name), ...)
}

# ------------------------------------------------------------
# 53.1 Calibrated overall satisfaction outcome
# ------------------------------------------------------------

if (!is.numeric(data$Overall)) {
  stop("Overall must be numeric and coded from 1 to 5.")
}
if (!all(is.na(data$Overall) | data$Overall %in% 1:5)) {
  stop("Overall contains values outside the expected 1-5 scale.")
}

sat <- QCA::calibrate(data$Overall, thresholds = BASE_ANCHORS)

# ------------------------------------------------------------
# 53.2 Necessity analysis
# ------------------------------------------------------------

nec <- c(
  "CONSTRUCTS",
  capture.output(
    print(QCA::pof(constructs_base, sat, relation = "necessity"))
  ),
  "DOMAINS",
  capture.output(
    print(QCA::pof(domain_scores, sat, relation = "necessity"))
  )
)

writeLines(nec, file.path(out_path, "53_Necessity.txt"))
print(nec)

# ------------------------------------------------------------
# 53.3 Sufficiency / equifinality analysis
# ------------------------------------------------------------

cat(
  "\nPercentage of domain scores exactly 0.5:\n"
)
print(
  round(
    100 * colMeans(abs(domain_scores - 0.5) < 1e-9, na.rm = TRUE),
    1
  )
)

qd <- data.frame(domain_scores, SAT = as.numeric(sat))

suff <- tryCatch({
  tt <- QCA::truthTable(
    qd,
    outcome = "SAT",
    conditions = names(domain_scores),
    incl.cut = 0.80,
    n.cut = 5
  )
  c(
    capture.output(print(tt)),
    capture.output(print(QCA::minimize(tt, details = TRUE)))
  )
}, error = function(e) {
  paste("No solution or truth-table error:", conditionMessage(e))
})

writeLines(suff, file.path(out_path, "54_Sufficiency.txt"))
print(suff)

# ------------------------------------------------------------
# 53.4 Incremental association beyond the compensatory mean
# ------------------------------------------------------------

d <- data.frame(
  y = ordered(data$Overall, levels = 1:5),
  m = INDEX_MEAN,
  cfi = INDEX_STRUCTURED
)
d <- d[complete.cases(d), , drop = FALSE]

if (nrow(d) == 0L || nlevels(droplevels(d$y)) < 2L) {
  warning("Incremental ordinal regression not estimated: insufficient complete outcome variation.")
} else {
  d$y <- droplevels(d$y)
  
  m0 <- MASS::polr(y ~ m, data = d, Hess = TRUE)
  m1 <- MASS::polr(y ~ m + cfi, data = d, Hess = TRUE)
  
  inc <- c(
    "Nested model comparison:",
    capture.output(print(anova(m0, m1))),
    "AIC:",
    capture.output(print(AIC(m0, m1))),
    "Full model summary:",
    capture.output(print(summary(m1)))
  )
  
  writeLines(inc, file.path(out_path, "55_Incremental_Validity.txt"))
  print(inc)
}

# ------------------------------------------------------------
# 53.5 Tie-aware bottleneck and dominant-domain shares
# ------------------------------------------------------------

share <- function(hit) {
  hit <- as.matrix(hit)
  row_totals <- rowSums(hit, na.rm = TRUE)
  proportions <- hit / ifelse(row_totals == 0, NA_real_, row_totals)
  colMeans(proportions, na.rm = TRUE) * 100
}

tie_share <- function(X, f = min) {
  X <- as.matrix(X)
  target <- apply(X, 1, f, na.rm = TRUE)
  hit <- abs(sweep(X, 1, target, "-")) < 1e-12
  hit[!is.finite(X)] <- FALSE
  share(hit)
}

as_table <- function(x) {
  data.frame(
    Name = names(x),
    Percent = as.numeric(x),
    row.names = NULL
  )
}

tie_tables <- list(
  Limiting_Domain = tie_share(domain_scores, min),
  Dominant_Domain = tie_share(domain_scores, max),
  Reliability = tie_share(fuzzy_items[, reliability_items, drop = FALSE]),
  Staff = tie_share(fuzzy_items[, staff_items, drop = FALSE]),
  Safety = tie_share(fuzzy_items[, safety_items, drop = FALSE]),
  Access_Necessary = tie_share(fuzzy_items[, access_necessary, drop = FALSE])
)

# Binding construct: a construct attaining the CFI value within a
# domain that also attains the maximum domain score.
binding <- sapply(names(constructs_base), function(cn) {
  dom <- names(domains)[vapply(domains, function(v) cn %in% v, logical(1))]
  if (length(dom) != 1L) {
    return(rep(FALSE, nrow(constructs_base)))
  }
  abs(domain_scores[[dom]] - INDEX_STRUCTURED) < 1e-12 &
    abs(constructs_base[[cn]] - INDEX_STRUCTURED) < 1e-12
})

if (is.null(dim(binding))) {
  binding <- matrix(binding, ncol = 1)
  colnames(binding) <- names(constructs_base)[1]
}

tie_tables$Binding_Construct <- share(binding)

for (nm in names(tie_tables)) {
  save_csv(
    as_table(tie_tables[[nm]]),
    paste0("56_TieAware_", nm, ".csv"),
    row.names = FALSE
  )
}
print(tie_tables)

# ------------------------------------------------------------
# 53.6 Bland-Altman summaries and plots
# ------------------------------------------------------------

benchmarks <- list(
  Mean = INDEX_MEAN,
  OWA = INDEX_OWA,
  GeoMean = INDEX_GEOMEAN
)

ba <- do.call(rbind, lapply(names(benchmarks), function(nm) {
  diff <- INDEX_STRUCTURED - benchmarks[[nm]]
  avg <- (INDEX_STRUCTURED + benchmarks[[nm]]) / 2
  ok <- is.finite(diff) & is.finite(avg)
  
  bias <- mean(diff[ok])
  sd_diff <- sd(diff[ok])
  loa <- bias + c(-1.96, 1.96) * sd_diff
  
  png(
    file.path(out_path, paste0("57_BlandAltman_", nm, ".png")),
    width = 2400, height = 1800, res = 300
  )
  plot(
    avg[ok], diff[ok],
    xlab = "Average of the two indices",
    ylab = paste("CFI -", nm),
    ylim = range(c(diff[ok], loa), na.rm = TRUE)
  )
  abline(h = c(bias, loa), lty = c(1, 2, 2))
  dev.off()
  
  data.frame(
    Benchmark = nm,
    N = sum(ok),
    Bias = bias,
    Lower_LoA = loa[1],
    Upper_LoA = loa[2]
  )
}))

save_csv(ba, "57_BlandAltman_Summary.csv", row.names = FALSE)
print(ba)

# ------------------------------------------------------------
# 53.7 Bootstrap confidence intervals for rank correlations
# ------------------------------------------------------------

set.seed(20261007)

rho <- function(x, y) {
  ok <- is.finite(x) & is.finite(y)
  if (sum(ok) < 3L || length(unique(x[ok])) < 2L ||
      length(unique(y[ok])) < 2L) {
    return(NA_real_)
  }
  cor(x[ok], y[ok], method = "spearman")
}

stat <- function(i) {
  c(
    CFI_vs_Mean = rho(INDEX_STRUCTURED[i], INDEX_MEAN[i]),
    CFI_vs_OWA = rho(INDEX_STRUCTURED[i], INDEX_OWA[i]),
    CFI_vs_GeoMean = rho(INDEX_STRUCTURED[i], INDEX_GEOMEAN[i]),
    CFI_vs_Sat = rho(INDEX_STRUCTURED[i], data$Overall[i]),
    Mean_vs_Sat = rho(INDEX_MEAN[i], data$Overall[i]),
    Diff_CFI_Mean_Sat =
      rho(INDEX_STRUCTURED[i], data$Overall[i]) -
      rho(INDEX_MEAN[i], data$Overall[i])
  )
}

n_boot_data <- nrow(data)
boot_cor <- replicate(
  BOOTSTRAP_R,
  stat(sample.int(n_boot_data, replace = TRUE))
)

point_estimates <- stat(seq_len(n_boot_data))

ci <- data.frame(
  Statistic = names(point_estimates),
  Estimate = as.numeric(point_estimates),
  Lower = apply(boot_cor, 1, quantile, probs = 0.025, na.rm = TRUE),
  Upper = apply(boot_cor, 1, quantile, probs = 0.975, na.rm = TRUE),
  row.names = NULL
)

save_csv(ci, "58_Bootstrap_Correlation_CI.csv", row.names = FALSE)
print(ci)

# ------------------------------------------------------------
# 53.8 Corrected anchor sensitivity plot and summary references
# ------------------------------------------------------------

ggplot2::ggsave(
  file.path(out_path, "42_Plot_Anchor_Sensitivity.png"),
  p_anchor + ggplot2::aes(colour = AnchorSet),
  width = 9, height = 6
)


if (exists("reviewer_response_summary")) {
  reviewer_response_summary$Output_File[
    reviewer_response_summary$Analysis == "Calibration anchor sensitivity"
  ] <- "09_Anchor_Sensitivity_Metrics.csv"
  
  save_csv(
    reviewer_response_summary,
    "52_Reviewer_Response_Analysis_Summary.csv",
    row.names = FALSE
  )
}

# Display reclassification results. NaN percentages can occur
# when tertile cut-points are tied and classes cannot be formed.
if (exists("reclassification_summary")) {
  print(reclassification_summary)
}

cat("\nAdditional reviewer-response analyses completed.\n")
