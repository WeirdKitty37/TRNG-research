
# ============================================================
# ZENER DIODE TRUE RANDOM NUMBER GENERATOR
# RAW VOLTAGE / ADC STATISTICAL ANALYSIS
#
# Project: TRNG-research
# Circuit: Circuit-1
# Acquisition: Raw_Voltage
#
# Analyses:
# 01. Raw ADC distribution
# 02. Time-series analysis
# 03. Autocorrelation function
# 04. Power spectral density
# 05. LSB bias and autocorrelation
# 06. Von Neumann extraction
# 07. Acquisition comparison
# ============================================================


# ============================================================
# 0. INITIALIZATION
# ============================================================

# Required packages
packages <- c(
  "ggplot2",
  "dplyr",
  "tidyr",
  "moments",
  "gridExtra"
)

for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p)
  }
  library(p, character.only = TRUE)
}
# Current working directory
project_root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)

cat("Working directory:", project_root, "\n")

# Dataset directory is the current directory
data_dir <- project_root

# Project root is three levels up from Raw_Voltage
project_root <- normalizePath(
  file.path(data_dir, "..", ".."),
  winslash = "/",
  mustWork = TRUE
)

# Output directories at project root
plot_dir <- file.path(project_root, "plots")
result_dir <- file.path(project_root, "results")

dir.create(plot_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(result_dir, showWarnings = FALSE, recursive = TRUE)

# Input files
file1 <- file.path(data_dir, "zener_raw_run_001.csv")
file2 <- file.path(data_dir, "zener_raw_run_002.csv")

# Verify paths
cat("Project root:", project_root, "\n")
cat("Dataset directory:", data_dir, "\n")

stopifnot(file.exists(file1), file.exists(file2))

cat("Both datasets found successfully!\n")

stopifnot(file.exists(file1), file.exists(file2))


# ============================================================
# 1. LOAD AND VALIDATE DATA
# ============================================================

run1 <- read.csv(file1)
run2 <- read.csv(file2)

datasets <- list(
  Run_1 = run1,
  Run_2 = run2
)

required_columns <- c(
  "sample_index",
  "timestamp_us",
  "raw_adc"
)

for (n in names(datasets)) {
  
  d <- datasets[[n]]
  
  if (!all(required_columns %in% names(d))) {
    stop(paste("Missing required columns in", n))
  }
  
  if (anyNA(d[, required_columns])) {
    stop(paste("Missing values detected in", n))
  }
  
  if (!is.numeric(d$raw_adc)) {
    stop(paste("raw_adc must be numeric in", n))
  }
  
  if (any(!is.finite(d$raw_adc))) {
    stop(paste("Non-finite ADC readings in", n))
  }
  
  if (nrow(d) < 3) {
    stop(paste("Insufficient samples in", n))
  }
}

cat("\n========== DATASET INFORMATION ==========\n")

for (n in names(datasets)) {
  
  d <- datasets[[n]]
  
  cat("\n", n, "\n")
  cat("Samples:", nrow(d), "\n")
  cat("ADC minimum:", min(d$raw_adc), "\n")
  cat("ADC maximum:", max(d$raw_adc), "\n")
  cat("Mean ADC:", mean(d$raw_adc), "\n")
  
  dt <- diff(d$timestamp_us)
  
  cat("Median sampling interval (us):",
      median(dt), "\n")
  
  cat("Estimated sampling frequency (Hz):",
      1e6 / median(dt), "\n")
}


# ============================================================
# 2. RAW ADC DISTRIBUTION
# ============================================================

distribution_stats <- bind_rows(
  lapply(names(datasets), function(n) {
    
    x <- datasets[[n]]$raw_adc
    
    data.frame(
      Run = n,
      Samples = length(x),
      Mean = mean(x),
      Median = median(x),
      SD = sd(x),
      Variance = var(x),
      Minimum = min(x),
      Maximum = max(x),
      Range = diff(range(x)),
      Skewness = moments::skewness(x),
      Kurtosis = moments::kurtosis(x),
      Excess_Kurtosis = moments::kurtosis(x) - 3
    )
  })
)

print(distribution_stats)

write.csv(
  distribution_stats,
  file.path(result_dir, "01_distribution_statistics.csv"),
  row.names = FALSE
)

combined <- bind_rows(
  lapply(names(datasets), function(n) {
    data.frame(
      ADC = datasets[[n]]$raw_adc,
      Run = n
    )
  })
)

p_hist <- ggplot(
  combined,
  aes(x = ADC, fill = Run)
) +
  geom_histogram(
    aes(y = after_stat(density)),
    bins = 60,
    alpha = 0.45,
    position = "identity"
  ) +
  geom_density(
    alpha = 0.15,
    linewidth = 0.8
  ) +
  labs(
    title = "Raw Zener ADC Distribution",
    subtitle = "Comparison of two independent acquisition files",
    x = "Raw ADC Counts",
    y = "Probability Density",
    fill = "Acquisition"
  ) +
  theme_minimal(base_size = 13)

print(p_hist)

ggsave(
  file.path(plot_dir, "01_adc_distribution.png"),
  p_hist,
  width = 10,
  height = 6,
  dpi = 300
)


# ============================================================
# 3. TIME SERIES ANALYSIS
# ============================================================

time_data <- bind_rows(
  lapply(names(datasets), function(n) {
    
    d <- datasets[[n]]
    
    data.frame(
      Time_s = (d$timestamp_us - d$timestamp_us[1]) / 1e6,
      Sample = d$sample_index,
      ADC = d$raw_adc,
      Run = n
    )
  })
)

p_time <- ggplot(
  time_data,
  aes(x = Time_s, y = ADC)
) +
  geom_line(linewidth = 0.25, alpha = 0.8) +
  facet_wrap(~Run, scales = "free_x") +
  labs(
    title = "Zener ADC Time Series",
    x = "Elapsed Time (seconds)",
    y = "ADC Counts"
  ) +
  theme_minimal(base_size = 13)

print(p_time)

ggsave(
  file.path(plot_dir, "02_time_series.png"),
  p_time,
  width = 11,
  height = 7,
  dpi = 300
)

# Moving average to investigate slow drift
for (n in names(datasets)) {
  
  d <- datasets[[n]]
  
  window <- 1000
  
  moving_mean <- stats::filter(
    d$raw_adc,
    rep(1 / window, window),
    sides = 2
  )
  
  drift_data <- data.frame(
    Sample = d$sample_index,
    ADC = d$raw_adc,
    Moving_Mean = as.numeric(moving_mean)
  )
  
  p_drift <- ggplot(
    drift_data,
    aes(x = Sample)
  ) +
    geom_line(
      aes(y = ADC),
      alpha = 0.2,
      linewidth = 0.2
    ) +
    geom_line(
      aes(y = Moving_Mean),
      linewidth = 0.8,
      na.rm = TRUE
    ) +
    labs(
      title = paste("Moving Average / Drift -", n),
      x = "Sample Index",
      y = "ADC Counts"
    ) +
    theme_minimal(base_size = 13)
  
  ggsave(
    file.path(plot_dir, paste0("03_drift_", n, ".png")),
    p_drift,
    width = 11,
    height = 6,
    dpi = 300
  )
}


# ============================================================
# 4. AUTOCORRELATION FUNCTION (ACF)
# ============================================================

acf_statistics <- list()

for (n in names(datasets)) {
  
  x <- datasets[[n]]$raw_adc
  
  ac <- acf(
    x,
    lag.max = 200,
    plot = FALSE
  )
  
  acf_values <- as.numeric(ac$acf)
  
  acf_statistics[[n]] <- data.frame(
    Run = n,
    Lag = 0:200,
    ACF = acf_values
  )
  
  p_acf <- ggplot(
    acf_statistics[[n]],
    aes(x = Lag, y = ACF)
  ) +
    geom_hline(
      yintercept = 0,
      color = "black"
    ) +
    geom_hline(
      yintercept = c(-1, 1) * 1.96 / sqrt(length(x)),
      linetype = "dashed"
    ) +
    geom_segment(
      aes(xend = Lag, yend = 0)
    ) +
    labs(
      title = paste("Raw ADC Autocorrelation -", n),
      x = "Lag (samples)",
      y = "Autocorrelation"
    ) +
    theme_minimal(base_size = 13)
  
  print(p_acf)
  
  ggsave(
    file.path(plot_dir, paste0("04_acf_", n, ".png")),
    p_acf,
    width = 10,
    height = 6,
    dpi = 300
  )
  
  cat(
    "\n", n,
    "Lag-1 ACF:",
    acf_values[2],
    "\n"
  )
}

write.csv(
  bind_rows(acf_statistics),
  file.path(result_dir, "02_acf_values.csv"),
  row.names = FALSE
)


# ============================================================
# 5. POWER SPECTRAL DENSITY (PSD)
# ============================================================

for (n in names(datasets)) {
  
  d <- datasets[[n]]
  
  x <- d$raw_adc
  
  # Detrend before PSD estimation
  x_detrended <- residuals(
    lm(x ~ seq_along(x))
  )
  
  # Use median timestamp interval to estimate
  # the sampling frequency
  fs <- 1e6 / median(diff(d$timestamp_us))
  
  psd <- spectrum(
    x_detrended,
    spans = c(7, 7),
    taper = 0.1,
    detrend = FALSE,
    demean = FALSE,
    plot = FALSE
  )
  
  psd_data <- data.frame(
    Frequency_Hz = psd$freq * fs,
    PSD = psd$spec
  )
  
  p_psd <- ggplot(
    psd_data,
    aes(x = Frequency_Hz, y = PSD)
  ) +
    geom_line(linewidth = 0.5) +
    scale_y_log10() +
    labs(
      title = paste("Power Spectral Density -", n),
      x = "Frequency (Hz)",
      y = "Spectral Density (log scale)"
    ) +
    theme_minimal(base_size = 13)
  
  print(p_psd)
  
  ggsave(
    file.path(plot_dir, paste0("05_psd_", n, ".png")),
    p_psd,
    width = 10,
    height = 6,
    dpi = 300
  )
}


# ============================================================
# 6. LSB BIAS AND AUTOCORRELATION
# ============================================================

lsb_results <- list()

for (n in names(datasets)) {
  
  x <- datasets[[n]]$raw_adc
  
  # Extract least significant bit
  bits <- as.integer(x %% 2)
  
  ones <- sum(bits == 1)
  zeros <- sum(bits == 0)
  
  proportion_ones <- mean(bits)
  
  # Lag-1 serial correlation
  lag1_correlation <- cor(
    bits[-length(bits)],
    bits[-1]
  )
  
  # Exact binomial test for marginal balance
  balance_test <- binom.test(
    ones,
    length(bits),
    p = 0.5
  )
  
  lsb_results[[n]] <- data.frame(
    Run = n,
    Total_Bits = length(bits),
    Zeros = zeros,
    Ones = ones,
    Ones_Proportion = proportion_ones,
    Bias_From_0.5 = proportion_ones - 0.5,
    Lag1_Correlation = lag1_correlation,
    Binomial_P_Value = balance_test$p.value
  )
  
  # LSB autocorrelation plot
  ac <- acf(
    bits,
    lag.max = 100,
    plot = FALSE
  )
  
  acf_df <- data.frame(
    Lag = 0:100,
    ACF = as.numeric(ac$acf)
  )
  
  p_lsb <- ggplot(
    acf_df,
    aes(x = Lag, y = ACF)
  ) +
    geom_hline(yintercept = 0) +
    geom_hline(
      yintercept = c(-1, 1) * 1.96 / sqrt(length(bits)),
      linetype = "dashed"
    ) +
    geom_segment(
      aes(xend = Lag, yend = 0)
    ) +
    labs(
      title = paste("LSB Autocorrelation -", n),
      x = "Lag (bits)",
      y = "Autocorrelation"
    ) +
    theme_minimal(base_size = 13)
  
  print(p_lsb)
  
  ggsave(
    file.path(plot_dir, paste0("06_lsb_acf_", n, ".png")),
    p_lsb,
    width = 10,
    height = 6,
    dpi = 300
  )
  
  cat("\nLSB ANALYSIS:", n, "\n")
  print(lsb_results[[n]])
}

lsb_summary <- bind_rows(lsb_results)

write.csv(
  lsb_summary,
  file.path(result_dir, "03_lsb_statistics.csv"),
  row.names = FALSE
)


# ============================================================
# 7. VON NEUMANN EXTRACTION
# ============================================================

von_neumann <- function(bits) {
  
  # Discard final bit if input length is odd
  usable_length <- length(bits) -
    (length(bits) %% 2)
  
  if (usable_length == 0) {
    stop("Insufficient bits for Von Neumann extraction.")
  }
  
  pairs <- matrix(
    bits[seq_len(usable_length)],
    ncol = 2,
    byrow = TRUE
  )
  
  # 00 and 11 discarded
  # 01 -> 0
  # 10 -> 1
  
  accepted <- pairs[, 1] != pairs[, 2]
  
  output <- as.integer(
    pairs[accepted, 1]
  )
  
  statistics <- data.frame(
    Input_Bits = usable_length,
    Input_Pairs = nrow(pairs),
    Accepted_Pairs = sum(accepted),
    Discarded_Pairs = sum(!accepted),
    Output_Bits = length(output),
    Zeros = sum(output == 0),
    Ones = sum(output == 1),
    Output_Ones_Proportion = if (length(output) > 0)
      mean(output) else NA_real_,
    Extraction_Efficiency = length(output) / usable_length,
    Pair_Acceptance_Rate = mean(accepted)
  )
  
  list(
    bits = output,
    statistics = statistics
  )
}

vn_results <- list()

for (n in names(datasets)) {
  
  raw_bits <- as.integer(
    datasets[[n]]$raw_adc %% 2
  )
  
  vn <- von_neumann(raw_bits)
  
  vn_results[[n]] <- vn
  
  cat("\nVON NEUMANN RESULTS:", n, "\n")
  print(vn$statistics)
  
  # Export extracted bitstream
  write.table(
    vn$bits,
    file.path(
      result_dir,
      paste0("von_neumann_", n, ".txt")
    ),
    row.names = FALSE,
    col.names = FALSE,
    quote = FALSE
  )
}

vn_summary <- bind_rows(
  lapply(names(vn_results), function(n) {
    cbind(
      Run = n,
      vn_results[[n]]$statistics
    )
  })
)

write.csv(
  vn_summary,
  file.path(result_dir, "04_von_neumann_statistics.csv"),
  row.names = FALSE
)


# ============================================================
# 8. ACQUISITION COMPARISON
# ============================================================

comparison <- distribution_stats %>%
  left_join(
    lsb_summary,
    by = "Run"
  ) %>%
  left_join(
    vn_summary,
    by = "Run"
  )

write.csv(
  comparison,
  file.path(result_dir, "05_acquisition_comparison.csv"),
  row.names = FALSE
)

cat("\n========== ACQUISITION COMPARISON ==========\n")
print(comparison)

# Compare raw ADC means
mean_test <- t.test(
  run1$raw_adc,
  run2$raw_adc
)

cat("\nWelch two-sample t-test:\n")
print(mean_test)

# Compare variance
variance_test <- var.test(
  run1$raw_adc,
  run2$raw_adc
)

cat("\nVariance comparison:\n")
print(variance_test)

# Compare LSB proportions
lsb_contingency <- matrix(
  c(
    sum(run1$raw_adc %% 2 == 0),
    sum(run1$raw_adc %% 2 == 1),
    sum(run2$raw_adc %% 2 == 0),
    sum(run2$raw_adc %% 2 == 1)
  ),
  nrow = 2,
  byrow = TRUE
)

rownames(lsb_contingency) <- c("Run_1", "Run_2")
colnames(lsb_contingency) <- c("Zero", "One")

cat("\nLSB comparison:\n")
print(lsb_contingency)

print(
  chisq.test(lsb_contingency)
)

# Check sample-index overlap
overlap <- intersect(
  run1$sample_index,
  run2$sample_index
)

cat(
  "\nOverlapping sample indices:",
  length(overlap),
  "\n"
)


# ============================================================
# 9. EXPORT SESSION INFORMATION
# ============================================================

writeLines(
  capture.output(sessionInfo()),
  file.path(result_dir, "session_info.txt")
)

cat("\n============================================\n")
cat("ZENER RNG ANALYSIS COMPLETED\n")
cat("============================================\n")

cat("\nPlots saved in:\n", plot_dir, "\n")
cat("\nResults saved in:\n", result_dir, "\n")
