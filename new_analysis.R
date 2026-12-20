
# ============================================================
# TRNG BITSTREAM ANALYSIS
# Dataset: LSB + Von Neumann extracted output
# ============================================================

# ----------------------------
# 1. CONFIGURATION
# ----------------------------

# Select dataset_001.txt when prompted
input_file <- file.choose()

# Output directory
output_dir <- "bitstream_results"
dir.create(output_dir, showWarnings = FALSE)

MAX_LAG <- 100
BLOCK_SIZE <- 100000

# ----------------------------
# 2. LOAD AND VALIDATE DATA
# ----------------------------

cat("Loading bitstream...\n")

lines <- readLines(input_file, warn = FALSE)
bit_string <- paste0(lines, collapse = "")

# Remove whitespace
bit_string <- gsub("[[:space:]]", "", bit_string)

# Validate
if (!grepl("^[01]+$", bit_string)) {
  stop("Dataset contains characters other than 0 and 1.")
}

bits <- as.integer(charToRaw(bit_string)) - 48L

N <- length(bits)

if (N < 1000) {
  stop("Dataset is too small for this analysis.")
}

cat("Total bits:", format(N, big.mark = ","), "\n")

# ----------------------------
# 3. BIT DISTRIBUTION
# ----------------------------

cat("\n--- BIT DISTRIBUTION ---\n")

zeros <- sum(bits == 0)
ones  <- sum(bits == 1)

p0 <- zeros / N
p1 <- ones / N

bit_balance <- data.frame(
  Bit = c("0", "1"),
  Count = c(zeros, ones),
  Proportion = c(p0, p1),
  Percentage = c(p0, p1) * 100
)

print(bit_balance)

# Exact binomial test against a fair 50:50 distribution
balance_test <- binom.test(
  ones,
  N,
  p = 0.5
)

cat("\nBinomial test:\n")
print(balance_test)

write.csv(
  bit_balance,
  file.path(output_dir, "bit_distribution.csv"),
  row.names = FALSE
)

# Plot bit distribution
png(file.path(output_dir, "bit_distribution.png"),
    width = 1200, height = 800)

barplot(
  c(zeros, ones),
  names.arg = c("Zeros (0)", "Ones (1)"),
  col = c("steelblue", "darkorange"),
  main = "Bit Distribution",
  ylab = "Number of bits"
)

dev.off()

# ----------------------------
# 4. PAIR FREQUENCIES
# ----------------------------

cat("\n--- PAIR FREQUENCIES ---\n")

# Adjacent, overlapping pairs:
# (bit 1, bit 2), (bit 2, bit 3), ...

pair_code <- bits[-N] * 2L + bits[-1]

pair_counts <- tabulate(
  pair_code + 1L,
  nbins = 4
)

pair_names <- c("00", "01", "10", "11")

pair_table <- data.frame(
  Pair = pair_names,
  Count = pair_counts,
  Proportion = pair_counts / (N - 1),
  Percentage = pair_counts / (N - 1) * 100
)

print(pair_table)

# Contingency table:
# Rows = first bit, columns = second bit
pair_matrix <- matrix(
  pair_counts,
  nrow = 2,
  byrow = TRUE,
  dimnames = list(
    First_Bit = c("0", "1"),
    Second_Bit = c("0", "1")
  )
)

cat("\nPair independence chi-square test:\n")

pair_test <- chisq.test(
  pair_matrix,
  correct = FALSE
)

print(pair_test)

write.csv(
  pair_table,
  file.path(output_dir, "pair_frequencies.csv"),
  row.names = FALSE
)

# Pair frequency plot
png(file.path(output_dir, "pair_frequencies.png"),
    width = 1200, height = 800)

barplot(
  pair_counts,
  names.arg = pair_names,
  col = "steelblue",
  main = "Adjacent Pair Frequencies",
  ylab = "Frequency"
)

dev.off()

# ----------------------------
# 5. AUTOCORRELATION
# ----------------------------

cat("\n--- AUTOCORRELATION ---\n")

# Convert bits to -0.5 / +0.5
# Centering makes the correlation calculation explicit.
x <- bits - mean(bits)

autocorrelation <- numeric(MAX_LAG)

for (lag in seq_len(MAX_LAG)) {
  autocorrelation[lag] <-
    sum(x[1:(N - lag)] * x[(lag + 1):N]) /
    sum(x^2)
}

acf_table <- data.frame(
  Lag = seq_len(MAX_LAG),
  Autocorrelation = autocorrelation
)

print(head(acf_table, 15))

# Approximate 95% white-noise bounds
acf_bound <- 1.96 / sqrt(N)

cat("\nApproximate 95% bounds:",
    round(-acf_bound, 6), "to",
    round(acf_bound, 6), "\n")

write.csv(
  acf_table,
  file.path(output_dir, "autocorrelation.csv"),
  row.names = FALSE
)

# ACF plot
png(file.path(output_dir, "autocorrelation.png"),
    width = 1400, height = 800)

plot(
  acf_table$Lag,
  acf_table$Autocorrelation,
  type = "h",
  xlab = "Lag",
  ylab = "Autocorrelation",
  main = "Bitstream Autocorrelation",
  ylim = range(c(
    acf_table$Autocorrelation,
    -acf_bound,
    acf_bound
  ))
)

abline(h = 0, col = "black")
abline(h = c(-acf_bound, acf_bound),
       col = "red", lty = 2)

dev.off()

# ----------------------------
# 6. RUNS TEST
# ----------------------------

cat("\n--- RUNS TEST ---\n")

# A run is a consecutive sequence of identical bits.
runs <- 1L + sum(bits[-1] != bits[-N])

expected_runs <- 1 + (2 * zeros * ones) / N

variance_runs <- (
  2 * zeros * ones *
    (2 * zeros * ones - N)
) / (N^2 * (N - 1))

z_runs <- (runs - expected_runs) /
  sqrt(variance_runs)

p_runs <- 2 * pnorm(-abs(z_runs))

runs_results <- data.frame(
  Total_Runs = runs,
  Expected_Runs = expected_runs,
  Z_Score = z_runs,
  P_Value = p_runs
)

print(runs_results)

write.csv(
  runs_results,
  file.path(output_dir, "runs_test.csv"),
  row.names = FALSE
)

# ----------------------------
# 7. LJUNG-BOX TEST
# ----------------------------

cat("\n--- LJUNG-BOX TEST ---\n")

# Tests whether autocorrelations up to MAX_LAG
# are jointly consistent with zero.

ljung_box <- Box.test(
  x,
  lag = MAX_LAG,
  type = "Ljung-Box",
  fitdf = 0
)

print(ljung_box)

capture.output(
  ljung_box,
  file = file.path(output_dir, "ljung_box_test.txt")
)

# ----------------------------
# 8. BLOCK-WISE BIT BALANCE
# ----------------------------

cat("\n--- BLOCK-WISE BIT BALANCE ---\n")

num_blocks <- floor(N / BLOCK_SIZE)

if (num_blocks >= 1) {
  
  usable_N <- num_blocks * BLOCK_SIZE
  
  block_matrix <- matrix(
    bits[1:usable_N],
    nrow = BLOCK_SIZE,
    ncol = num_blocks
  )
  
  block_ones <- colSums(block_matrix)
  
  block_results <- data.frame(
    Block = seq_len(num_blocks),
    Ones = block_ones,
    Zeros = BLOCK_SIZE - block_ones,
    Ones_Percentage = block_ones / BLOCK_SIZE * 100
  )
  
  print(head(block_results, 20))
  
  write.csv(
    block_results,
    file.path(output_dir, "block_balance.csv"),
    row.names = FALSE
  )
  
  png(file.path(output_dir, "block_balance.png"),
      width = 1400, height = 800)
  
  plot(
    block_results$Block,
    block_results$Ones_Percentage,
    type = "l",
    xlab = "Block",
    ylab = "Percentage of ones",
    main = paste(
      "Block-wise Bit Balance:",
      format(BLOCK_SIZE, big.mark = ","),
      "bits per block"
    )
  )
  
  abline(h = 50, col = "red", lty = 2)
  
  dev.off()
}

# ----------------------------
# 9. SAVE SUMMARY
# ----------------------------

summary_text <- c(
  "TRNG BITSTREAM ANALYSIS",
  "=======================",
  paste("Dataset:", basename(input_file)),
  paste("Total bits:", N),
  "",
  "BIT DISTRIBUTION",
  paste("Zeros:", zeros),
  paste("Ones:", ones),
  paste("Zero proportion:", p0),
  paste("One proportion:", p1),
  paste("Binomial p-value:", balance_test$p.value),
  "",
  "PAIR FREQUENCIES",
  capture.output(print(pair_table)),
  paste("Pair independence p-value:", pair_test$p.value),
  "",
  "AUTOCORRELATION",
  paste("Lag-1:", autocorrelation[1]),
  paste("Maximum absolute ACF:",
        max(abs(autocorrelation))),
  paste("95% approximate bound:", acf_bound),
  "",
  "RUNS TEST",
  paste("Observed runs:", runs),
  paste("Expected runs:", expected_runs),
  paste("Z-score:", z_runs),
  paste("P-value:", p_runs),
  "",
  "LJUNG-BOX TEST",
  capture.output(print(ljung_box))
)

writeLines(
  summary_text,
  file.path(output_dir, "analysis_summary.txt")
)

cat("\n====================================\n")
cat("ANALYSIS COMPLETE\n")
cat("Results saved in:", output_dir, "\n")
cat("====================================\n")

