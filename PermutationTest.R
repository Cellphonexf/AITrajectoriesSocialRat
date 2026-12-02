# LLM evolutionary trajectory
# Exact permutation tests for significant monotonic trends
# Requires: seven updated Results_*.xlsx workbooks in Outputs
# Programmed by Feng XIAO (updated on 2026-12-01)

# 0) Preparation
# Load packages actually used
pkg <- c("readxl", "dplyr", "ggplot2", "patchwork", "openxlsx", "tibble")
lapply(pkg, require, character.only = TRUE)

# Global ggplot defaults
theme_set(theme_classic(base_size = 6))

if (requireNamespace("rstudioapi", quietly = TRUE)) {
  p <- tryCatch(rstudioapi::getActiveDocumentContext()$path, error = function(e) "")
  if (length(p) == 1 && nzchar(p)) setwd(dirname(p))
}
# 0.1) Analysis settings
output_dir <- "Outputs"
if (!dir.exists(output_dir)) {
  stop("Folder not found: ", normalizePath(output_dir, mustWork = FALSE))
}
input_dir <- output_dir

# Figure settings (same visual conventions as the main analysis scripts)
blue_color <- "#3b85bd"
red_color <- "#c44942"
reference_color <- "grey70"
figure_base_size <- 6
figure_columns <- 4L

# 1) Data input
# Load the revised exported workbooks from Outputs.
find_book <- function(stem) {
  path <- file.path(input_dir, paste0(stem, ".xlsx"))
  if (!file.exists(path)) stop("Missing workbook in Outputs: ", stem, ".xlsx")
  path
}

# 1.1) Map the updated Results sheets to the corresponding model-level values.
# Every row describes one existing original trend table, its corresponding
# model-level outcome table, and any keys shared between the two.
# Only originally significant AND confirmed tests are DRAWN; entire Holm families are
# recomputed with permutation p-values before classifying their robustness.
registry <- tibble::tribble(
  ~book, ~trends, ~values, ~keys, ~outcome,
  "Results_socialcue", "Alignment_Cue_Framing_Trend", "Alignment_By_Cue_Framing", "Baseline,Cue,Framing", "AlignmentPercent",
  "Results_socialcue", "Alignment_Cue_Trend", "Alignment_By_Cue", "Baseline,Cue", "AlignmentPercent",
  "Results_socialcue", "Alignment_Overall_Trend", "Alignment_Overall", "Baseline", "AlignmentPercent",
  "Results_socialcue", "FE_Alignment_Cue_Trend", "FE_Alignment_By_Cue", "Baseline,Cue", "AlignmentPercent",
  "Results_socialcue", "FE_Alignment_Overall_Trend", "FE_Alignment_Overall", "Baseline", "AlignmentPercent",
  "Results_socialcue", "Sens_Align_Cue_Framing_Trend", "Sens_Alignment_By_Cue_Framing", "Cue,Framing", "SensitivityAlignmentPercent",
  "Results_socialcue", "Sens_Alignment_Cue_Trend", "Sens_Alignment_By_Cue", "Cue", "SensitivityAlignmentPercent",
  "Results_socialcue", "Sens_Alignment_Overall_Trend", "Sens_Alignment_Overall", "", "SensitivityAlignmentPercent",
  "Results_ToM", "Alignment_Task_Trend", "Alignment_By_Task", "Baseline,Module", "AlignmentPercent",
  "Results_ToM", "Alignment_Overall_Trend", "Alignment_Overall", "Baseline", "AlignmentPercent",
  "Results_ToM", "Irony_Ctx_Alignment_Trend", "Irony_Ctx_Alignment", "Baseline,Context", "AlignmentPercent",
  "Results_moral", "Alignment_Original_Trend", "Alignment_Original", "Baseline", "AlignmentPercent",
  "Results_math", "Alignment_Test_Trend", "Alignment_By_Test", "Baseline,Test", "AlignmentPercent",
  "Results_math", "Alignment_Overall_Trend", "Alignment_Overall", "Baseline", "AlignmentPercent",
  "Results_SocialRat", "Alignment_Overall_Trend", "Alignment_Overall", "Baseline", "AlignmentPercent",
  "Results_social_vs_nonsocial", "Alignment_Diff_Overall_Trend", "Alignment_Difference_Overall", "", "AlignmentDifference",
  "Results_social_vs_nonsocial", "Alignment_Difference_Test_Trend", "Alignment_Difference_By_Test", "Math_Test", "AlignmentDifference",
  "Results_logical", "Alignment_Overall_Trend", "Alignment_Overall", "Baseline", "AlignmentPercent",
  "Results_social_vs_nonsocial", "Alignment_Diff_Logical_Trend", "Alignment_Difference_Logical", "", "AlignmentDifference"
)


# The three leave-one-domain-out analyses per reference remain a separate
# robustness analysis, as in the original Figure S1 scope.
model_order <- c("3.5", "4", "4o", "4.1", "5", "5.1", "5.2", "5.3", "5.4")
logical_model_order <- c("4o", "4.1", "5", "5.1", "5.2", "5.4")
registry <- registry %>%
  mutate(N_Models = ifelse(book == "Results_logical" |
                            trends == "Alignment_Diff_Logical_Trend", 6L, 9L))

# 2) Exact permutation analysis
# Enumerate 9! = 362880 or 6! = 720 label permutations, as appropriate.
make_permutations <- function(n) {
  perms <- matrix(integer(0), nrow = 1L, ncol = 0L)
  for (k in seq_len(n)) {
    old <- perms; n_old <- nrow(old)
    perms <- matrix(NA_integer_, nrow = n_old * k, ncol = k)
    for (at in seq_len(k)) {
      ix <- ((at - 1L) * n_old + 1L):(at * n_old)
      if (at > 1L) perms[ix, seq_len(at - 1L)] <- old[, seq_len(at - 1L), drop = FALSE]
      perms[ix, at] <- k
      if (at <= ncol(old)) perms[ix, (at + 1L):k] <- old[, at:ncol(old), drop = FALSE]
    }
  }
  stopifnot(nrow(perms) == factorial(n), ncol(perms) == n)
  perms
}
permutation_matrices <- list(`9` = make_permutations(9L), `6` = make_permutations(6L))
cache <- new.env(parent = emptyenv())
exact_spearman <- function(y) {
  n <- length(y)
  stopifnot(n %in% c(6L, 9L), all(is.finite(y)))
  perms <- permutation_matrices[[as.character(n)]]
  rk <- rank(y, ties.method = "average")
  key <- paste(c(n, rk), collapse = "|")
  if (exists(key, envir = cache, inherits = FALSE)) return(get(key, envir = cache))
  ry <- rk - mean(rk)
  rx <- seq_len(n) - mean(seq_len(n))
  den <- sqrt(sum(rx^2) * sum(ry^2))
  if (den == 0) return(list(rho = NA_real_, p = NA_real_, dist = numeric(0), n_extreme = NA_integer_))
  rhos <- rowSums(matrix(ry[as.vector(perms)], nrow = nrow(perms), ncol = n) *
                    matrix(rx, nrow = nrow(perms), ncol = n, byrow = TRUE)) / den
  observed <- unname(cor(seq_len(n), y, method = "spearman"))
  n_extreme <- sum(abs(rhos) >= abs(observed) - 1e-12)
  out <- list(rho = observed, p = n_extreme / nrow(perms), dist = rhos, n_extreme = n_extreme)
  assign(key, out, envir = cache)
  out
}

# 3) Calculate permutation tests
# Read every original test (including nonsignificant Holm family members).
# Selection for the significant-trends table uses original p/p_adjusted.
# Figure selection follows exact tests and full-family Holm correction.
all_rows <- list()
result_distributions <- list()
for (idx in seq_len(nrow(registry))) {
  r <- registry[idx, ]
  f <- find_book(r$book)
  tr <- as.data.frame(readxl::read_excel(f, sheet = r$trends))
  val <- as.data.frame(readxl::read_excel(f, sheet = r$values))
  keys <- if (nzchar(r$keys)) strsplit(r$keys, ",", fixed = TRUE)[[1]] else character()
  if (!all(c(keys, "Agent", "Generation", r$outcome) %in% names(val))) stop("Columns missing in ", r$book, ":", r$values)
  if (!all(keys %in% names(tr))) stop("Key missing in ", r$book, ":", r$trends)
  adjusted_col <- intersect(c("p_adjusted", "Adjusted_p_value"), names(tr))
  raw_col <- intersect(c("p_raw", "p_value"), names(tr))
  if (length(raw_col) == 0) stop("No original p value: ", r$trends)
  # Original significance: adjusted p when available, otherwise raw p.
  original_p_col <- if (length(adjusted_col)) adjusted_col[[1]] else raw_col[[1]]
  if (nrow(tr) == 0L || (length(keys) && anyDuplicated(tr[keys])) ||
      (!length(keys) && nrow(tr) != 1L)) stop("Empty or duplicated trend table: ", r$book, "/", r$trends)
  # Refuse outdated baseline labels, rather than silently mixing versions.
  if ("Baseline" %in% keys) {
    allowed <- if (grepl("^FE_", r$trends)) c("Human baseline", "Complete-framing-invariance baseline") else c("Human baseline", "Consistency reference")
    if (!setequal(as.character(tr$Baseline), allowed) ||
        !setequal(as.character(val$Baseline), allowed)) stop("Run updated upstream script: ", r$book, "/", r$trends)
  }
  n <- as.integer(r$N_Models)
  expected_agents <- if (n == 9L) model_order else logical_model_order
  for (j in seq_len(nrow(tr))) {
    trow <- tr[j, , drop = FALSE]
    subset <- val
    for (key in keys) subset <- subset[as.character(subset[[key]]) == as.character(trow[[key]][1]), , drop = FALSE]
    subset <- subset[is.finite(suppressWarnings(as.numeric(subset$Generation))), , drop = FALSE]
    subset <- subset[order(as.numeric(subset$Generation)), , drop = FALSE]
    if (nrow(subset) != n || !identical(as.numeric(subset$Generation), as.numeric(seq_len(n))) ||
        !identical(as.character(subset$Agent), expected_agents)) {
      stop("Expected one observation for each of ", n, " ordered models in: ", r$book, "/", r$values,
           " [", paste(vapply(keys, function(k) paste0(k, "=", trow[[k]][1]), character(1)), collapse = ", "), "]")
    }
    y <- as.numeric(subset[[r$outcome]])
    perm <- exact_spearman(y)
    orig_rho <- as.numeric(trow$Spearman_rho[1])
    rho_matches <- isTRUE(all.equal(perm$rho, orig_rho, tolerance = 2e-5))
    # Excel exports can collapse tiny floating-point differences into ties.
    # Do not silently pretend the Excel-based test reproduces the source test.
    # Continue for audit, and visibly flag any originally significant mismatch.

    key_text <- if(length(keys)) paste(vapply(keys, function(k) paste(trow[[k]][1]), character(1)), collapse = " / ") else "Overall"
    title <- paste(sub("^Results_", "", r$book), r$trends, key_text, sep = " | ")
    original_p <- as.numeric(trow[[original_p_col]][1])
    orig_sig <- is.finite(original_p) && original_p <= 0.05
    if (orig_sig && !is.finite(perm$p)) stop("Originally significant but constant exported scores: ", title)
    # Holm family is defined by the source trend table + parent category
    # (e.g., test-specific math comparisons within the same Baseline).
    parent <- "all"
    if (length(adjusted_col) && "Baseline" %in% names(tr) && "Baseline" %in% keys) parent <- as.character(trow$Baseline[1])
    if (length(adjusted_col) && "Cue" %in% names(tr) && "Cue" %in% keys &&
        ("Framing" %in% keys)) parent <- paste(parent, as.character(trow$Cue[1]), sep = "|")
    family <- paste(r$book, r$trends, parent, sep = "::")
    row_id <- length(all_rows) + 1L
    all_rows[[row_id]] <- data.frame(
      ID = row_id, Analysis = title, Workbook = r$book, TrendSheet = r$trends,
      N_Models = n, N_Permutations = factorial(n), N_Extreme_Permutations = perm$n_extreme,
      OriginalRho = orig_rho, ExcelRecomputedRho = perm$rho,
      RhoMatches = rho_matches, RhoDifference = perm$rho - orig_rho,
      OriginalP = original_p,
      OriginallySignificant = orig_sig, HolmFamily = family,
      NeedsHolm = length(adjusted_col)>0,
      PermutationP = perm$p, stringsAsFactors = FALSE
    )
    if (orig_sig) {
      # Compress the exact distribution into histogram bins to reduce memory.
      breaks <- seq(-1.0175, 1.0175, by = 0.035)
      hist_info <- hist(perm$dist, breaks = breaks, plot = FALSE, include.lowest = TRUE)
      result_distributions[[as.character(row_id)]] <- data.frame(
        ID = row_id, Rho = hist_info$mids,
        Density = hist_info$counts / (length(perm$dist) * diff(hist_info$breaks)[1])
      )
    }
  }
}
results <- dplyr::bind_rows(all_rows)
results$PermutationAdjustedP <- results$PermutationP
for (family in unique(results$HolmFamily[results$NeedsHolm])) {
  ii <- which(results$HolmFamily == family)
  if (length(ii) != 2L) stop("Incomplete Holm family: ", family)
  results$PermutationAdjustedP[ii] <- p.adjust(results$PermutationP[ii], method = "holm", n = length(ii))
}
results$PermutationSignificant <- is.finite(results$PermutationAdjustedP) & results$PermutationAdjustedP <= 0.05
results$ConfirmingOriginal <- results$OriginallySignificant & results$PermutationSignificant & results$RhoMatches
results$NeedsFullPrecisionData <- results$OriginallySignificant & !results$RhoMatches
results$OriginalPType <- ifelse(results$NeedsHolm, "Holm-adjusted", "raw")
# 4) Select originally significant trends and export results
# Save the internal audit (all tests) and the original significant subset.
# The complete Holm families remain in the audit for transparency.
selected <- results[results$OriginallySignificant, , drop = FALSE]
if (any(selected$NeedsFullPrecisionData)) {
  bad <- selected[selected$NeedsFullPrecisionData, ]
  warning("Exact test cannot reproduce original Spearman rho from exported Excel values for: \n",
          paste(paste0(bad$Analysis, " [original rho=", round(bad$OriginalRho, 6),
                       ", Excel rho=", round(bad$ExcelRecomputedRho, 6), "]"), collapse="\n"),
          "\nThese trends remain in the Excel audit but are excluded from the figure. Re-export full-precision values to resolve.")
}
if (nrow(selected) == 0) stop("No originally significant tests found.")
# No fixed expected count: Figure S1 follows confirmed trends after exact tests.

# 4.1) Human-readable figure titles; use the revised manuscript terminology.
format_analysis_title <- function(book, sheet, label) {
  parts <- strsplit(label, " / ", fixed = TRUE)[[1]]
  ref <- if ("Human baseline" %in% parts) "human baseline alignment" else if ("Consistency reference" %in% parts) "consistency over trials" else "framing invariance"
  rest <- paste(setdiff(parts, c("Human baseline", "Consistency reference", "Complete-framing-invariance baseline", "Overall")), collapse = ", ")
  if (book == "Results_socialcue") {
    if (grepl("^Sens_", sheet)) return(paste0("Social cues: sensitivity alignment", if (nzchar(rest)) paste0(" (", rest, ")") else " (overall)"))
    if (grepl("^FE_", sheet)) ref <- if ("Human baseline" %in% parts) "human framing-effect alignment" else "framing invariance"
    return(paste0("Social cues", if (nzchar(rest)) paste0(": ", rest) else " (overall)", " - ", ref))
  }
  if (book == "Results_ToM") return(paste0("Theory-of-mind inference", if (nzchar(rest)) paste0(": ", rest) else "", " - ", ref))
  if (book == "Results_moral") return(paste0("Moral dilemma reasoning - ", ref))
  if (book == "Results_math") return(paste0(if (nzchar(rest)) rest else "Mathematical problem-solving", " - ", ref))
  if (book == "Results_logical") return(paste0("Logical reasoning - ", ref))
  if (book == "Results_SocialRat") return(paste0("Social rationality - ", ref))
  if (book == "Results_social_vs_nonsocial") {
    target <- if (sheet == "Alignment_Diff_Logical_Trend") "logical reasoning" else if (sheet == "Alignment_Diff_Overall_Trend") "mathematical problem-solving" else rest
    return(paste0("Social vs. ", target, " - alignment difference"))
  }
  paste(sub("^Results_", "", book), sheet, label, sep = ": ")
}

selected$PanelTitle <- vapply(seq_len(nrow(selected)), function(i) {
  parts <- strsplit(selected$Analysis[i], " | ", fixed = TRUE)[[1]]
  format_analysis_title(selected$Workbook[i], selected$TrendSheet[i], parts[length(parts)])
}, character(1))
selected$PanelTitle <- make.unique(selected$PanelTitle)
selected$PanelTitle <- vapply(selected$PanelTitle, function(x) paste(strwrap(x, width = 39), collapse = "\n"), character(1))

# 4.2) Export Excel result tables
# Values in the original workbook are not modified.
selected <- selected %>%
  mutate(
    Result = ifelse(!RhoMatches, "Check exported precision",
                    ifelse(PermutationSignificant, "Confirmed", "Not confirmed"))
  )

# Figure selection occurs only after full-family Holm correction.
# Keep non-confirmed original trends in Significant_Trends and All_Trend_Audit.
results$IncludedInFigure <- results$ConfirmingOriginal
selected$IncludedInFigure <- selected$ConfirmingOriginal
selected$FigurePanel <- NA_character_
selected$FigurePanel[selected$IncludedInFigure] <- paste0(
  LETTERS[seq_len(sum(selected$IncludedInFigure))], ".")
figure_selected <- selected[selected$IncludedInFigure, , drop = FALSE]
if (any(!results$RhoMatches)) {
  warning("Some exported scores do not reproduce the source rho; see All_Trend_Audit.")
}

openxlsx::write.xlsx(
  list(
    Significant_Trends = selected,
    All_Trend_Audit = results,
    Figure_S1_Trends = figure_selected
  ),
  file = file.path(output_dir, "Results_Permutation.xlsx"),
  overwrite = TRUE
)

# 5) Visualization: Exact permutation distributions
# Each panel has its own X/Y axis and title; no in-panel p or rho annotation.
# A red vertical line marks the observed Spearman rho recomputed from Excel.
# Four columns; the number of rows follows the confirmed trends (currently 12).

if (nrow(figure_selected) == 0L) stop("No originally significant trends confirmed by exact permutation tests. Excel audit saved.")
draw_data <- dplyr::bind_rows(result_distributions) %>%
  filter(ID %in% figure_selected$ID)
# Do not truncate any histogram, including six-model distributions with ties.
density_limit <- max(1.65, ceiling(max(draw_data$Density) * 1.05 * 2) / 2)
density_breaks <- seq(0, density_limit, by = if (density_limit > 3) 1 else 0.5)

# 5.1) Make each panel as an independent ggplot to retain all axis labels.
make_permutation_panel <- function(i){
  info <- figure_selected[i, ]
  hist_data <- draw_data %>% filter(ID == info$ID)

  ggplot(hist_data, aes(x = Rho, y = Density)) +
    geom_col(width = 0.034, fill = blue_color, color = NA, alpha = 0.72) +
    geom_vline(xintercept = 0, linetype = "dashed", color = reference_color, linewidth = 0.30) +
    geom_vline(xintercept = info$ExcelRecomputedRho,
               color = red_color, linewidth = 0.65) +
    scale_x_continuous(
      limits = c(-1.03, 1.03),
      breaks = c(-1, -0.5, 0, 0.5, 1),
      labels = c("-1", "-.5", "0", ".5", "1"),
      expand = expansion(mult = 0)
    ) +
    scale_y_continuous(
      limits = c(0, density_limit),
      breaks = density_breaks,
      expand = expansion(mult = c(0, 0.01))
    ) +
    labs(
      tag = info$FigurePanel,
      title = info$PanelTitle,
      x = "Permuted Spearman's rho",
      y = "Null density"
    ) +
    theme_classic(base_size = figure_base_size) +
    theme(
      axis.text = element_text(color = "black", size = 6),
      axis.title = element_text(color = "black", size = 6),
      axis.ticks = element_line(linewidth = 0.25),
      axis.line = element_line(linewidth = 0.30),
      plot.title.position = "panel",
      plot.title = element_text(size = 6, face = "bold", hjust = 0, margin = margin(b = 3)),
      plot.tag = element_text(face = "bold", size = 6),
      plot.tag.position = c(0, 1),
      plot.margin = margin(8, 7, 6, 5)
    )
}

# 5.2) Assemble all panels without empty positions.
permutation_panels <- lapply(seq_len(nrow(figure_selected)), make_permutation_panel)
figure_rows <- ceiling(length(permutation_panels) / figure_columns)

# The panel grid adapts to the number of originally significant trends.
Pic_permutation_complete <- patchwork::wrap_plots(
  permutation_panels,
  ncol = figure_columns,
  byrow = TRUE
)

print(Pic_permutation_complete)

# 6) Export final combined figure
# Four columns with sufficient width for readable labels and titles.
ggsave(
  file.path(output_dir, "viso_Permutation.pdf"),
  plot = Pic_permutation_complete,
  width = 12,
  height = figure_rows * 2.20,
  units = "in",
  device = grDevices::pdf,
  limitsize = FALSE
)

# 7) Completion messages
message("Exact permutation analysis completed.")
message("Originally significant trends: ", nrow(selected))
message("Nine-model panels: ", sum(figure_selected$N_Models == 9L), "; six-model panels: ", sum(figure_selected$N_Models == 6L))
message("Permutation significant: ", sum(selected$PermutationSignificant))
message("Full-precision agreement: ", sum(selected$RhoMatches), " / ", nrow(selected))
message("Confirmed original trends: ", sum(selected$ConfirmingOriginal), " / ", nrow(selected))
message("Panels plotted: ", nrow(figure_selected))
message("Figure saved to: ", file.path(output_dir, "viso_Permutation.pdf"))
message("Results saved to: ", file.path(output_dir, "Results_Permutation.xlsx"))
