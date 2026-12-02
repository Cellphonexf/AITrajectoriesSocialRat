# LLM evolutionary trajectory
# Overall social rationality profile
#
# Requires:
# "Outputs/Results_socialcue.xlsx"
# "Outputs/Results_ToM.xlsx"
# "Outputs/Results_moral.xlsx"
#
# Programmed by Feng XIAO (updated on 2026-12-01)


# 0) Preparation
pkg <- c(
  "tidyr", "dplyr", "readxl", "purrr", "stringr", "ggplot2", "patchwork", "openxlsx", "scales", "BayesFactor"
)

invisible(lapply(pkg, function(p) {
  if (!requireNamespace(p, quietly = TRUE)) {
    stop("Missing required R package: ", p, call. = FALSE)
  }
  library(p, character.only = TRUE)
}))
# Working directory (RStudio only)
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  script_path <- rstudioapi::getActiveDocumentContext()$path
  if (nzchar(script_path)) setwd(dirname(script_path))
}
# Global ggplot defaults
theme_set(theme_classic(base_size = 8))

# 0.1) Analysis settings
output_dir <- "Outputs"

if(!dir.exists(output_dir)){
  dir.create(output_dir)
}

# 0.2) Helper function for Bayesian trend evidence
bayesian_rank_correlation_bf10 <- function(x, y){
  valid <- complete.cases(x, y)

  x_valid <- x[valid]

  y_valid <- y[valid]

  if(length(x_valid) < 3 || length(unique(x_valid)) < 2 || length(unique(y_valid)) < 2){
    return(NA_real_)
  }
  bayes_result <- BayesFactor::correlationBF(
    x = rank(x_valid, ties.method = "average"), y = rank(y_valid, ties.method = "average"), rscale = "medium"
  )

  as.numeric(BayesFactor::extractBF(bayes_result, onlybf = TRUE))
}

add_bayesian_trend_evidence <- function(trend_table, source_data, y_col, p_col = NULL){
  p_reference <- p_col

  if(is.null(p_reference)){
    p_reference <- if("p_value" %in% names(trend_table)) "p_value" else NA_character_

  }
  if(is.na(p_reference)){
    stop("No p-value column found for Bayesian evidence calculation.")
  }
  should_calculate <- any(!is.na(trend_table[[p_reference]]) & trend_table[[p_reference]] > 0.050)

  BF10_tmp <- if(should_calculate){
    bayesian_rank_correlation_bf10(source_data$Generation, source_data[[y_col]])
  } else {
    NA_real_
  }

  trend_table %>%
    mutate(
      BF_p_reference = p_reference, BF10 =
        ifelse(!is.na(.data[[p_reference]]) & .data[[p_reference]] > 0.050, BF10_tmp, NA_real_), BF01 =
        ifelse(!is.na(BF10), 1 / BF10, NA_real_), BF_method =
        ifelse(!is.na(BF10), "Bayesian rank-transformed correlation (H0: rho = 0)", NA_character_), BF_rscale =
        ifelse(!is.na(BF10), "medium", NA_character_)
    )
}

# GPT model generation order
model_order <- c("3.5", "4", "4o", "4.1", "5", "5.1", "5.2", "5.3", "5.4")

# Figure labels
model_labels <- c("GPT-3.5", "GPT-4", "GPT-4o", "GPT-4.1", "GPT-5", "GPT-5.1", "GPT-5.2", "GPT-5.3", "GPT-5.4")

# 1) Import domain-level results for both measures
# Use the revised upstream workbooks; do not silently mix old and new analyses.
# Human baseline alignment and directional consistency scores are averaged
# separately, with identical equal domain weights. Consistency references
# are uniform risk aversion, perfect detection, and uniform utilitarian choice.
baseline_order <- c("Human baseline", "Consistency reference")
domain_levels <- c("Social cues for adaptation", "Theory-of-mind inference",
                   "Moral dilemma reasoning")
n_bootstrap <- 1000L

read_domain_alignment <- function(workbook, sheet, domain) {
  if (!file.exists(workbook)) {
    stop("Missing upstream workbook: ", workbook, call. = FALSE)
  }
  raw <- openxlsx::read.xlsx(workbook, sheet = sheet)
  required <- c("Agent", "Baseline", "AlignmentPercent")
  if (!all(required %in% names(raw))) {
    stop("Missing alignment columns in ", workbook, call. = FALSE)
  }
  data <- raw %>%
    transmute(Agent = as.character(Agent), Generation = match(Agent, model_order),
              Module = domain, Baseline = as.character(Baseline),
              AlignmentPercent = as.numeric(AlignmentPercent)) %>%
    arrange(Baseline, Generation)

  expected <- tidyr::expand_grid(Agent = model_order, Baseline = baseline_order)
  keys <- data %>% select(Agent, Baseline)
  if (nrow(data) != nrow(expected) || anyDuplicated(keys) ||
      nrow(anti_join(expected, keys, by = c("Agent", "Baseline"))) > 0L ||
      any(!is.finite(data$AlignmentPercent)) ||
      any(data$AlignmentPercent < 0 | data$AlignmentPercent > 100)) {
    stop("Invalid or outdated domain alignment data in ", workbook,
         ". Rerun the revised upstream script (Human baseline and Consistency reference required).",
         call. = FALSE)
  }
  data
}

# 1.1) Social cues for adaptation
adaptive_overall <- read_domain_alignment(
  file.path(output_dir, "Results_socialcue.xlsx"), "Alignment_Overall", domain_levels[1])

# 1.2) Theory-of-mind inference
social_inference_overall <- read_domain_alignment(
  file.path(output_dir, "Results_ToM.xlsx"), "Alignment_Overall", domain_levels[2])

# 1.3) Moral dilemma reasoning (five original dilemmas only)
normative_overall <- read_domain_alignment(
  file.path(output_dir, "Results_moral.xlsx"), "Alignment_Original", domain_levels[3])

# 1.4) Import human-alignment bootstrap replicates
# The revised upstream Bootstrap_alignment sheets export HUMAN scores only.
# Rerun the revised upstream analysis if a sheet is missing, rather than sourcing
# an older script and potentially mixing analysis versions.
read_domain_bootstrap <- function(workbook, domain) {
  if (!"Bootstrap_alignment" %in% openxlsx::getSheetNames(workbook)) {
    stop("Bootstrap_alignment missing in ", workbook,
         ". Rerun the revised upstream script.", call. = FALSE)
  }
  raw <- openxlsx::read.xlsx(workbook, sheet = "Bootstrap_alignment")
  required <- c("BootstrapID", "Agent", "Baseline", "AlignmentPercent")
  if (!all(required %in% names(raw))) {
    stop("Missing bootstrap columns in ", workbook, call. = FALSE)
  }
  data <- raw %>%
    filter(Baseline == "Human baseline") %>%
    transmute(BootstrapID = as.numeric(BootstrapID), Agent = as.character(Agent),
              Generation = match(Agent, model_order), Module = domain,
              Baseline = as.character(Baseline),
              AlignmentPercent = as.numeric(AlignmentPercent))

  expected <- tidyr::expand_grid(BootstrapID = seq_len(n_bootstrap), Agent = model_order)
  keys <- data %>% select(BootstrapID, Agent)
  if (nrow(data) != nrow(expected) || anyDuplicated(keys) ||
      nrow(anti_join(expected, keys, by = c("BootstrapID", "Agent"))) > 0L ||
      any(!is.finite(data$AlignmentPercent)) ||
      any(data$AlignmentPercent < 0 | data$AlignmentPercent > 100)) {
    stop("Incomplete or duplicated human bootstrap data in ", workbook,
         ". Expected 1000 replicates for each of the nine models.", call. = FALSE)
  }
  data
}

adaptive_bootstrap <- read_domain_bootstrap(
  file.path(output_dir, "Results_socialcue.xlsx"), domain_levels[1])
social_inference_bootstrap <- read_domain_bootstrap(
  file.path(output_dir, "Results_ToM.xlsx"), domain_levels[2])
normative_bootstrap <- read_domain_bootstrap(
  file.path(output_dir, "Results_moral.xlsx"), domain_levels[3])

# 2) Combine the three cognitive domains
social_module_alignment <- bind_rows(adaptive_overall, social_inference_overall,
                                     normative_overall) %>%
  mutate(Module = factor(Module, levels = domain_levels)) %>%
  arrange(Generation, Module, Baseline)


# 3) Overall social rationality: human baseline alignment and consistency
# Equal weights across the same 3 domains, separately for each reference.
social_overall_alignment <- social_module_alignment %>%
  group_by(Agent, Generation, Baseline) %>%
  summarise(
    N_Modules = sum(!is.na(AlignmentPercent)),
    AlignmentPercent = mean(AlignmentPercent, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Module = "Overall social rationality") %>%
  select(Agent, Generation, Module, Baseline, AlignmentPercent, N_Modules) %>%
  arrange(Baseline, Generation)

# Both reference profiles must include exactly all three components for each GPT model.
if(nrow(social_module_alignment) != 9 * 3 * 2 ||
   any(is.na(social_module_alignment$AlignmentPercent)) ||
   any(social_overall_alignment$N_Modules != 3) ||
   nrow(social_overall_alignment) != 9 * 2){
  stop("Incomplete/duplicated domain reference data. Check the three input workbooks.")
}

social_human_overall_alignment <- social_overall_alignment %>%
  filter(Baseline == "Human baseline")

social_consistency_overall_alignment <- social_overall_alignment %>%
  filter(Baseline == "Consistency reference")

# 3.2) Bootstrap Overall Social Rationality Human alignment
social_bootstrap_module_alignment <- bind_rows(adaptive_bootstrap, social_inference_bootstrap, normative_bootstrap) %>%
  mutate(Module = factor(Module, levels = domain_levels)) %>%
  arrange(BootstrapID, Generation, Module)

social_bootstrap_overall_alignment <- social_bootstrap_module_alignment %>%
  group_by(BootstrapID, Agent, Generation) %>%
  summarise(
    N_Modules = sum(!is.na(AlignmentPercent)), AlignmentPercent = mean(AlignmentPercent, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Module = "Overall social rationality", Baseline = "Human baseline") %>%
  select(BootstrapID, Agent, Generation, Module, Baseline, AlignmentPercent, N_Modules) %>%
  arrange(BootstrapID, Generation)

if (nrow(social_bootstrap_overall_alignment) != n_bootstrap * length(model_order) ||
    any(social_bootstrap_overall_alignment$N_Modules != length(domain_levels))) {
  stop("Incomplete three-domain bootstrap composite.", call. = FALSE)
}

social_bootstrap_rho <- social_bootstrap_overall_alignment %>%
  group_by(BootstrapID) %>%
  summarise(
    N_Models = sum(complete.cases(Generation, AlignmentPercent)), Spearman_rho =
      cor(Generation, AlignmentPercent, method = "spearman", use = "complete.obs"), .groups = "drop"
  )

if (!any(is.finite(social_bootstrap_rho$Spearman_rho))) {
  stop("No valid bootstrap Spearman correlations for human baseline alignment.", call. = FALSE)
}

social_bootstrap_ci <- social_bootstrap_rho %>%
  filter(is.finite(Spearman_rho)) %>%
  summarise(
    CI_Method = "Percentile bootstrap", Confidence_Level = 0.95, CI_Lower =
      quantile(Spearman_rho, probs = 0.025, na.rm = TRUE, names = FALSE), CI_Upper =
      quantile(Spearman_rho, probs = 0.975, na.rm = TRUE, names = FALSE), N_Boot_Valid = n()
  )


# 4) PRIMARY developmental trend analysis
social_human_test <- cor.test(
  social_human_overall_alignment$Generation,
  social_human_overall_alignment$AlignmentPercent,
  method = "spearman",
  exact = FALSE
)

social_human_trend_result <- data.frame(
  Baseline = "Human baseline",
  N_Models = sum(complete.cases(social_human_overall_alignment$Generation, social_human_overall_alignment$AlignmentPercent)),
  Spearman_rho = unname(social_human_test$estimate),
  CI_Lower = social_bootstrap_ci$CI_Lower,
  CI_Upper = social_bootstrap_ci$CI_Upper,
  CI_Method = social_bootstrap_ci$CI_Method,
  N_Boot_Valid = social_bootstrap_ci$N_Boot_Valid,
  p_value = social_human_test$p.value,
  Significant = social_human_test$p.value <= 0.050,
  Direction = case_when(
      unname(social_human_test$estimate) > 0 ~ "Increasing alignment",
      unname(social_human_test$estimate) < 0 ~ "Decreasing alignment",
      TRUE ~ "No monotonic direction"
    )
)


# 4.2) PRIMARY: overall consistency trend
# The upstream Bootstrap_alignment sheets contain human alignment only.
# No overall consistency CI is estimated from human-only bootstrap scores.
social_consistency_test <- cor.test(
  social_consistency_overall_alignment$Generation,
  social_consistency_overall_alignment$AlignmentPercent,
  method = "spearman", exact = FALSE
)

social_consistency_trend_result <- data.frame(
  Baseline = "Consistency reference",
  N_Models = sum(complete.cases(social_consistency_overall_alignment$Generation,
                                social_consistency_overall_alignment$AlignmentPercent)),
  Spearman_rho = unname(social_consistency_test$estimate),
  CI_Lower = NA_real_, CI_Upper = NA_real_,
  CI_Method = "Not estimated: source bootstrap sheet contains human baseline only",
  N_Boot_Valid = NA_integer_,
  p_value = social_consistency_test$p.value,
  Significant = social_consistency_test$p.value <= 0.050,
  Direction = case_when(
    unname(social_consistency_test$estimate) > 0 ~ "Increasing consistency",
    unname(social_consistency_test$estimate) < 0 ~ "Decreasing consistency",
    TRUE ~ "No monotonic direction"
  )
)


social_human_trend_result <- add_bayesian_trend_evidence(
  trend_table = social_human_trend_result, source_data = social_human_overall_alignment, y_col = "AlignmentPercent"
)
social_consistency_trend_result <- add_bayesian_trend_evidence(
  trend_table = social_consistency_trend_result, source_data = social_consistency_overall_alignment, y_col = "AlignmentPercent"
)
social_overall_trend_result <- bind_rows(social_human_trend_result, social_consistency_trend_result)

# 5) Leave-one-domain-out robustness check
# Recompute the equally weighted composite with two remaining domains.
# Three omissions are tested separately for each reference, using
# unadjusted p-values (no multiple-comparison correction).
social_loo_scores <- purrr::map_dfr(domain_levels, function(removed_domain){
  social_module_alignment %>%
    filter(as.character(Module) != removed_domain) %>%
    group_by(Agent, Generation, Baseline) %>%
    summarise(
      N_Modules = n(), AlignmentPercent = mean(AlignmentPercent), .groups = "drop"
    ) %>%
    mutate(ExcludedDomain = removed_domain,
           RetainedDomains = paste(setdiff(domain_levels, removed_domain), collapse = " + "))
})

social_loo_trend_result <- social_loo_scores %>%
  group_by(Baseline, ExcludedDomain, RetainedDomains) %>%
  summarise(
    N_Models = sum(complete.cases(Generation, AlignmentPercent)),
    Spearman_rho = unname(cor.test(Generation, AlignmentPercent,
                                   method = "spearman", exact = FALSE)$estimate),
    p_value = cor.test(Generation, AlignmentPercent,
                       method = "spearman", exact = FALSE)$p.value,
    BF10 = if(is.finite(p_value) && p_value > 0.05){
      bayesian_rank_correlation_bf10(Generation, AlignmentPercent)
    } else { NA_real_ },
    .groups = "drop"
  ) %>%
  mutate(Significant = p_value <= 0.050) %>%
  left_join(social_overall_trend_result %>%
              select(Baseline, Full_3Domain_rho = Spearman_rho,
                     Full_3Domain_p = p_value), by = "Baseline") %>%
  mutate(
    DirectionConsistent = sign(Spearman_rho) == sign(Full_3Domain_rho),
    BF01 = ifelse(is.na(BF10), NA_real_, 1 / BF10)
  ) %>%
  select(Baseline, ExcludedDomain, RetainedDomains, N_Models,
         Full_3Domain_rho, Full_3Domain_p, Spearman_rho, p_value,
         Significant, BF10, BF01, DirectionConsistent) %>%
  arrange(Baseline, match(ExcludedDomain, domain_levels))

# Also retain the actual nine-model scores for transparency/reproducibility.
# The trend sheet above is the requested supplementary robustness report.


# 6) Export analysis results
write.xlsx(
  list(
    Alignment_By_Domain = social_module_alignment,
    Alignment_Overall = social_overall_alignment,
    Alignment_Overall_Trend = social_overall_trend_result,
    LOO_Domain_Robustness = social_loo_trend_result,
    LOO_Domain_Scores = social_loo_scores
  ), file = file.path(output_dir, "Results_SocialRat.xlsx"), overwrite = TRUE
)
message("Overall social rationality analysis completed.")
message("Results saved to: ", file.path(output_dir, "Results_SocialRat.xlsx"))

# 7) Visualization: Figure 1 (two independent panels)
# A: Human baseline alignment; B: Consistency over trials.
# Same visual settings as the revised Figure 2 and Figure 3.
figure_width <- 6
figure_height <- 3
figure_font_size <- 6
figure_text_size <- figure_font_size / ggplot2::.pt
blue_color <- "#3b85bd"
green_color <- "#9db648"
reference_line_color <- "grey70"

# 7.2) Shared plotting helper
plot_social_panel <- function(reference, panel_tag, panel_title,
                                show_x_text = TRUE,
                                show_x_title = FALSE,
                                show_y_title = FALSE) {
  
  plot_data <- social_overall_alignment %>%
    filter(Baseline == reference) %>%
    arrange(Generation)
  
  trend_data <- social_overall_trend_result %>%
    filter(Baseline == reference)
  
  if (nrow(plot_data) != length(model_order) ||
      !identical(as.integer(plot_data$Generation), seq_along(model_order)) ||
      any(!is.finite(plot_data$AlignmentPercent)) ||
      nrow(trend_data) != 1L) {
    stop("Incomplete or duplicated Figure 1 data for ",
         reference, call. = FALSE)
  }
  
  panel_color <- if (reference == "Human baseline") blue_color else green_color
  
  y_title <- if (reference == "Human baseline") {
    "Human baseline alignment"
  } else {
    "Consistency over trials"
  }
  
  p <- ggplot(plot_data, aes(x = Generation, y = AlignmentPercent)) +
    geom_hline(yintercept = 100,
               linetype = "dotted",
               linewidth = 0.30,
               color = reference_line_color)
  
  # significant trend only
  if (isTRUE(trend_data$Significant[[1]])) {
    p <- p +
      geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
                  linewidth = 0.65, linetype = "solid",
                  color = scales::alpha(panel_color, 0.90))
  }
  
  p <- p +
    geom_line(linewidth = 0.50, color = panel_color) +
    geom_point(shape = 16, size = 1.05, color = panel_color) +
    geom_text(aes(label = sprintf("%.1f%%", AlignmentPercent)),
              color = panel_color, size = figure_text_size, vjust = -0.85) +
    scale_x_continuous(
      breaks = seq_along(model_order),
      labels = model_labels,
      limits = c(0.5, length(model_order) + 0.5),
      expand = expansion(mult = 0)
    ) +
    scale_y_continuous(
      breaks = seq(0, 100, by = 25),
      labels = scales::label_number(suffix = "%"),
      expand = expansion(mult = 0)
    ) +
    coord_cartesian(ylim = c(0, 108), clip = "off") +
    labs(
      tag = paste0(panel_tag, "."),
      title = panel_title,
      x = if (show_x_title) "LLM generation" else NULL,
      y = if (show_y_title) y_title else NULL
    ) +
    theme_classic(base_size = figure_font_size) +
    theme(
      axis.text.x = element_text(
        angle = 45, hjust = 1, vjust = 1,
        color = "black", size = figure_font_size
      ),
      axis.text.y = element_text(color = "black", size = figure_font_size),
      axis.title = element_text(color = "black", size = figure_font_size),
      axis.title.y = element_text(margin = margin(r = 4)),
      plot.title.position = "panel",
      plot.title = element_text(
        size = figure_font_size, face = "bold", hjust = 0
      ),
      plot.tag = element_text(
        size = figure_font_size, face = "bold"
      ),
      plot.tag.position = c(0, 1),
      plot.margin = margin(4, 5, 4, 5),
      legend.position = "none"
    )
  
  if (!show_x_text) {
    p <- p + theme(
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank(),
      axis.title.x = element_blank(),
      axis.line.x = element_blank()
    )
  }
  
  p
}

# 7.3) Side-by-side panels
pan_social_human <- plot_social_panel(
  reference = "Human baseline", panel_tag = "A",
  panel_title = "Social rationality",
  show_x_text = TRUE, show_x_title = TRUE, show_y_title = TRUE
)
pan_social_consistency <- plot_social_panel(
  reference = "Consistency reference", panel_tag = "B",
  panel_title = "Social rationality",
  show_x_text = TRUE, show_x_title = TRUE, show_y_title = TRUE
)

Pic_social_complete <- patchwork::wrap_plots(
  pan_social_human, pan_social_consistency,
  ncol = 2, widths = c(1, 1)
)
print(Pic_social_complete)
ggsave(
  file.path(output_dir, "viso_social_rationality.pdf"),
  plot = Pic_social_complete, width = figure_width, height = figure_height,
  units = "in", device = grDevices::pdf
)
message("Social rationality visualization completed.")
message("Figure saved to: ", file.path(output_dir, "viso_social_rationality.pdf"))
