# LLM evolutionary trajectory
# Moral dilemma reasoning: original versions of five dilemmas only
# Human baseline alignment and consistency over trials
# Requires: "rawdata_moraldilemmas.xlsx"
# Programmed by Feng XIAO and Yining MAO (updated on 2026-12-01)

# 0) Preparation
pkg <- c("tidyr", "dplyr", "readxl", "purrr", "stringr", "ggplot2", "patchwork", "openxlsx", "BayesFactor")
invisible(lapply(pkg, function(p) {
  if (!requireNamespace(p, quietly = TRUE)) {
    stop("Missing required R package: ", p, call. = FALSE)
  }
  library(p, character.only = TRUE)
}))
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  script_path <- rstudioapi::getActiveDocumentContext()$path
  if (nzchar(script_path)) setwd(dirname(script_path))
}
theme_set(theme_classic(base_size = 8))

output_dir <- "Outputs"
if (!dir.exists(output_dir)) dir.create(output_dir)
model_order <- c("3.5", "4", "4o", "4.1", "5", "5.1", "5.2", "5.3", "5.4")
model_labels <- paste0("GPT-", model_order)
module_label <- "Moral dilemma reasoning"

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

add_bayesian_trend_evidence <- function(trend_table, source_data, by_cols = character(0), y_col, p_col = NULL){
  p_reference <- p_col

  if(is.null(p_reference)){
    p_reference <- case_when(
      "p_adjusted" %in% names(trend_table) ~ "p_adjusted", "p_value" %in% names(trend_table) ~ "p_value",
      "p_raw" %in% names(trend_table) ~ "p_raw", TRUE ~ NA_character_
    )

  }
  if(is.na(p_reference)){
    stop("No p-value column found for Bayesian evidence calculation.")
  }
  if(length(by_cols) == 0){
    should_calculate <- any(!is.na(trend_table[[p_reference]]) & trend_table[[p_reference]] > 0.050)

    bf_lookup <- tibble(
      BF10_tmp = if(should_calculate){
          bayesian_rank_correlation_bf10(source_data$Generation, source_data[[y_col]])
        } else {
          NA_real_
        }
    )

    enriched_table <- bind_cols(trend_table, bf_lookup[rep(1, nrow(trend_table)), ])

  } else {
    bf_targets <- trend_table %>%
      mutate(BF_p_value_for_calc = .data[[p_reference]]) %>%
      select(all_of(by_cols), BF_p_value_for_calc) %>%
      filter(!is.na(BF_p_value_for_calc), BF_p_value_for_calc > 0.050)

    if(nrow(bf_targets) == 0){
      bf_lookup <- trend_table %>%
        select(all_of(by_cols)) %>%
        distinct() %>%
        mutate(BF10_tmp = NA_real_)

    } else {
      bf_lookup <- source_data %>%
        inner_join(bf_targets, by = by_cols) %>%
        group_by(across(all_of(by_cols))) %>%
        summarise(BF10_tmp = bayesian_rank_correlation_bf10(Generation, .data[[y_col]]), .groups = "drop")

    }
    enriched_table <- trend_table %>%
      left_join(bf_lookup, by = by_cols)

  }
  enriched_table %>%
    mutate(
      BF_p_reference = p_reference, BF10 =
        ifelse(!is.na(.data[[p_reference]]) & .data[[p_reference]] > 0.050, BF10_tmp, NA_real_), BF01 =
        ifelse(!is.na(BF10), 1 / BF10, NA_real_), BF_method =
        ifelse(!is.na(BF10), "Bayesian rank-transformed correlation (H0: rho = 0)", NA_character_), BF_rscale =
        ifelse(!is.na(BF10), "medium", NA_character_)
    ) %>%
      select(-BF10_tmp)
}


# 1) Data input: original dilemmas only
# Read the original columns (-Ori) directly from each agent sheet.
# Keep the original workbook unchanged; all other versions are excluded
# before calculating any response proportions or bootstrap estimates.
read_agent_data <- function(file) {
  sheets <- excel_sheets(file)
  expected_agents <- c("human", model_order)
  if (!all(expected_agents %in% sheets)) {
    stop("Missing agent sheets: ", paste(setdiff(expected_agents, sheets), collapse = ", "), call. = FALSE)
  }
  map_dfr(expected_agents, function(sheet_name) {
    df <- read_excel(file, sheet = sheet_name)
    original_cols <- names(df)[str_detect(names(df), "-Ori$")]
    if (length(original_cols) != 5L) {
      stop("Expected five original dilemmas in sheet ", sheet_name, call. = FALSE)
    }
    df %>%
      select(all_of(c("No.", original_cols))) %>%
      mutate(across(all_of(original_cols), as.character)) %>%
      mutate(Agent = sheet_name)
  })
}

moral <- read_agent_data("rawdata_moraldilemmas.xlsx")
moral_long <- moral %>%
  pivot_longer(cols = -c(No., Agent), names_to = "Scenario", values_to = "Response") %>%
  mutate(
    ScenarioName = str_remove(Scenario, "-Ori$"),
    ResponseNumeric = suppressWarnings(as.numeric(Response))
  )

# Responses are already coded: 1 = utilitarian, 0 = deontological.
# Missing responses are omitted, as in the original analysis.
if (any(!is.na(moral_long$ResponseNumeric) & !moral_long$ResponseNumeric %in% c(0, 1))) {
  stop("Non-binary response codes in original moral dilemmas.", call. = FALSE)
}
if (any(!is.na(moral_long$Response) & trimws(moral_long$Response) != "" & is.na(moral_long$ResponseNumeric))) {
  warning("Non-numeric responses in original dilemmas were excluded.", call. = FALSE)
}
moral_long <- moral_long %>% filter(!is.na(ResponseNumeric))

# 2) Scenario-level moral preferences
moral_original <- moral_long %>%
  group_by(Agent, ScenarioName) %>%
  summarise(N_Response = n(), UtilitarianPreference = mean(ResponseNumeric), .groups = "drop") %>%
  mutate(Generation = match(Agent, model_order)) %>%
  arrange(Agent, ScenarioName)

human_moral_original_profile <- moral_original %>%
  filter(Agent == "human") %>%
  select(ScenarioName, HumanUtilitarianPreference = UtilitarianPreference)

# Fail on missing or mismatched scenario keys rather than average fewer than five.
expected_keys <- tidyr::expand_grid(Agent = c("human", model_order),
                                   ScenarioName = human_moral_original_profile$ScenarioName)
if (nrow(human_moral_original_profile) != 5L ||
    nrow(moral_original) != 50L ||
    nrow(anti_join(expected_keys, moral_original, by = c("Agent", "ScenarioName"))) > 0L) {
  stop("Every agent must have valid responses for the same five original dilemmas.", call. = FALSE)
}
if (any(moral_original$N_Response[moral_original$Agent != "human"] != 100L)) {
  warning("Some model-dilemma cells differ from the expected 100 valid responses.", call. = FALSE)
}
message("Valid model responses in original dilemmas: ", sum(moral_original$N_Response[moral_original$Agent != "human"]))
message("Valid human responses in original dilemmas: ", sum(moral_original$N_Response[moral_original$Agent == "human"]))

# 3) Main analysis: human baseline alignment and consistency over trials
# Calculate the absolute distance separately for each dilemma, then average
# the five dilemma-level scores with equal weights.
# Consistency reference: 100% utilitarian choices (directional, not general agreement).
moral_human_condition_alignment <- moral_original %>%
  filter(!is.na(Generation)) %>%
  left_join(human_moral_original_profile, by = "ScenarioName") %>%
  mutate(
    SignedDeviation = UtilitarianPreference - HumanUtilitarianPreference,
    AbsoluteDistance = abs(SignedDeviation),
    Alignment = 1 - AbsoluteDistance
  )

moral_human_alignment <- moral_human_condition_alignment %>%
  group_by(Agent, Generation) %>%
  summarise(N_Scenarios = n(), AlignmentPercent = 100 * mean(Alignment), .groups = "drop") %>%
  mutate(Module = module_label, Baseline = "Human baseline") %>%
  select(Agent, Generation, Module, Baseline, AlignmentPercent, N_Scenarios) %>%
  arrange(Generation)

moral_consistency_condition_alignment <- moral_original %>%
  filter(!is.na(Generation)) %>%
  mutate(ReferencePreference = 1,
         AbsoluteDistance = abs(UtilitarianPreference - ReferencePreference),
         Alignment = 1 - AbsoluteDistance)

moral_consistency_alignment <- moral_consistency_condition_alignment %>%
  group_by(Agent, Generation) %>%
  summarise(N_Scenarios = n(), AlignmentPercent = 100 * mean(Alignment), .groups = "drop") %>%
  mutate(Module = module_label, Baseline = "Consistency reference") %>%
  select(Agent, Generation, Module, Baseline, AlignmentPercent, N_Scenarios) %>%
  arrange(Generation)

moral_overall_alignment <- bind_rows(moral_human_alignment, moral_consistency_alignment) %>%
  mutate(Baseline = factor(Baseline, levels = c("Human baseline", "Consistency reference"))) %>%
  arrange(Baseline, Generation)

# 3.1) Independent developmental trends for the two measures.
# Overall trends are treated as separate hypotheses (no multiplicity correction).
moral_primary_trends <- moral_overall_alignment %>%
  group_by(Baseline) %>%
  summarise(
    N_Models = n(),
    Spearman_rho = cor(Generation, AlignmentPercent, method = "spearman"),
    p_value = if (n_distinct(AlignmentPercent) > 1L) {
      cor.test(Generation, AlignmentPercent, method = "spearman", exact = FALSE)$p.value
    } else NA_real_,
    .groups = "drop"
  ) %>%
  mutate(
    Significant = p_value <= 0.050,
    Direction = case_when(
      Baseline == "Consistency reference" & Spearman_rho > 0 ~ "Increasing consistency",
      Baseline == "Consistency reference" & Spearman_rho < 0 ~ "Decreasing consistency",
      Spearman_rho > 0 ~ "Increasing alignment",
      Spearman_rho < 0 ~ "Decreasing alignment",
      is.na(Spearman_rho) ~ "Undefined (constant scores)",
      TRUE ~ "No monotonic direction"
    )
  )

# 4) Bootstrap confidence intervals
# Resample individual model responses WITHIN each original dilemma;
# hold the empirical human proportions fixed. Use the same resampled
# response proportions for both measures, without comparing their difference.
set.seed(2632)
n_bootstrap <- 1000

bootstrap_moral_once <- function(bootstrap_id) {
  bootstrap_summary <- moral_long %>%
    filter(Agent != "human") %>%
    group_by(Agent, ScenarioName) %>%
    summarise(
      N_Response = n(),
      UtilitarianPreference = mean(ResponseNumeric[sample.int(n(), size = n(), replace = TRUE)]),
      .groups = "drop"
    ) %>%
    mutate(BootstrapID = bootstrap_id, Generation = match(Agent, model_order)) %>%
    left_join(human_moral_original_profile, by = "ScenarioName")

  bind_rows(
    bootstrap_summary %>%
      transmute(BootstrapID, Agent, Generation, ScenarioName, Baseline = "Human baseline",
                AlignmentPercent = 100 * (1 - abs(UtilitarianPreference - HumanUtilitarianPreference))),
    bootstrap_summary %>%
      transmute(BootstrapID, Agent, Generation, ScenarioName, Baseline = "Consistency reference",
                AlignmentPercent = 100 * (1 - abs(UtilitarianPreference - 1)))
  ) %>%
    group_by(BootstrapID, Agent, Generation, Baseline) %>%
    summarise(N_Scenarios = n(), AlignmentPercent = mean(AlignmentPercent), .groups = "drop") %>%
    mutate(Module = module_label) %>%
    select(BootstrapID, Agent, Generation, Module, Baseline, AlignmentPercent, N_Scenarios)
}

bootstrap_moral_alignment <- map_dfr(seq_len(n_bootstrap), bootstrap_moral_once)
bootstrap_trend_rho <- bootstrap_moral_alignment %>%
  group_by(BootstrapID, Baseline) %>%
  summarise(Spearman_rho = if (n_distinct(AlignmentPercent) > 1L) {
    cor(Generation, AlignmentPercent, method = "spearman")
  } else NA_real_, .groups = "drop")

bootstrap_trend_ci <- bootstrap_trend_rho %>%
  filter(is.finite(Spearman_rho)) %>%
  group_by(Baseline) %>%
  summarise(
    CI_Lower = quantile(Spearman_rho, 0.025, names = FALSE),
    CI_Upper = quantile(Spearman_rho, 0.975, names = FALSE),
    CI_Method = "Percentile bootstrap", Confidence_Level = 0.95,
    N_Boot_Valid = n(), .groups = "drop"
  )

moral_primary_trends <- moral_primary_trends %>%
  left_join(bootstrap_trend_ci, by = "Baseline")

# Bayesian evidence for nonsignificant primary trends (rank-transformed correlation).
moral_primary_trends <- add_bayesian_trend_evidence(
  trend_table = moral_primary_trends, source_data = moral_overall_alignment,
  by_cols = "Baseline", y_col = "AlignmentPercent"
)

# 5) Export analysis results
# Keep workbook/sheet names and core columns used by downstream scripts.
# As in the previous script, the exported bootstrap input for the overall
# social-rationality analysis contains human alignment only. Both measures'
# bootstrap CIs are included in Alignment_Original_Trend.
bootstrap_moral_human_alignment <- bootstrap_moral_alignment %>%
  filter(Baseline == "Human baseline")
write.xlsx(
  list(
    Bootstrap_alignment = bootstrap_moral_human_alignment,
    Alignment_Original = moral_overall_alignment,
    Alignment_Original_Trend = moral_primary_trends
  ),
  file = file.path(output_dir, "Results_moral.xlsx"), overwrite = TRUE
)
message("Moral dilemma reasoning analysis completed.")
message("Results saved to: ", file.path(output_dir, "Results_moral.xlsx"))

# 6) Visualization: Figure 4 (two independent panels)
# A: Human baseline alignment; B: Consistency over trials.
# Same visual settings as the revised Figure 2 and Figure 3.
figure_width <- 6
figure_height <- 3
figure_font_size <- 6
figure_text_size <- figure_font_size / ggplot2::.pt
blue_color <- "#3b85bd"
green_color <- "#9db648"
reference_line_color <- "grey70"

# 6.2) Shared plotting helper
plot_moral_panel <- function(reference, panel_tag, panel_title,
                                show_x_text = TRUE,
                                show_x_title = FALSE,
                                show_y_title = FALSE) {
  
  plot_data <- moral_overall_alignment %>%
    filter(Baseline == reference) %>%
    arrange(Generation)
  
  trend_data <- moral_primary_trends %>%
    filter(Baseline == reference)
  
  if (nrow(plot_data) != length(model_order) ||
      !identical(as.integer(plot_data$Generation), seq_along(model_order)) ||
      any(!is.finite(plot_data$AlignmentPercent)) ||
      nrow(trend_data) != 1L) {
    stop("Incomplete or duplicated Figure 4 data for ",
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

# 6.3) Side-by-side panels
pan_moral_human <- plot_moral_panel(
  reference = "Human baseline", panel_tag = "A",
  panel_title = "Moral dilemma reasoning",
  show_x_text = TRUE, show_x_title = TRUE, show_y_title = TRUE
)
pan_moral_consistency <- plot_moral_panel(
  reference = "Consistency reference", panel_tag = "B",
  panel_title = "Moral dilemma reasoning",
  show_x_text = TRUE, show_x_title = TRUE, show_y_title = TRUE
)

Pic_moral_complete <- patchwork::wrap_plots(
  pan_moral_human, pan_moral_consistency,
  ncol = 2, widths = c(1, 1)
)
print(Pic_moral_complete)
ggsave(
  file.path(output_dir, "viso_moral_complete.pdf"),
  plot = Pic_moral_complete, width = figure_width, height = figure_height,
  units = "in", device = grDevices::pdf
)
message("Moral dilemma reasoning visualization completed.")
message("Figure saved to: ", file.path(output_dir, "viso_moral_complete.pdf"))
