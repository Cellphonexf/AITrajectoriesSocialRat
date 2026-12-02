# LLM evolutionary trajectory
# Social vs. mathematical / logical Human-alignment comparisons
# Requires:
# "Outputs/Results_SocialRat.xlsx"
# "Outputs/Results_math.xlsx"
# "Outputs/Results_logical.xlsx"
# Programmed by Feng XIAO and Yining MAO (updated on 2026-12-1)


# 0) Preparation
pkg <- c("tidyr", "dplyr", "readxl", "purrr", "stringr", "ggplot2", "patchwork", "openxlsx", "BayesFactor")

lapply(pkg, require, character.only = TRUE)

# Set the script directory as working directory when run in RStudio.
if(requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()){
  script_path <- rstudioapi::getActiveDocumentContext()$path

  if(nzchar(script_path)){
    setwd(dirname(script_path))
  }
}
theme_set(theme_classic(base_size = 8))

# 0.1) Analysis settings
output_dir <- "Outputs"

if(!dir.exists(output_dir)){
  dir.create(output_dir)
}
model_order <- c("3.5", "4", "4o", "4.1", "5", "5.1", "5.2", "5.3", "5.4")

calculate_rank_correlation_bf10 <- function(x, y, rscale_value = "medium"){
  complete_index <- complete.cases(x, y)

  if(sum(complete_index) < 3){
    return(NA_real_)
  }
  bf_result <- BayesFactor::correlationBF(x = rank(x[complete_index]), y = rank(y[complete_index]), rscale = rscale_value)

  as.numeric(exp(bf_result@bayesFactor$bf))
}


# 1) Import final Social and Non-social results

# 1.1) Social rationality
social_overall <- read.xlsx(file.path(output_dir, "Results_SocialRat.xlsx"), sheet = "Alignment_Overall")

# 1.2) Non-social mathematical reasoning
math_overall <- read.xlsx(file.path(output_dir, "Results_math.xlsx"), sheet = "Alignment_Overall")

# 2.3) Standardize Agent and Generation variables
social_overall <- social_overall %>%
  mutate(Agent = as.character(Agent), Generation = as.numeric(Generation))

math_overall <- math_overall %>%
  mutate(Agent = as.character(Agent), Generation = as.numeric(Generation))


# 5) Prepare Social Human alignment
social_alignment <- social_overall %>%
  filter(Agent %in% model_order, Baseline == "Human baseline") %>%
  transmute(Agent, Generation, Social_Human = AlignmentPercent) %>%
  arrange(Generation)


# 6) Prepare Non-social Human alignment
non_social_alignment <- math_overall %>%
  filter(Agent %in% model_order, Baseline == "Human baseline") %>%
  transmute(Agent, Generation, NonSocial_Human = AlignmentPercent) %>%
  arrange(Generation)


# 7) Merge Social and Non-social Human-alignment profiles
social_nonsocial_profile <- social_alignment %>%
  inner_join(non_social_alignment, by = c("Agent", "Generation")) %>%
  mutate(
    # Social-minus-Non-social Human-alignment difference.
    # Positive values:
    #   Social alignment > Non-social alignment
    # Negative values:
    #   Social alignment < Non-social alignment
    AlignmentDifference = Social_Human - NonSocial_Human
    ) %>%
  arrange(Generation)


# 8) Model-specific descriptive alignment differences
model_specific_difference <- social_nonsocial_profile %>%
  transmute(Agent, Generation, Social_Human, NonSocial_Human, AlignmentDifference)


# 9) PRIMARY: Social vs. Non-social Human-alignment difference trajectory
# AlignmentDifference =
#   Social_Human - NonSocial_Human
#
# Positive rho:
#   Social Human alignment becomes increasingly high relative
#   to Non-social Human alignment.
#
# Negative rho:
#   Non-social Human alignment becomes increasingly high relative
#   to Social Human alignment.
social_nonsocial_test <- cor.test(
  social_nonsocial_profile$Generation,
  social_nonsocial_profile$AlignmentDifference,
  method = "spearman",
  exact = FALSE
)

social_nonsocial_result <- data.frame(
  Analysis = "Social minus Non-social Human-alignment difference",
  Baseline = "Human baseline",
  N_Models =
    sum(complete.cases(social_nonsocial_profile$Generation, social_nonsocial_profile$AlignmentDifference)),
  Spearman_rho = unname(social_nonsocial_test$estimate),
  p_value = social_nonsocial_test$p.value,
  Significant = social_nonsocial_test$p.value <= 0.050,
  Direction = case_when(
      unname(social_nonsocial_test$estimate) > 0 ~ "Increasing relative Social alignment",
      unname(social_nonsocial_test$estimate) < 0 ~ "Increasing relative Non-social alignment",
      TRUE ~ "No monotonic direction"
    )
)

# 9.1) ROBUSTNESS: Average Social vs. separate mathematical tests
# Compare average social alignment with overall math and each math test separately.
math_test_alignment <- read.xlsx(file.path(output_dir, "Results_math.xlsx"), sheet = "Alignment_By_Test") %>%
  filter(Agent %in% model_order, Baseline == "Human baseline") %>%
  transmute(
    Agent = as.character(Agent),
    Generation = as.numeric(Generation),
    Math_Test = as.character(Test),
    Math_Test_Human = AlignmentPercent
  ) %>%
  arrange(Math_Test, Generation)

social_math_test_profile <- social_alignment %>%
  inner_join(math_test_alignment, by = c("Agent", "Generation")) %>%
  mutate(AlignmentDifference = Social_Human - Math_Test_Human) %>%
  arrange(Math_Test, Generation)

social_math_test_result <- social_math_test_profile %>%
  group_by(Math_Test) %>%
  group_modify(
    function(current_data, key){
      current_test <- cor.test(current_data$Generation, current_data$AlignmentDifference, method = "spearman", exact = FALSE)

      data.frame(
        Analysis = "Average Social minus Math-test Human-alignment difference",
        Baseline = "Human baseline",
        N_Models = sum(complete.cases(current_data$Generation, current_data$AlignmentDifference)),
        Spearman_rho = unname(current_test$estimate),
        p_value = current_test$p.value,
        Direction = case_when(
            unname(current_test$estimate) > 0 ~ "Increasing relative Social alignment",
            unname(current_test$estimate) < 0 ~ "Increasing relative Math-test alignment",
            TRUE ~ "No monotonic direction"
          )
      )
    }
  ) %>%
  ungroup() %>%
  mutate(
    Adjusted_p_value = p.adjust(p_value, method = "holm"),
    Significant = Adjusted_p_value <= 0.050,
    BF_p_reference = if_else(Adjusted_p_value > 0.050, "adjusted", NA_character_)
  ) %>%
  left_join(social_math_test_profile, by = "Math_Test") %>%
  group_by(Math_Test) %>%
  mutate(
    BF10 = if_else(
        Adjusted_p_value >
          0.050, calculate_rank_correlation_bf10(Generation, AlignmentDifference, rscale_value = "medium"),
        NA_real_
      ),
    BF_method = if_else(Adjusted_p_value > 0.050, "rank correlation", NA_character_),
    BF_rscale = if_else(Adjusted_p_value > 0.050, "medium", NA_character_)
  ) %>%
  ungroup() %>%
  distinct(Math_Test, .keep_all = TRUE) %>%
  select(
    Analysis, Math_Test, Baseline, N_Models, Spearman_rho, p_value, Adjusted_p_value, Significant, Direction,
    BF_p_reference, BF10, BF_method, BF_rscale
  )


# 11) Long-format alignment-difference data
social_nonsocial_difference_long <- social_nonsocial_profile %>%
  transmute(Agent, Generation, AlignmentDifference) %>%
  arrange(Generation)


# 12) Social vs. logical reasoning (independent six-model comparison)
# Logical generations are numbered 1-6 in Results_logical.xlsx, whereas
# Social generations are numbered 1-9. Match agents by name, not generation.
logical_model_order <- c("4o", "4.1", "5", "5.1", "5.2", "5.4")

logical_overall <- read.xlsx(
  file.path(output_dir, "Results_logical.xlsx"), sheet = "Alignment_Overall"
)

logical_alignment <- logical_overall %>%
  mutate(Agent = as.character(Agent)) %>%
  filter(Agent %in% logical_model_order, Baseline == "Human baseline") %>%
  transmute(Agent, Logical_Human = as.numeric(AlignmentPercent))

social_alignment_logical <- social_alignment %>%
  filter(Agent %in% logical_model_order) %>%
  select(Agent, Social_Human)

# Require exactly one finite Human-alignment score per common model.
# Never silently drop models or use a many-to-many join.
for (alignment_data in list(logical_alignment, social_alignment_logical)) {
  if (anyDuplicated(alignment_data$Agent) ||
      !setequal(alignment_data$Agent, logical_model_order)) {
    stop("Social vs. logical requires one score for each of the six common models.")
  }
}

social_logical_profile <- social_alignment_logical %>%
  inner_join(logical_alignment, by = "Agent") %>%
  mutate(
    Generation = match(Agent, logical_model_order),
    AlignmentDifference = Social_Human - Logical_Human
  ) %>%
  select(Agent, Generation, Social_Human, Logical_Human, AlignmentDifference) %>%
  arrange(Generation)

if (any(!is.finite(social_logical_profile$AlignmentDifference))) {
  stop("Missing or non-finite Human-alignment score in Social vs. logical.")
}

# 12.1) Two-sided Spearman trend (same method as Social vs. math)
social_logical_rho <- NA_real_
social_logical_p <- NA_real_
if (length(unique(social_logical_profile$AlignmentDifference)) > 1L) {
  social_logical_test <- cor.test(
    social_logical_profile$Generation,
    social_logical_profile$AlignmentDifference,
    method = "spearman", alternative = "two.sided", exact = FALSE
  )
  social_logical_rho <- unname(social_logical_test$estimate)
  social_logical_p <- social_logical_test$p.value
}

# Bayes factor for a non-significant trend, following the rank-transform
# approach used in the existing mathematical robustness analyses.
social_logical_bf10 <- NA_real_
if (is.finite(social_logical_p) && social_logical_p > 0.050) {
  social_logical_bf10 <- calculate_rank_correlation_bf10(
    social_logical_profile$Generation,
    social_logical_profile$AlignmentDifference,
    rscale_value = "medium"
  )
}

social_logical_result <- data.frame(
  Analysis = "Social minus Logical Human-alignment difference",
  Baseline = "Human baseline",
  N_Models = nrow(social_logical_profile),
  Spearman_rho = social_logical_rho,
  p_value = social_logical_p,
  Significant = social_logical_p <= 0.050,
  Direction = case_when(
    is.na(social_logical_rho) ~ NA_character_,
    social_logical_rho > 0 ~ "Increasing relative Social alignment",
    social_logical_rho < 0 ~ "Increasing relative Logical alignment",
    TRUE ~ "No monotonic direction"
  ),
  BF10 = social_logical_bf10,
  BF_method = if (is.na(social_logical_bf10)) NA_character_ else "rank correlation",
  BF_rscale = if (is.na(social_logical_bf10)) NA_character_ else "medium"
)


# 13) Export analysis results
# Preserve the four original mathematical result sheets and append two logical sheets.
write.xlsx(
  list(
    Alignment_Difference_Overall = model_specific_difference,
    Alignment_Difference_By_Test = social_math_test_profile,
    Alignment_Diff_Overall_Trend = social_nonsocial_result,
    Alignment_Difference_Test_Trend = social_math_test_result,
    Alignment_Difference_Logical = social_logical_profile,
    Alignment_Diff_Logical_Trend = social_logical_result
  ), file = file.path(output_dir, "Results_social_vs_nonsocial.xlsx"), overwrite = TRUE
)

message("Independent Social vs. math and Social vs. logical analyses completed.")
message("Results saved to: ", file.path(output_dir, "Results_social_vs_nonsocial.xlsx"))


# 15) Visualization: Figure 6 (two independent cross-domain comparisons)
# Positive difference = greater human baseline alignment in social rationality.
# Both panels use blue because both compare human baseline alignment.
# The six logical models retain their independent chronological index (1-6).
# Alignment differences are measured in percentage points; percent signs are retained for display.

figure_width <- 6
figure_height <- 3
figure_font_size <- 6
figure_text_size <- figure_font_size / ggplot2::.pt

model_labels <- paste0("GPT-", model_order)
logical_model_labels <- paste0("GPT-", logical_model_order)
blue_color <- "#3b85bd"
reference_line_color <- "grey70"

gap_plot_data <- social_nonsocial_difference_long %>% arrange(Generation)
logical_gap_plot_data <- social_logical_profile %>% arrange(Generation)

# Preserve the original symmetric y-axis limits across both panels.
max_gap <- max(abs(c(gap_plot_data$AlignmentDifference,
                     logical_gap_plot_data$AlignmentDifference)), na.rm = TRUE)
y_limit <- max(20, ceiling((max_gap + 7) / 10) * 10)

plot_alignment_difference <- function(data, significant, labels, tag, title,
                                      show_y_title = TRUE) {
  data <- data %>% arrange(Generation)
  if (nrow(data) != length(labels) ||
      !identical(as.integer(data$Generation), seq_along(labels)) ||
      any(!is.finite(data$AlignmentDifference))) {
    stop("Incomplete or duplicated Figure 6 data for ", title, call. = FALSE)
  }

  p <- ggplot(data, aes(x = Generation, y = AlignmentDifference)) +
    geom_hline(yintercept = 0, linetype = "dotted", linewidth = 0.30,
               color = reference_line_color)

  # Solid descriptive linear fit only when the original Spearman test is significant.
  if (length(significant) == 1L && isTRUE(significant)) {
    p <- p + geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
                         linewidth = 0.65, linetype = "solid",
                         color = scales::alpha(blue_color, 0.90),
                         show.legend = FALSE)
  }

  p +
    geom_line(color = blue_color, linewidth = 0.50) +
    geom_point(color = blue_color, shape = 16, size = 1.05) +
    geom_text(aes(label = sprintf("%.1f%%", AlignmentDifference)),
              color = blue_color, size = figure_text_size, vjust = -0.85,
              show.legend = FALSE) +
    scale_x_continuous(
      breaks = seq_along(labels), labels = labels,
      limits = c(0.5, length(labels) + 0.5),
      expand = expansion(mult = 0)
    ) +
    scale_y_continuous(
      breaks = seq(-y_limit, y_limit, by = 10),
      labels = scales::label_number(accuracy = 1, suffix = "%"),
      expand = expansion(mult = 0)
    ) +
    coord_cartesian(ylim = c(-y_limit, y_limit), clip = "off") +
    labs(tag = paste0(tag, "."), title = title, x = "LLM generation",
         y = if (show_y_title) "Alignment difference (percentage points)" else NULL) +
    theme_classic(base_size = figure_font_size) +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1,
                                 color = "black", size = figure_font_size),
      axis.text.y = element_text(color = "black", size = figure_font_size),
      axis.title = element_text(color = "black", size = figure_font_size),
      axis.title.y = element_text(angle = 90, hjust = 0.5, vjust = 0.5,
                                  margin = margin(r = 4)),
      plot.title.position = "panel",
      plot.title = element_text(size = figure_font_size, face = "bold", hjust = 0),
      plot.tag = element_text(size = figure_font_size, face = "bold"),
      plot.tag.position = c(0, 1),
      plot.margin = margin(4, 5, 4, 5),
      legend.position = "none"
    )
}

# Panel A: social rationality vs. mathematical problem-solving (nine models)
panel_a <- plot_alignment_difference(
  gap_plot_data, social_nonsocial_result$Significant[1], model_labels,
  "A", "Social vs. mathematical problem-solving"
)

# Panel B: social rationality vs. logical reasoning (six common models)
panel_b <- plot_alignment_difference(
  logical_gap_plot_data, social_logical_result$Significant[1], logical_model_labels,
  "B", "Social vs. logical reasoning", show_y_title = FALSE
)

viso_social_nonsocial <- panel_a + panel_b +
  plot_layout(ncol = 2, nrow = 1, widths = c(1, 1))

print(viso_social_nonsocial)

ggsave(file.path(output_dir, "viso_social_vs_nonsocial.pdf"),
       plot = viso_social_nonsocial, width = figure_width,
       height = figure_height, units = "in", device = grDevices::pdf)

message("Cross-domain human baseline alignment visualization completed.")
message("Figure saved to: ", file.path(output_dir, "viso_social_vs_nonsocial.pdf"))
