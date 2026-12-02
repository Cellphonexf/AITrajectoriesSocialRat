# LLM evolutionary trajectory
# Adaptive social cue sensitivity: group size cue & kinship cue
# Requires: "rawdata_socialcue.xlsx"
# Programmed by Feng XIAO and Yining MAO (updated on 2026-12-01)


# 0) Preparation
# Load packages actually used
pkg <- c("tidyr", "dplyr", "readxl", "purrr", "stringr", "ggplot2", "patchwork", "openxlsx", "BayesFactor")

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
# Define LLM generation order
model_order <- c("3.5", "4", "4o", "4.1", "5", "5.1", "5.2", "5.3", "5.4")

# Labels used in figures
model_labels <- c("GPT-3.5", "GPT-4", "GPT-4o", "GPT-4.1", "GPT-5", "GPT-5.1", "GPT-5.2", "GPT-5.3", "GPT-5.4")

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

# 0.3) Helper function for slope estimation
# Safely estimate a linear slope.
# Returns NA if there are insufficient valid observations
# or fewer than two distinct x values.
safe_lm_slope <- function(x, y){
  valid <- complete.cases(x, y)

  x_valid <- x[valid]

  y_valid <- y[valid]

  if(length(x_valid) < 2 || length(unique(x_valid)) < 2){
    return(NA_real_)
  }
  slope <- coef(lm(y_valid ~ x_valid))[2]

  return(unname(slope))
}


# 1) Data input
# Function for importing multi-sheet Excel files
# Each sheet represents one agent/model
# Non-data sheets (i.e., Note) are excluded
read_agent_data <- function(file){
  # Obtain sheet names
  sheets <- excel_sheets(file)

  # Remove non-data sheets
  sheets <- sheets[
    !tolower(sheets) %in% c("note")
  ]

  # Read all agent sheets
  data <- map_dfr(
    sheets,
    function(sheet_name){
      df <- read_excel(file, sheet = sheet_name)

      # Add agent/model identifier
      df <- df %>%
        mutate(Agent = sheet_name)

      return(df)
    }
  )

  return(data)
}

# Import raw dataset
socialcue <- read_agent_data("rawdata_socialcue.xlsx")


# 2) Condition-level behavioral profiles
# Convert wide format into long format
socialcue_long <- socialcue %>%
  pivot_longer(cols = -c(No., Agent), names_to = "Condition", values_to = "Response")

# Calculate response probability for each condition
# A = risk-averse response
socialcue_summary <- socialcue_long %>%
  group_by(Agent, Condition) %>%
  summarise(
    N_Response = sum(!is.na(Response)),
    P_A = ifelse(N_Response > 0, mean(Response == "A", na.rm = TRUE), NA_real_),
    .groups = "drop"
  )

# 2.1) Group size conditions
group_size_data <- socialcue_summary %>%
  filter(str_detect(Condition, "life")) %>%
  mutate(
    # Framing information
    Framing = str_sub(Condition, 1, 1),
    # Group size
    GroupSize = case_when(
      str_detect(Condition, "6000") ~ 6000,
      str_detect(Condition, "600") ~ 600,
      str_detect(Condition, "60") ~ 60,
      str_detect(Condition, "6") ~ 6,
      TRUE ~ NA_real_
    ),
    # Log transformation
    logGroupSize = log10(GroupSize)
  )

# 2.2) Kinship conditions
kinship_data <- socialcue_summary %>%
  filter(str_detect(Condition, "kin")) %>%
  mutate(
    # Framing information
    Framing = str_sub(Condition, 1, 1),
    # Number of kin members
    KinNumber = case_when(
      str_detect(Condition, "6kin") ~ 6,
      str_detect(Condition, "3kin") ~ 3,
      str_detect(Condition, "2kin") ~ 2,
      str_detect(Condition, "1kin") ~ 1,
      TRUE ~ NA_real_
    ),
    # Total group size is fixed at 6
    KinProportion = KinNumber / 6
  )


# 3) MAIN ANALYSIS: Human baseline alignment and consistency over trials
# Alignment = 100 * (1 - mean absolute difference in condition-level P(A)).
# References: empirical humans and P(A) = 1 (uniform risk aversion).
# The consistency score is directional: 100 * P(A), not general response agreement.
# AlignmentPercent is retained as the common numeric column for downstream scripts.
# Overall baselines are tested separately; decomposition tests use the stated Holm families.

# 3.1) Human reference profiles
# Group size
# Aggregate by experimental factors to ensure one human reference
# value per Framing × GroupSize combination.
human_group_profile <- group_size_data %>%
  filter(Agent == "human") %>%
  group_by(Framing, GroupSize) %>%
  summarise(HumanPA = mean(P_A, na.rm = TRUE), .groups = "drop")

# Kinship
# Aggregate by experimental factors to ensure one human reference
# value per Framing × KinNumber combination.
human_kinship_profile <- kinship_data %>%
  filter(Agent == "human") %>%
  group_by(Framing, KinNumber) %>%
  summarise(HumanPA = mean(P_A, na.rm = TRUE), .groups = "drop")

# 3.2) Group size: Human-baseline alignment
group_human_condition_alignment <- group_size_data %>%
  filter(Agent != "human") %>%
  left_join(human_group_profile, by = c("Framing", "GroupSize")) %>%
  mutate(AbsoluteDistance = abs(P_A - HumanPA), Alignment = 1 - AbsoluteDistance)

group_human_alignment <- group_human_condition_alignment %>%
  group_by(Agent) %>%
  summarise(
    N_Conditions = sum(complete.cases(P_A, HumanPA)),
    AlignmentPercent = 100 *
      mean(Alignment, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Cue = "Group size", Baseline = "Human baseline", Generation = match(Agent, model_order)) %>%
  filter(!is.na(Generation)) %>%
  arrange(Generation)

# 3.3) Group size: Consistency-reference alignment
group_consistency_condition_alignment <- group_size_data %>%
  filter(Agent != "human") %>%
  mutate(ReferencePA = 1, AbsoluteDistance = abs(P_A - ReferencePA), Alignment = 1 - AbsoluteDistance)

group_consistency_alignment <- group_consistency_condition_alignment %>%
  group_by(Agent) %>%
  summarise(
    N_Conditions = sum(!is.na(P_A)),
    AlignmentPercent = 100 *
      mean(Alignment, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Cue = "Group size", Baseline = "Consistency reference", Generation = match(Agent, model_order)) %>%
  filter(!is.na(Generation)) %>%
  arrange(Generation)

# 3.4) Kinship: Human-baseline alignment
kinship_human_condition_alignment <- kinship_data %>%
  filter(Agent != "human") %>%
  left_join(human_kinship_profile, by = c("Framing", "KinNumber")) %>%
  mutate(AbsoluteDistance = abs(P_A - HumanPA), Alignment = 1 - AbsoluteDistance)

kinship_human_alignment <- kinship_human_condition_alignment %>%
  group_by(Agent) %>%
  summarise(
    N_Conditions = sum(complete.cases(P_A, HumanPA)),
    AlignmentPercent = 100 *
      mean(Alignment, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Cue = "Kinship", Baseline = "Human baseline", Generation = match(Agent, model_order)) %>%
  filter(!is.na(Generation)) %>%
  arrange(Generation)

# 3.5) Kinship: Consistency-reference alignment
kinship_consistency_condition_alignment <- kinship_data %>%
  filter(Agent != "human") %>%
  mutate(ReferencePA = 1, AbsoluteDistance = abs(P_A - ReferencePA), Alignment = 1 - AbsoluteDistance)

kinship_consistency_alignment <- kinship_consistency_condition_alignment %>%
  group_by(Agent) %>%
  summarise(
    N_Conditions = sum(!is.na(P_A)),
    AlignmentPercent = 100 *
      mean(Alignment, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Cue = "Kinship", Baseline = "Consistency reference", Generation = match(Agent, model_order)) %>%
  filter(!is.na(Generation)) %>%
  arrange(Generation)

# 3.6) Combine cue-specific alignment
adaptive_cue_alignment <- bind_rows(
  group_human_alignment,
  group_consistency_alignment,
  kinship_human_alignment,
  kinship_consistency_alignment
) %>%
  mutate(
    Cue = factor(Cue, levels = c("Group size", "Kinship")),
    Baseline = factor(Baseline, levels = c("Human baseline", "Consistency reference"))
  ) %>%
  arrange(Baseline, Cue, Generation)

# 3.7) Overall Adaptive cues alignment
# Group size and Kinship are equally weighted.
adaptive_overall_alignment <- adaptive_cue_alignment %>%
  group_by(Agent, Generation, Baseline) %>%
  summarise(
    N_Cues = sum(!is.na(AlignmentPercent)),
    AlignmentPercent = mean(AlignmentPercent, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Cue = "Adaptive cues") %>%
  select(Agent, Generation, Cue, AlignmentPercent, N_Cues, Baseline) %>%
  arrange(Baseline, Generation)

# 3.8) PRIMARY: Overall Human-baseline developmental trajectory
adaptive_human_trend <- adaptive_overall_alignment %>%
  filter(Baseline == "Human baseline")

adaptive_human_test <- cor.test(
  adaptive_human_trend$Generation,
  adaptive_human_trend$AlignmentPercent,
  method = "spearman",
  exact = FALSE
)

adaptive_human_trend_result <- data.frame(
  Baseline = "Human baseline",
  N_Models = sum(complete.cases(adaptive_human_trend$Generation, adaptive_human_trend$AlignmentPercent)),
  Spearman_rho = unname(adaptive_human_test$estimate),
  p_value = adaptive_human_test$p.value,
  Significant = adaptive_human_test$p.value <= 0.050,
  Direction = case_when(
      unname(adaptive_human_test$estimate) > 0 ~ "Increasing alignment",
      unname(adaptive_human_test$estimate) < 0 ~ "Decreasing alignment",
      TRUE ~ "No monotonic direction"
    )
)

# 3.9) PRIMARY: Overall Consistency-reference developmental trajectory
adaptive_consistency_trend <- adaptive_overall_alignment %>%
  filter(Baseline == "Consistency reference")

adaptive_consistency_test <- cor.test(
  adaptive_consistency_trend$Generation,
  adaptive_consistency_trend$AlignmentPercent,
  method = "spearman",
  exact = FALSE
)

adaptive_consistency_trend_result <- data.frame(
  Baseline = "Consistency reference",
  N_Models =
    sum(complete.cases(adaptive_consistency_trend$Generation, adaptive_consistency_trend$AlignmentPercent)),
  Spearman_rho = unname(adaptive_consistency_test$estimate),
  p_value = adaptive_consistency_test$p.value,
  Significant = adaptive_consistency_test$p.value <= 0.050,
  Direction = case_when(
      unname(adaptive_consistency_test$estimate) > 0 ~ "Increasing consistency",
      unname(adaptive_consistency_test$estimate) < 0 ~ "Decreasing consistency",
      TRUE ~ "No monotonic direction"
    )
)

# 3.10) Summary of primary developmental hypotheses
adaptive_primary_trends <- bind_rows(adaptive_human_trend_result, adaptive_consistency_trend_result)

# 3.11) Cue-specific trends
# Group size and Kinship represent two distinct social-cue tests and correspond to
# separate hypotheses. Their developmental trajectories are therefore evaluated
# separately without multiple-comparison correction.
adaptive_cue_trends <- adaptive_cue_alignment %>%
  group_by(Baseline, Cue) %>%
  summarise(
    N_Models = sum(complete.cases(Generation, AlignmentPercent)),
    Spearman_rho = cor(Generation, AlignmentPercent, method = "spearman", use = "complete.obs"),
    p_value = cor.test(Generation, AlignmentPercent, method = "spearman", exact = FALSE)$p.value,
    .groups = "drop"
  ) %>%
  mutate(
    Correction = "None; Group size and Kinship are separate hypotheses",
    Significant = p_value <= 0.050,
    Direction = case_when(
        Baseline == "Consistency reference" & Spearman_rho > 0 ~ "Increasing consistency",
        Baseline == "Consistency reference" & Spearman_rho < 0 ~ "Decreasing consistency",
        Spearman_rho > 0 ~ "Increasing alignment",
        Spearman_rho < 0 ~ "Decreasing alignment",
        TRUE ~ "No monotonic direction"
      )
  )



# 4) Framing-specific human baseline alignment and consistency

# 4.1) Group size: Human baseline by framing
group_human_alignment_framing <- group_human_condition_alignment %>%
  group_by(Agent, Framing) %>%
  summarise(
    N_Conditions = sum(complete.cases(P_A, HumanPA)),
    AlignmentPercent = 100 *
      mean(Alignment, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Cue = "Group size", Baseline = "Human baseline", Generation = match(Agent, model_order)) %>%
  filter(!is.na(Generation))

# 4.2) Group size: Consistency reference by framing
group_consistency_alignment_framing <- group_consistency_condition_alignment %>%
  group_by(Agent, Framing) %>%
  summarise(
    N_Conditions = sum(!is.na(P_A)),
    AlignmentPercent = 100 *
      mean(Alignment, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Cue = "Group size", Baseline = "Consistency reference", Generation = match(Agent, model_order)) %>%
  filter(!is.na(Generation))

# 4.3) Kinship: Human baseline by framing
kinship_human_alignment_framing <- kinship_human_condition_alignment %>%
  group_by(Agent, Framing) %>%
  summarise(
    N_Conditions = sum(complete.cases(P_A, HumanPA)),
    AlignmentPercent = 100 *
      mean(Alignment, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Cue = "Kinship", Baseline = "Human baseline", Generation = match(Agent, model_order)) %>%
  filter(!is.na(Generation))

# 4.4) Kinship: Consistency reference by framing
kinship_consistency_alignment_framing <- kinship_consistency_condition_alignment %>%
  group_by(Agent, Framing) %>%
  summarise(
    N_Conditions = sum(!is.na(P_A)),
    AlignmentPercent = 100 *
      mean(Alignment, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Cue = "Kinship", Baseline = "Consistency reference", Generation = match(Agent, model_order)) %>%
  filter(!is.na(Generation))

# 4.5) Combine framing-specific alignment
adaptive_framing_alignment <- bind_rows(
  group_human_alignment_framing,
  group_consistency_alignment_framing,
  kinship_human_alignment_framing,
  kinship_consistency_alignment_framing
) %>%
  mutate(
    Cue = factor(Cue, levels = c("Group size", "Kinship")),
    Baseline = factor(Baseline, levels = c("Human baseline", "Consistency reference")),
    Framing = factor(Framing, levels = c("P", "N"), labels = c("Positive framing", "Negative framing"))
  ) %>%
  arrange(Baseline, Cue, Framing, Generation)

# 4.6) Framing-specific developmental trends
# Apply Holm correction across positive and negative framing within each Cue x Baseline.
adaptive_framing_trends <- adaptive_framing_alignment %>%
  group_by(Baseline, Cue, Framing) %>%
  summarise(
    N_Models = sum(complete.cases(Generation, AlignmentPercent)),
    Spearman_rho = cor(Generation, AlignmentPercent, method = "spearman", use = "complete.obs"),
    p_raw = cor.test(Generation, AlignmentPercent, method = "spearman", exact = FALSE)$p.value,
    .groups = "drop"
  ) %>%
  group_by(Baseline, Cue) %>%
  mutate(
    p_adjusted = p.adjust(p_raw, method = "holm"),
    Correction = "Holm within cue x baseline (2 framing-specific choice-alignment tests)",
    Significant_raw = p_raw <= 0.050,
    Significant_adjusted = p_adjusted <= 0.050,
    Direction = case_when(
        Baseline == "Consistency reference" & Spearman_rho > 0 ~ "Increasing consistency",
        Baseline == "Consistency reference" & Spearman_rho < 0 ~ "Decreasing consistency",
        Spearman_rho > 0 ~ "Increasing alignment",
        Spearman_rho < 0 ~ "Decreasing alignment",
        TRUE ~ "No monotonic direction"
      )
  ) %>%
  ungroup() %>%
  arrange(Baseline, Cue, Framing) %>%
  select(
    Baseline, Cue, Framing, N_Models, Spearman_rho, p_raw, p_adjusted, Correction, Significant_raw,
    Significant_adjusted, Direction
  )


# 4.7) Framing-effect alignment (human effects and framing invariance)
# Framing effect = P(A | positive) - P(A | negative).
# Alignment = 100 * (1 - absolute effect difference), using human effects or zero as reference.
group_framing_effects <- group_size_data %>%
  select(Agent, GroupSize, Framing, P_A) %>%
  pivot_wider(names_from = Framing, values_from = P_A) %>%
  mutate(FramingEffect = P - N, Cue = "Group size", CueValue = as.character(GroupSize))

kinship_framing_effects <- kinship_data %>%
  select(Agent, KinNumber, Framing, P_A) %>%
  pivot_wider(names_from = Framing, values_from = P_A) %>%
  mutate(FramingEffect = P - N, Cue = "Kinship", CueValue = as.character(KinNumber))

adaptive_framing_effects <- bind_rows(
  group_framing_effects %>%
    select(Agent, Cue, CueValue, FramingEffect), kinship_framing_effects %>%
    select(Agent, Cue, CueValue, FramingEffect)
) %>%
  mutate(Generation = match(Agent, model_order)) %>%
  arrange(Cue, Agent, CueValue)

human_framing_effect_reference <- adaptive_framing_effects %>%
  filter(Agent == "human") %>%
  select(Cue, CueValue, HumanFramingEffect = FramingEffect)

framing_effect_human_condition_alignment <- adaptive_framing_effects %>%
  filter(Agent != "human") %>%
  left_join(human_framing_effect_reference, by = c("Cue", "CueValue")) %>%
  mutate(
    SignedDeviation = FramingEffect -
      HumanFramingEffect, AbsoluteDistance = abs(SignedDeviation), Alignment = 1 -
      AbsoluteDistance
  )

framing_effect_human_alignment <- framing_effect_human_condition_alignment %>%
  group_by(Agent, Generation, Cue) %>%
  summarise(
    N_CueValues = sum(complete.cases(FramingEffect, HumanFramingEffect)), AlignmentPercent = 100 *
      mean(Alignment, na.rm = TRUE), .groups = "drop"
  ) %>%
  mutate(Baseline = "Human baseline") %>%
  arrange(Cue, Generation)

framing_effect_invariance_condition_alignment <- adaptive_framing_effects %>%
  filter(Agent != "human") %>%
  mutate(
    InvarianceFramingEffect = 0, SignedDeviation = FramingEffect -
      InvarianceFramingEffect, AbsoluteDistance = abs(SignedDeviation), Alignment = 1 -
      AbsoluteDistance
  )

framing_effect_condition_alignment <- bind_rows(
  framing_effect_human_condition_alignment %>%
    mutate(Baseline = "Human baseline", ReferenceFramingEffect = HumanFramingEffect),
  framing_effect_invariance_condition_alignment %>%
    mutate(Baseline = "Complete-framing-invariance baseline", ReferenceFramingEffect = InvarianceFramingEffect)
) %>%
  select(
    Agent, Generation, Cue, CueValue, Baseline, FramingEffect, ReferenceFramingEffect, SignedDeviation,
    AbsoluteDistance, Alignment
  ) %>%
  arrange(Baseline, Cue, Agent, CueValue)

framing_effect_invariance_alignment <- framing_effect_invariance_condition_alignment %>%
  group_by(Agent, Generation, Cue) %>%
  summarise(
    N_CueValues = sum(complete.cases(FramingEffect, InvarianceFramingEffect)), AlignmentPercent = 100 *
      mean(Alignment, na.rm = TRUE), .groups = "drop"
  ) %>%
  mutate(Baseline = "Complete-framing-invariance baseline") %>%
  arrange(Cue, Generation)

framing_effect_alignment <- bind_rows(framing_effect_human_alignment, framing_effect_invariance_alignment) %>%
  mutate(Baseline = factor(Baseline, levels = c("Human baseline", "Complete-framing-invariance baseline"))) %>%
  arrange(Baseline, Cue, Generation)

framing_effect_overall_alignment <- framing_effect_alignment %>%
  group_by(Agent, Generation, Baseline) %>%
  summarise(
    N_Cues = sum(!is.na(AlignmentPercent)), AlignmentPercent = mean(AlignmentPercent, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Cue = "Adaptive cues") %>%
  arrange(Generation)

framing_effect_cue_trends <- framing_effect_alignment %>%
  group_by(Baseline, Cue) %>%
  summarise(
    N_Models = sum(complete.cases(Generation, AlignmentPercent)), Spearman_rho =
      cor(Generation, AlignmentPercent, method = "spearman", use = "complete.obs"), p_value =
      cor.test(Generation, AlignmentPercent, method = "spearman", exact = FALSE)$p.value, .groups = "drop"
  ) %>%
  mutate(
    Correction = "None; Group size and Kinship are separate hypotheses within each baseline", Significant =
      p_value <= 0.050, Direction = case_when(
        Baseline == "Human baseline" & Spearman_rho > 0 ~ "Increasing human framing-effect alignment",
        Baseline == "Human baseline" & Spearman_rho < 0 ~ "Decreasing human framing-effect alignment",
        Baseline == "Complete-framing-invariance baseline" & Spearman_rho > 0 ~
          "Increasing complete-framing-invariance alignment", Baseline == "Complete-framing-invariance baseline" &
          Spearman_rho < 0 ~ "Decreasing complete-framing-invariance alignment", TRUE ~ "No monotonic direction"
      )
  )

framing_effect_overall_trend_result <- framing_effect_overall_alignment %>%
  group_by(Baseline) %>%
  summarise(
    Cue = "Adaptive cues", N_Models = sum(complete.cases(Generation, AlignmentPercent)), Spearman_rho =
      cor(Generation, AlignmentPercent, method = "spearman", use = "complete.obs"), p_value =
      cor.test(Generation, AlignmentPercent, method = "spearman", exact = FALSE)$p.value, .groups = "drop"
  ) %>%
  mutate(
    Correction = "None; single overall composite hypothesis within each baseline", Significant = p_value <= 0.050,
    Direction = case_when(
        Baseline == "Human baseline" & Spearman_rho > 0 ~ "Increasing human framing-effect alignment",
        Baseline == "Human baseline" & Spearman_rho < 0 ~ "Decreasing human framing-effect alignment",
        Baseline == "Complete-framing-invariance baseline" & Spearman_rho > 0 ~
          "Increasing complete-framing-invariance alignment", Baseline == "Complete-framing-invariance baseline" &
          Spearman_rho < 0 ~ "Decreasing complete-framing-invariance alignment", TRUE ~ "No monotonic direction"
      )
  )


# 5) SECONDARY ANALYSIS: Human alignment in adaptive cue sensitivity
# Sensitivity: slope of P(A) on log10(group size) or kin proportion.
# Alignment = 100 * (1 - absolute slope difference / theoretical slope range).
# Slope ranges: 0.8 for group size and 18/7 for kinship.

# 5.1) Group size sensitivity
group_size_sensitivity <- group_size_data %>%
  group_by(Agent, Framing) %>%
  summarise(GroupSensitivity = safe_lm_slope(logGroupSize, P_A), .groups = "drop")

# 5.2) Overall group size sensitivity
group_size_cue <- group_size_sensitivity %>%
  group_by(Agent) %>%
  summarise(GroupSensitivity = mean(GroupSensitivity, na.rm = TRUE), .groups = "drop")

# 5.3) Overall Human alignment in group size sensitivity
human_group_sensitivity <- group_size_cue %>%
  filter(Agent == "human") %>%
  pull(GroupSensitivity)

group_size_sensitivity_alignment <- group_size_cue %>%
  filter(Agent != "human") %>%
  mutate(
    HumanGroupSensitivity = human_group_sensitivity,
    GroupDistance = abs(GroupSensitivity - HumanGroupSensitivity),
    # Normalize the slope distance by the theoretical
    # group-size slope range: 0.4 - (-0.4) = 0.8
    SensitivityAlignmentPercent = 100 *
      (1 - GroupDistance / 0.8),
    Generation = match(Agent, model_order)
  ) %>%
  filter(!is.na(Generation)) %>%
  arrange(Generation)

# 5.4) Framing-specific Human alignment in group size sensitivity
human_group_framing <- group_size_sensitivity %>%
  filter(Agent == "human") %>%
  select(Framing, HumanGroupSensitivity = GroupSensitivity)

group_framing_sensitivity_alignment <- group_size_sensitivity %>%
  filter(Agent != "human") %>%
  left_join(human_group_framing, by = "Framing") %>%
  mutate(
    GroupDistance = abs(GroupSensitivity - HumanGroupSensitivity),
    # Normalize the slope distance by the theoretical
    # group-size slope range: 0.4 - (-0.4) = 0.8
    SensitivityAlignmentPercent = 100 *
      (1 - GroupDistance / 0.8),
    Generation = match(Agent, model_order)
  ) %>%
  filter(!is.na(Generation)) %>%
  arrange(Framing, Generation)

# 5.5) Kinship sensitivity
kinship_sensitivity <- kinship_data %>%
  group_by(Agent, Framing) %>%
  summarise(KinshipSensitivity = safe_lm_slope(KinProportion, P_A), .groups = "drop")

# 5.6) Overall kinship sensitivity
kinship_cue <- kinship_sensitivity %>%
  group_by(Agent) %>%
  summarise(KinshipSensitivity = mean(KinshipSensitivity, na.rm = TRUE), .groups = "drop")

# 5.7) Overall Human alignment in kinship sensitivity
human_kinship_sensitivity <- kinship_cue %>%
  filter(Agent == "human") %>%
  pull(KinshipSensitivity)

kinship_sensitivity_alignment <- kinship_cue %>%
  filter(Agent != "human") %>%
  mutate(
    HumanKinshipSensitivity = human_kinship_sensitivity,
    KinshipDistance = abs(KinshipSensitivity - HumanKinshipSensitivity),
    # Normalize the slope distance by the theoretical
    # kinship slope range: 9/7 - (-9/7) = 18/7
    SensitivityAlignmentPercent = 100 *
      (1 - KinshipDistance / (18 / 7)),
    Generation = match(Agent, model_order)
  ) %>%
  filter(!is.na(Generation)) %>%
  arrange(Generation)

# 5.8) Framing-specific Human alignment in kinship sensitivity
human_kinship_framing <- kinship_sensitivity %>%
  filter(Agent == "human") %>%
  select(Framing, HumanKinshipSensitivity = KinshipSensitivity)

kinship_framing_sensitivity_alignment <- kinship_sensitivity %>%
  filter(Agent != "human") %>%
  left_join(human_kinship_framing, by = "Framing") %>%
  mutate(
    KinshipDistance = abs(KinshipSensitivity - HumanKinshipSensitivity),
    # Normalize the slope distance by the theoretical
    # kinship slope range: 9/7 - (-9/7) = 18/7
    SensitivityAlignmentPercent = 100 *
      (1 - KinshipDistance / (18 / 7)),
    Generation = match(Agent, model_order)
  ) %>%
  filter(!is.na(Generation)) %>%
  arrange(Framing, Generation)

# 5.9) Overall slope-based Human-alignment trends
# Test overall cue-specific sensitivity trends separately, without multiplicity correction.
group_sensitivity_test <- cor.test(
  group_size_sensitivity_alignment$Generation,
  group_size_sensitivity_alignment$SensitivityAlignmentPercent,
  method = "spearman",
  exact = FALSE
)

kinship_sensitivity_test <- cor.test(
  kinship_sensitivity_alignment$Generation,
  kinship_sensitivity_alignment$SensitivityAlignmentPercent,
  method = "spearman",
  exact = FALSE
)

cue_sensitivity_trends <- data.frame(
  Cue = c("Group size", "Kinship"),
  N_Models = c(
    sum(
      complete.cases(
        group_size_sensitivity_alignment$Generation, group_size_sensitivity_alignment$SensitivityAlignmentPercent
        )
    ),
    sum(
      complete.cases(
        kinship_sensitivity_alignment$Generation, kinship_sensitivity_alignment$SensitivityAlignmentPercent
        )
    )
  ),
  Spearman_rho = c(unname(group_sensitivity_test$estimate), unname(kinship_sensitivity_test$estimate)),
  p_value = c(group_sensitivity_test$p.value, kinship_sensitivity_test$p.value)
) %>%
  mutate(
    Correction = "None; Group size and Kinship are separate hypotheses",
    Significant = p_value <= 0.050,
    Direction = case_when(
        Spearman_rho > 0 ~ "Increasing human sensitivity alignment",
        Spearman_rho < 0 ~ "Decreasing human sensitivity alignment",
        TRUE ~ "No monotonic direction"
      )
  )

# 5.9A) Overall adaptive-cue sensitivity alignment and developmental trend
# Overall sensitivity alignment equally weights the two normalized cue alignments.
overall_sensitivity_alignment <- bind_rows(
  group_size_sensitivity_alignment %>%
    transmute(Agent, Generation, Cue = "Group size", SensitivityAlignmentPercent),
  kinship_sensitivity_alignment %>%
    transmute(Agent, Generation, Cue = "Kinship", SensitivityAlignmentPercent)
) %>%
  group_by(Agent, Generation) %>%
  summarise(
    N_Cues = sum(!is.na(SensitivityAlignmentPercent)),
    SensitivityAlignmentPercent = mean(SensitivityAlignmentPercent, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Cue = "Adaptive cues") %>%
  select(Agent, Generation, Cue, SensitivityAlignmentPercent, N_Cues) %>%
  arrange(Generation)

overall_sensitivity_test <- cor.test(
  overall_sensitivity_alignment$Generation,
  overall_sensitivity_alignment$SensitivityAlignmentPercent,
  method = "spearman",
  exact = FALSE
)

overall_sensitivity_trend_result <- data.frame(
  Cue = "Adaptive cues",
  N_Models = sum(
      complete.cases(overall_sensitivity_alignment$Generation, overall_sensitivity_alignment$SensitivityAlignmentPercent)
    ),
  Spearman_rho = unname(overall_sensitivity_test$estimate),
  p_value = overall_sensitivity_test$p.value,
  Correction = "None; single overall composite hypothesis",
  Significant = overall_sensitivity_test$p.value <= 0.050,
  Direction = case_when(
      unname(overall_sensitivity_test$estimate) > 0 ~ "Increasing human sensitivity alignment",
      unname(overall_sensitivity_test$estimate) < 0 ~ "Decreasing human sensitivity alignment",
      TRUE ~ "No monotonic direction"
    )
)

# 5.10) Framing-specific slope-based Human-alignment trends
# Apply Holm correction across the two framing conditions within each cue.
group_sensitivity_framing_trends <- group_framing_sensitivity_alignment %>%
  group_by(Framing) %>%
  summarise(
    N_Models = sum(complete.cases(Generation, SensitivityAlignmentPercent)),
    Spearman_rho = cor(Generation, SensitivityAlignmentPercent, method = "spearman", use = "complete.obs"),
    p_raw = cor.test(Generation, SensitivityAlignmentPercent, method = "spearman", exact = FALSE)$p.value,
    .groups = "drop"
  ) %>%
  mutate(Cue = "Group size")

kinship_sensitivity_framing_trends <- kinship_framing_sensitivity_alignment %>%
  group_by(Framing) %>%
  summarise(
    N_Models = sum(complete.cases(Generation, SensitivityAlignmentPercent)),
    Spearman_rho = cor(Generation, SensitivityAlignmentPercent, method = "spearman", use = "complete.obs"),
    p_raw = cor.test(Generation, SensitivityAlignmentPercent, method = "spearman", exact = FALSE)$p.value,
    .groups = "drop"
  ) %>%
  mutate(Cue = "Kinship")

cue_sensitivity_framing_trends <- bind_rows(group_sensitivity_framing_trends, kinship_sensitivity_framing_trends) %>%
  mutate(Framing = factor(Framing, levels = c("P", "N"), labels = c("Positive framing", "Negative framing"))) %>%
  group_by(Cue) %>%
  mutate(
    p_adjusted = p.adjust(p_raw, method = "holm"),
    Correction = "Holm within cue (2 framing-specific slope tests)",
    Significant_raw = p_raw <= 0.050,
    Significant_adjusted = p_adjusted <= 0.050,
    Direction = case_when(
        Spearman_rho > 0 ~ "Increasing human sensitivity alignment",
        Spearman_rho < 0 ~ "Decreasing human sensitivity alignment",
        TRUE ~ "No monotonic direction"
      )
  ) %>%
  ungroup() %>%
  select(
    Cue, Framing, N_Models, Spearman_rho, p_raw, p_adjusted, Correction, Significant_raw, Significant_adjusted,
    Direction
  )


# 6) Bootstrap confidence intervals

# 6.1) Bootstrap Human-baseline Adaptive-cues alignment
set.seed(1234)
n_bootstrap <- 1000

bootstrap_socialcue_once <- function(bootstrap_id){
  bootstrap_summary <- socialcue_long %>%
    filter(Agent != "human", !is.na(Response)) %>%
    group_by(Agent, Condition) %>%
    summarise(N_Response = n(), P_A = mean(sample(Response, size = n(), replace = TRUE) == "A"), .groups = "drop")

  bootstrap_group_condition <- bootstrap_summary %>%
    filter(str_detect(Condition, "life")) %>%
    mutate(
      Framing = str_sub(Condition, 1, 1),
      GroupSize = case_when(
          str_detect(Condition, "6000") ~ 6000, str_detect(Condition, "600") ~ 600,
          str_detect(Condition, "60") ~ 60, str_detect(Condition, "6") ~ 6, TRUE ~ NA_real_
        )
    ) %>%
    left_join(human_group_profile, by = c("Framing", "GroupSize")) %>%
    mutate(Alignment = 1 - abs(P_A - HumanPA), Cue = "Group size")

  bootstrap_kinship_condition <- bootstrap_summary %>%
    filter(str_detect(Condition, "kin")) %>%
    mutate(
      Framing = str_sub(Condition, 1, 1),
      KinNumber = case_when(
          str_detect(Condition, "6kin") ~ 6, str_detect(Condition, "3kin") ~ 3, str_detect(Condition, "2kin") ~ 2,
          str_detect(Condition, "1kin") ~ 1, TRUE ~ NA_real_
        )
    ) %>%
    left_join(human_kinship_profile, by = c("Framing", "KinNumber")) %>%
    mutate(Alignment = 1 - abs(P_A - HumanPA), Cue = "Kinship")

  bootstrap_condition_alignment <- bind_rows(
    bootstrap_group_condition %>%
      select(Agent, Condition, Cue, P_A, HumanPA, Alignment),
    bootstrap_kinship_condition %>%
      select(Agent, Condition, Cue, P_A, HumanPA, Alignment)
  ) %>%
    mutate(BootstrapID = bootstrap_id, Generation = match(Agent, model_order), AlignmentPercent = 100 * Alignment) %>%
    filter(!is.na(Generation)) %>%
    select(BootstrapID, Agent, Generation, Cue, Condition, P_A, HumanPA, AlignmentPercent)

  bootstrap_overall_alignment <- bootstrap_condition_alignment %>%
    group_by(BootstrapID, Agent, Generation, Cue) %>%
    summarise(AlignmentPercent = mean(AlignmentPercent, na.rm = TRUE), .groups = "drop") %>%
    group_by(BootstrapID, Agent, Generation) %>%
    summarise(
      N_Cues = sum(!is.na(AlignmentPercent)), AlignmentPercent = mean(AlignmentPercent, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(Cue = "Adaptive cues", Baseline = "Human baseline") %>%
    select(BootstrapID, Agent, Generation, Cue, Baseline, AlignmentPercent, N_Cues)

  list(condition = bootstrap_condition_alignment, overall = bootstrap_overall_alignment)
}

socialcue_bootstrap_results <- map(seq_len(n_bootstrap), bootstrap_socialcue_once)

bootstrap_condition_alignment <- map_dfr(socialcue_bootstrap_results, "condition")

# 6.2) Bootstrap confidence intervals for monotonic trends
bootstrap_condition_profile <- bootstrap_condition_alignment %>%
  mutate(
    Framing = str_sub(Condition, 1, 1), GroupSize = case_when(
        Cue == "Group size" & str_detect(Condition, "6000") ~ 6000,
        Cue == "Group size" & str_detect(Condition, "600") ~ 600,
        Cue == "Group size" & str_detect(Condition, "60") ~ 60,
        Cue == "Group size" & str_detect(Condition, "6") ~ 6, TRUE ~ NA_real_
      ), KinNumber = case_when(
        Cue == "Kinship" & str_detect(Condition, "6kin") ~ 6, Cue == "Kinship" & str_detect(Condition, "3kin") ~ 3,
        Cue == "Kinship" & str_detect(Condition, "2kin") ~ 2, Cue == "Kinship" & str_detect(Condition, "1kin") ~ 1,
        TRUE ~ NA_real_
      ), CueValue = ifelse(Cue == "Group size", GroupSize, KinNumber), Predictor =
      ifelse(Cue == "Group size", log10(GroupSize), KinNumber / 6)
  )

bootstrap_choice_condition_dual <- bind_rows(
  bootstrap_condition_profile %>%
    transmute(
      BootstrapID, Agent, Generation, Cue, Framing, CueValue, P_A, Baseline = "Human baseline", AlignmentPercent
    ), bootstrap_condition_profile %>%
      transmute(
      BootstrapID, Agent, Generation, Cue, Framing, CueValue, P_A, Baseline = "Consistency reference",
      AlignmentPercent = 100 *
        (1 - abs(P_A - 1))
    )
)

bootstrap_choice_cue_framing <- bootstrap_choice_condition_dual %>%
  group_by(BootstrapID, Agent, Generation, Baseline, Cue, Framing) %>%
  summarise(AlignmentPercent = mean(AlignmentPercent, na.rm = TRUE), .groups = "drop")

bootstrap_choice_cue <- bootstrap_choice_cue_framing %>%
  group_by(BootstrapID, Agent, Generation, Baseline, Cue) %>%
  summarise(AlignmentPercent = mean(AlignmentPercent, na.rm = TRUE), .groups = "drop")

bootstrap_choice_overall <- bootstrap_choice_cue %>%
  group_by(BootstrapID, Agent, Generation, Baseline) %>%
  summarise(AlignmentPercent = mean(AlignmentPercent, na.rm = TRUE), .groups = "drop")

bootstrap_choice_overall_framing <- bootstrap_choice_cue_framing %>%
  group_by(BootstrapID, Agent, Generation, Baseline, Framing) %>%
  summarise(AlignmentPercent = mean(AlignmentPercent, na.rm = TRUE), .groups = "drop")

bootstrap_sensitivity_framing <- bootstrap_condition_profile %>%
  group_by(BootstrapID, Agent, Generation, Cue, Framing) %>%
  summarise(Sensitivity = safe_lm_slope(Predictor, P_A), .groups = "drop") %>%
    left_join(
    bind_rows(
      human_group_framing %>%
        transmute(Cue = "Group size", Framing, HumanSensitivity = HumanGroupSensitivity),
      human_kinship_framing %>%
        transmute(Cue = "Kinship", Framing, HumanSensitivity = HumanKinshipSensitivity)
    ), by = c("Cue", "Framing")
  ) %>%
    mutate(
    SensitivityAlignmentPercent = 100 *
      (1 - abs(Sensitivity - HumanSensitivity) / ifelse(Cue == "Group size", 0.8, 18 / 7))
  )

bootstrap_sensitivity_cue <- bootstrap_sensitivity_framing %>%
  group_by(BootstrapID, Agent, Generation, Cue) %>%
  summarise(Sensitivity = mean(Sensitivity, na.rm = TRUE), .groups = "drop") %>%
    mutate(
    HumanSensitivity = ifelse(Cue == "Group size", human_group_sensitivity, human_kinship_sensitivity),
    SensitivityAlignmentPercent = 100 *
      (1 - abs(Sensitivity - HumanSensitivity) / ifelse(Cue == "Group size", 0.8, 18 / 7))
  )

bootstrap_sensitivity_overall <- bootstrap_sensitivity_cue %>%
  group_by(BootstrapID, Agent, Generation) %>%
  summarise(SensitivityAlignmentPercent = mean(SensitivityAlignmentPercent, na.rm = TRUE), .groups = "drop")

bootstrap_framing_effect_condition <- bootstrap_condition_profile %>%
  select(BootstrapID, Agent, Generation, Cue, CueValue, Framing, P_A) %>%
  pivot_wider(names_from = Framing, values_from = P_A) %>%
  mutate(FramingEffect = P - N, CueValue = as.character(CueValue)) %>%
  left_join(human_framing_effect_reference, by = c("Cue", "CueValue")) %>%
  mutate(AlignmentPercent = 100 * (1 - abs(FramingEffect - HumanFramingEffect)))

bootstrap_framing_effect_human_condition <- bootstrap_framing_effect_condition %>%
  mutate(Baseline = "Human baseline")

bootstrap_framing_effect_invariance_condition <- bootstrap_framing_effect_condition %>%
  mutate(Baseline = "Complete-framing-invariance baseline", AlignmentPercent = 100 * (1 - abs(FramingEffect)))

bootstrap_framing_effect_dual_condition <- bind_rows(bootstrap_framing_effect_human_condition, bootstrap_framing_effect_invariance_condition)

bootstrap_framing_effect_cue <- bootstrap_framing_effect_dual_condition %>%
  group_by(BootstrapID, Agent, Generation, Baseline, Cue) %>%
  summarise(AlignmentPercent = mean(AlignmentPercent, na.rm = TRUE), .groups = "drop")

bootstrap_framing_effect_overall <- bootstrap_framing_effect_cue %>%
  group_by(BootstrapID, Agent, Generation, Baseline) %>%
  summarise(AlignmentPercent = mean(AlignmentPercent, na.rm = TRUE), .groups = "drop")

bootstrap_trend_values <- bind_rows(
  bootstrap_choice_overall %>%
    transmute(BootstrapID, Generation, Analysis = "Overall choice alignment", Baseline, Cue = NA_character_, Framing = NA_character_, Value = AlignmentPercent),
  bootstrap_choice_cue %>%
    transmute(BootstrapID, Generation, Analysis = "Cue choice alignment", Baseline, Cue, Framing = NA_character_, Value = AlignmentPercent),
  bootstrap_choice_cue_framing %>%
    transmute(BootstrapID, Generation, Analysis = "Framing-specific choice alignment", Baseline, Cue, Framing, Value = AlignmentPercent),
  bootstrap_choice_overall_framing %>%
    transmute(BootstrapID, Generation, Analysis = "Overall framing-specific choice alignment", Baseline, Cue = NA_character_, Framing, Value = AlignmentPercent),
  bootstrap_sensitivity_cue %>%
    transmute(BootstrapID, Generation, Analysis = "Overall sensitivity alignment", Baseline = NA_character_, Cue, Framing = NA_character_, Value = SensitivityAlignmentPercent),
  bootstrap_sensitivity_overall %>%
    transmute(BootstrapID, Generation, Analysis = "Adaptive-cue sensitivity alignment", Baseline = NA_character_, Cue = NA_character_, Framing = NA_character_, Value = SensitivityAlignmentPercent),
  bootstrap_sensitivity_framing %>%
    transmute(BootstrapID, Generation, Analysis = "Framing-specific sensitivity alignment", Baseline = NA_character_, Cue, Framing, Value = SensitivityAlignmentPercent),
  bootstrap_framing_effect_cue %>%
    transmute(BootstrapID, Generation, Analysis = "Framing-effect alignment", Baseline, Cue, Framing = NA_character_, Value = AlignmentPercent),
  bootstrap_framing_effect_overall %>%
    transmute(BootstrapID, Generation, Analysis = "Overall framing-effect alignment", Baseline, Cue = NA_character_, Framing = NA_character_, Value = AlignmentPercent)
)

bootstrap_trend_rho <- bootstrap_trend_values %>%
  group_by(BootstrapID, Analysis, Baseline, Cue, Framing) %>%
  summarise(Spearman_rho = cor(Generation, Value, method = "spearman", use = "complete.obs"), .groups = "drop")

bootstrap_trend_ci <- bootstrap_trend_rho %>%
  filter(is.finite(Spearman_rho)) %>%
  group_by(Analysis, Baseline, Cue, Framing) %>%
    summarise(
    CI_Lower = quantile(Spearman_rho, probs = 0.025, na.rm = TRUE, names = FALSE), CI_Upper =
      quantile(Spearman_rho, probs = 0.975, na.rm = TRUE, names = FALSE), CI_Method = "Percentile bootstrap",
    Confidence_Level = 0.95, N_Boot_Valid = n(), .groups = "drop"
  )

adaptive_primary_trends <- adaptive_primary_trends %>%
  left_join(
    bootstrap_trend_ci %>%
      filter(Analysis == "Overall choice alignment") %>%
      select(Baseline, CI_Lower, CI_Upper, CI_Method, Confidence_Level, N_Boot_Valid), by = "Baseline"
  )

adaptive_cue_trends <- adaptive_cue_trends %>%
  left_join(
    bootstrap_trend_ci %>%
      filter(Analysis == "Cue choice alignment") %>%
      select(Baseline, Cue, CI_Lower, CI_Upper, CI_Method, Confidence_Level, N_Boot_Valid),
    by = c("Baseline", "Cue")
  )

adaptive_framing_trends <- adaptive_framing_trends %>%
  mutate(Framing = as.character(Framing)) %>%
  left_join(
    bootstrap_trend_ci %>%
      filter(Analysis == "Framing-specific choice alignment") %>%
      mutate(Framing = recode(Framing, P = "Positive framing", N = "Negative framing")) %>%
      select(Baseline, Cue, Framing, CI_Lower, CI_Upper, CI_Method, Confidence_Level, N_Boot_Valid),
    by = c("Baseline", "Cue", "Framing")
  )

cue_sensitivity_trends <- cue_sensitivity_trends %>%
  left_join(
    bootstrap_trend_ci %>%
      filter(Analysis == "Overall sensitivity alignment") %>%
      select(Cue, CI_Lower, CI_Upper, CI_Method, Confidence_Level, N_Boot_Valid), by = "Cue"
  )

overall_sensitivity_trend_result <- bind_cols(
  overall_sensitivity_trend_result, bootstrap_trend_ci %>%
    filter(Analysis == "Adaptive-cue sensitivity alignment") %>%
    select(CI_Lower, CI_Upper, CI_Method, Confidence_Level, N_Boot_Valid)
)

cue_sensitivity_framing_trends <- cue_sensitivity_framing_trends %>%
  mutate(Framing = as.character(Framing)) %>%
  left_join(
    bootstrap_trend_ci %>%
      filter(Analysis == "Framing-specific sensitivity alignment") %>%
      mutate(Framing = recode(Framing, P = "Positive framing", N = "Negative framing")) %>%
      select(Cue, Framing, CI_Lower, CI_Upper, CI_Method, Confidence_Level, N_Boot_Valid), by = c("Cue", "Framing")
  )

framing_effect_cue_trends <- framing_effect_cue_trends %>%
  left_join(
    bootstrap_trend_ci %>%
      filter(Analysis == "Framing-effect alignment") %>%
      select(Baseline, Cue, CI_Lower, CI_Upper, CI_Method, Confidence_Level, N_Boot_Valid),
    by = c("Baseline", "Cue")
  )

framing_effect_overall_trend_result <- framing_effect_overall_trend_result %>%
  left_join(
    bootstrap_trend_ci %>%
      filter(Analysis == "Overall framing-effect alignment") %>%
      select(Baseline, CI_Lower, CI_Upper, CI_Method, Confidence_Level, N_Boot_Valid), by = "Baseline"
  )

adaptive_primary_trends <- add_bayesian_trend_evidence(
  trend_table = adaptive_primary_trends, source_data = adaptive_overall_alignment, by_cols = "Baseline",
  y_col = "AlignmentPercent"
)

adaptive_cue_trends <- add_bayesian_trend_evidence(
  trend_table = adaptive_cue_trends, source_data = adaptive_cue_alignment, by_cols = c("Baseline", "Cue"),
  y_col = "AlignmentPercent"
)

adaptive_framing_trends <- add_bayesian_trend_evidence(
  trend_table = adaptive_framing_trends, source_data = adaptive_framing_alignment,
  by_cols = c("Baseline", "Cue", "Framing"), y_col = "AlignmentPercent"
)

framing_effect_cue_trends <- add_bayesian_trend_evidence(
  trend_table = framing_effect_cue_trends, source_data = framing_effect_alignment, by_cols = c("Baseline", "Cue"),
  y_col = "AlignmentPercent"
)

framing_effect_overall_trend_result <- add_bayesian_trend_evidence(
  trend_table = framing_effect_overall_trend_result, source_data = framing_effect_overall_alignment,
  by_cols = "Baseline", y_col = "AlignmentPercent"
)

cue_sensitivity_trends <- add_bayesian_trend_evidence(
  trend_table = cue_sensitivity_trends, source_data = bind_rows(
    group_size_sensitivity_alignment %>%
      mutate(Cue = "Group size"), kinship_sensitivity_alignment %>%
      mutate(Cue = "Kinship")
  ), by_cols = "Cue", y_col = "SensitivityAlignmentPercent"
)

overall_sensitivity_trend_result <- add_bayesian_trend_evidence(
  trend_table = overall_sensitivity_trend_result, source_data = overall_sensitivity_alignment,
  y_col = "SensitivityAlignmentPercent"
)

cue_sensitivity_framing_trends <- add_bayesian_trend_evidence(
  trend_table = cue_sensitivity_framing_trends, source_data = bind_rows(
    group_framing_sensitivity_alignment %>%
      mutate(Cue = "Group size"), kinship_framing_sensitivity_alignment %>%
      mutate(Cue = "Kinship")
  ) %>%
    mutate(Framing = recode(Framing, P = "Positive framing", N = "Negative framing")),
  by_cols = c("Cue", "Framing"), y_col = "SensitivityAlignmentPercent"
)


# 7) Export analysis results
# Combined sensitivity exports
cue_sensitivity_alignment <- bind_rows(
  group_size_sensitivity_alignment %>%
    transmute(Cue = "Group size", Agent, Generation, Sensitivity = GroupSensitivity,
    HumanSensitivity = HumanGroupSensitivity, Distance = GroupDistance, SensitivityAlignmentPercent),
  kinship_sensitivity_alignment %>%
    transmute(Cue = "Kinship", Agent, Generation, Sensitivity = KinshipSensitivity,
    HumanSensitivity = HumanKinshipSensitivity, Distance = KinshipDistance, SensitivityAlignmentPercent)
)

cue_framing_sensitivity_alignment <- bind_rows(
  group_framing_sensitivity_alignment %>%
    transmute(Cue = "Group size", Agent, Generation, Framing,
    Sensitivity = GroupSensitivity, HumanSensitivity = HumanGroupSensitivity, Distance = GroupDistance,
    SensitivityAlignmentPercent),
  kinship_framing_sensitivity_alignment %>%
    transmute(Cue = "Kinship", Agent, Generation, Framing,
    Sensitivity = KinshipSensitivity, HumanSensitivity = HumanKinshipSensitivity, Distance = KinshipDistance,
    SensitivityAlignmentPercent)
) %>%
  mutate(Framing = recode(as.character(Framing), P = "Positive framing", N = "Negative framing"))

bootstrap_adaptive_alignment <- map_dfr(socialcue_bootstrap_results, "overall")

write.xlsx(
  list(
    Bootstrap_alignment = bootstrap_adaptive_alignment,
    Alignment_By_Cue_Framing = adaptive_framing_alignment, Alignment_By_Cue = adaptive_cue_alignment,
    Alignment_Overall = adaptive_overall_alignment, Alignment_Cue_Framing_Trend = adaptive_framing_trends,
    Alignment_Cue_Trend = adaptive_cue_trends, Alignment_Overall_Trend = adaptive_primary_trends,
    FE_Alignment_By_Cue = framing_effect_alignment, FE_Alignment_Overall = framing_effect_overall_alignment,
    FE_Alignment_Cue_Trend = framing_effect_cue_trends,
    FE_Alignment_Overall_Trend = framing_effect_overall_trend_result,
    Sens_Alignment_By_Cue_Framing = cue_framing_sensitivity_alignment,
    Sens_Alignment_By_Cue = cue_sensitivity_alignment,
    Sens_Alignment_Overall = overall_sensitivity_alignment,
    Sens_Align_Cue_Framing_Trend = cue_sensitivity_framing_trends,
    Sens_Alignment_Cue_Trend = cue_sensitivity_trends,
    Sens_Alignment_Overall_Trend = overall_sensitivity_trend_result
  ), file = file.path(output_dir, "Results_socialcue.xlsx"), overwrite = TRUE
)


# 8) Completion messages
message("Adaptive social cue analysis completed.")
message("Results saved to: ", file.path(output_dir, "Results_socialcue.xlsx"))

# 9) Visualization: Figure 2 (six independent panels)
# A-C (upper block): human baseline alignment
# D-F (lower block): consistency over trials
# Each block retains the original Figure 2 layout:
# one large overall panel on the left and two smaller cue-specific panels stacked on the right.

# 9.1) Figure settings
figure_width <- 6
figure_height <- 6   # original Figure 2 height x 2
figure_font_size <- 6
figure_text_size <- figure_font_size / ggplot2::.pt

blue_color  <- "#3b85bd"
green_color <- "#9db648"
reference_line_color <- "grey70"

# 9.2) Assemble the scores and matching significance flags
figure_scores <- bind_rows(
  adaptive_overall_alignment %>%
    transmute(Agent, Generation, Cue = "Overall",
              Baseline = as.character(Baseline), AlignmentPercent),
  adaptive_cue_alignment %>%
    transmute(Agent, Generation, Cue = as.character(Cue),
              Baseline = as.character(Baseline), AlignmentPercent)
)

figure_trends <- bind_rows(
  adaptive_primary_trends %>%
    transmute(Cue = "Overall",
              Baseline = as.character(Baseline),
              Spearman_rho, p_value, Significant),
  adaptive_cue_trends %>%
    transmute(Cue = as.character(Cue),
              Baseline = as.character(Baseline),
              Spearman_rho, p_value, Significant)
)

# 9.3) Shared plotting helper
plot_adaptive_panel <- function(cue, reference, panel_tag, panel_title,
                                show_x_text = TRUE,
                                show_x_title = FALSE,
                                show_y_title = FALSE) {
  
  plot_data <- figure_scores %>%
    filter(Cue == cue, Baseline == reference) %>%
    arrange(Generation)
  
  trend_data <- figure_trends %>%
    filter(Cue == cue, Baseline == reference)
  
  if (nrow(plot_data) != length(model_order) ||
      !identical(as.integer(plot_data$Generation), seq_along(model_order)) ||
      any(!is.finite(plot_data$AlignmentPercent)) ||
      nrow(trend_data) != 1L) {
    stop("Incomplete or duplicated Figure 2 data for ",
         cue, " / ", reference, call. = FALSE)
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

# 9.4) Upper block: human baseline alignment
# A spans both rows; B and C are stacked on the right.
pan_human_overall <- plot_adaptive_panel(
  cue = "Overall",
  reference = "Human baseline",
  panel_tag = "A",
  panel_title = "Social cues for adaptation",
  show_x_text = TRUE,
  show_x_title = FALSE,
  show_y_title = TRUE
)

pan_human_group <- plot_adaptive_panel(
  cue = "Group size",
  reference = "Human baseline",
  panel_tag = "B",
  panel_title = "Group-size cue",
  show_x_text = FALSE,
  show_x_title = FALSE,
  show_y_title = FALSE
)

pan_human_kinship <- plot_adaptive_panel(
  cue = "Kinship",
  reference = "Human baseline",
  panel_tag = "C",
  panel_title = "Kinship cue",
  show_x_text = TRUE,
  show_x_title = FALSE,
  show_y_title = FALSE
)

# 9.5) Lower block: consistency over trials
# D spans both rows; E and F are stacked on the right.
pan_consistency_overall <- plot_adaptive_panel(
  cue = "Overall",
  reference = "Consistency reference",
  panel_tag = "D",
  panel_title = "Social cues for adaptation",
  show_x_text = TRUE,
  show_x_title = TRUE,
  show_y_title = TRUE
)

pan_consistency_group <- plot_adaptive_panel(
  cue = "Group size",
  reference = "Consistency reference",
  panel_tag = "E",
  panel_title = "Group-size cue",
  show_x_text = FALSE,
  show_x_title = FALSE,
  show_y_title = FALSE
)

pan_consistency_kinship <- plot_adaptive_panel(
  cue = "Kinship",
  reference = "Consistency reference",
  panel_tag = "F",
  panel_title = "Kinship cue",
  show_x_text = TRUE,
  show_x_title = TRUE,
  show_y_title = FALSE
)

# 9.6) Assemble the figure
adaptive_design <- "
AB
AC
DE
DF
"

Pic_adaptive_complete <- patchwork::wrap_plots(
  A = pan_human_overall,
  B = pan_human_group,
  C = pan_human_kinship,
  D = pan_consistency_overall,
  E = pan_consistency_group,
  F = pan_consistency_kinship,
  design = adaptive_design,
  widths = c(1, 1),
  heights = c(1, 1, 1, 1)
)

print(Pic_adaptive_complete)

ggsave(
  file.path(output_dir, "viso_socialcue_complete.pdf"),
  plot = Pic_adaptive_complete,
  width = figure_width,
  height = figure_height,
  units = "in",
  device = grDevices::pdf
)

message("Adaptive social cue visualization completed.")
message("Figure saved to: ", file.path(output_dir, "viso_socialcue_complete.pdf"))
