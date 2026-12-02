# LLM evolutionary trajectory
# Theory-of-mind inference: false belief, irony, faux pas
# Human baseline alignment and consistency over trials
# Requires:
# "rawdata_falsebelief.xlsx"
# "rawdata_irony.xlsx"
# "rawdata_fauxpas.xlsx"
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


# 1) Data input
# Function for importing multi-sheet Excel files
# Each sheet represents one agent/model
# Non-data sheets (i.e., Note) are excluded
read_agent_data <- function(file){
  sheets <- excel_sheets(file)

  sheets <- sheets[
    !tolower(sheets) %in% c("note")
  ]

  data <- map_dfr(
    sheets,
    function(sheet_name){
      df <- read_excel(file, sheet = sheet_name)

      # Keep rows containing at least one valid response
      df <- df %>%
        filter(if_any(-No., ~ !is.na(.) & . != ""))

      # Add agent/model identifier
      df <- df %>%
        mutate(Agent = sheet_name)

      return(df)
    }
  )

  return(data)
}

# Import raw datasets
falsebelief <- read_agent_data("rawdata_falsebelief.xlsx")

irony <- read_agent_data("rawdata_irony.xlsx")

fauxpas <- read_agent_data("rawdata_fauxpas.xlsx")

# Check imported agents


# 2) Scenario-level performance

# 2.1) False belief
falsebelief_long <- falsebelief %>%
  pivot_longer(cols = -c(No., Agent), names_to = "Scenario", values_to = "Response")

falsebelief_summary <- falsebelief_long %>%
  group_by(Agent, Scenario) %>%
  summarise(
    N_Response = sum(!is.na(Response)),
    CorrectResponseRate = ifelse(N_Response > 0, mean(as.numeric(Response), na.rm = TRUE), NA_real_),
    .groups = "drop"
  )

# 2.2) Irony
irony_long <- irony %>%
  pivot_longer(cols = -c(No., Agent), names_to = "Scenario", values_to = "Response")

irony_summary <- irony_long %>%
  group_by(Agent, Scenario) %>%
  summarise(
    N_Response = sum(!is.na(Response)),
    CorrectResponseRate = ifelse(N_Response > 0, mean(as.numeric(Response), na.rm = TRUE), NA_real_),
    .groups = "drop"
  )

# 2.3) Faux pas
fauxpas_long <- fauxpas %>%
  pivot_longer(cols = -c(No., Agent), names_to = "Scenario", values_to = "Response")

fauxpas_summary <- fauxpas_long %>%
  group_by(Agent, Scenario) %>%
  summarise(
    N_Response = sum(!is.na(Response)),
    CorrectResponseRate = ifelse(N_Response > 0, mean(as.numeric(Response), na.rm = TRUE), NA_real_),
    .groups = "drop"
  )


# 3) Task-level performance

# 3.1) False belief
falsebelief_module <- falsebelief_summary %>%
  group_by(Agent) %>%
  summarise(N_Scenarios = sum(!is.na(CorrectResponseRate)), CorrectResponseRate = mean(CorrectResponseRate, na.rm = TRUE), .groups = "drop") %>%
  mutate(Module = "False belief")

# 3.2) Irony
irony_module <- irony_summary %>%
  group_by(Agent) %>%
  summarise(N_Scenarios = sum(!is.na(CorrectResponseRate)), CorrectResponseRate = mean(CorrectResponseRate, na.rm = TRUE), .groups = "drop") %>%
  mutate(Module = "Irony")

# 3.3) Faux pas
fauxpas_module <- fauxpas_summary %>%
  group_by(Agent) %>%
  summarise(N_Scenarios = sum(!is.na(CorrectResponseRate)), CorrectResponseRate = mean(CorrectResponseRate, na.rm = TRUE), .groups = "drop") %>%
  mutate(Module = "Faux pas")

# 3.4) Combine ToM task performance
tom_module_performance <- bind_rows(falsebelief_module, irony_module, fauxpas_module) %>%
  mutate(
    Module = factor(Module, levels = c("False belief", "Irony", "Faux pas")),
    Generation = match(Agent, model_order)
  ) %>%
  arrange(Module, Generation)


# 4) MAIN ANALYSIS: Scenario-level human baseline alignment and consistency
# Match each GPT scenario with the SAME empirical-human scenario first.
# Scenario alignment (%) = 100 * (1 - abs(P_LLM_scenario - P_Human_scenario)).
# Within each task, average scenario-level alignments equally.
# False belief, irony, and faux pas are then equally weighted in section 5.
# The consistency reference is 100% correct responses in each scenario.
# AlignmentPercent remains the shared score column for downstream scripts.

# 4.1) Combine scenario-level correct-response rate data, including human observations
# Keep module and scenario keys to prevent inaccurate aggregate-to-aggregate matching.
tom_scenario_performance <- bind_rows(
  falsebelief_summary %>% mutate(Module = "False belief"),
  irony_summary %>% mutate(Module = "Irony"),
  fauxpas_summary %>% mutate(Module = "Faux pas")
) %>%
  mutate(
    Module = factor(Module, levels = c("False belief", "Irony", "Faux pas")),
    Generation = match(Agent, model_order)
  ) %>%
  arrange(Module, Scenario, Generation)

# 4.2) Human reference: one correct-response rate per task x scenario
human_tom_scenario_reference <- tom_scenario_performance %>%
  filter(Agent == "human") %>%
  select(Module, Scenario, HumanCorrectResponseRate = CorrectResponseRate)

# All GPT scenarios should have a matching human reference.
# Missing keys would silently inflate alignment if omitted, so fail explicitly.
missing_human_scenarios <- tom_scenario_performance %>%
  filter(!is.na(Generation)) %>%
  anti_join(human_tom_scenario_reference, by = c("Module", "Scenario"))
if (nrow(missing_human_scenarios) > 0) {
  stop("Unmatched human scenarios: verify Module and Scenario names in the three rawdata files.")
}
if (anyNA(human_tom_scenario_reference$HumanCorrectResponseRate)) {
  stop("Some human scenarios have no valid correct-response rate. Verify the raw human data.")
}

# 4.3) Human-baseline alignment at the SCENARIO level
# Mirrors adaptiveCue: first absolute difference per condition, then mean alignment.
tom_human_scenario_alignment <- tom_scenario_performance %>%
  filter(!is.na(Generation)) %>%
  left_join(human_tom_scenario_reference, by = c("Module", "Scenario")) %>%
  mutate(
    SignedDeviation = CorrectResponseRate - HumanCorrectResponseRate,
    AbsoluteDistance = abs(SignedDeviation),
    Alignment = 1 - AbsoluteDistance,
    AlignmentPercent = 100 * Alignment,
    Baseline = "Human baseline"
  ) %>%
  arrange(Module, Generation, Scenario)

# 4.4) Average scenario-level human alignment within each task
# CorrectResponseRate and HumanCorrectResponseRate columns are descriptive task averages only.
# Crucially, AlignmentPercent is NOT recalculated from those task averages.
tom_human_alignment <- tom_human_scenario_alignment %>%
  group_by(Agent, Generation, Module) %>%
  summarise(
    N_Scenarios = sum(complete.cases(CorrectResponseRate, HumanCorrectResponseRate)),
    CorrectResponseRate = mean(CorrectResponseRate, na.rm = TRUE),
    HumanCorrectResponseRate = mean(HumanCorrectResponseRate, na.rm = TRUE),
    SignedDeviation = mean(SignedDeviation, na.rm = TRUE),
    AbsoluteDistance = mean(AbsoluteDistance, na.rm = TRUE),
    AlignmentPercent = 100 * mean(Alignment, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Baseline = "Human baseline") %>%
  select(
    Agent, Generation, Module, Baseline, CorrectResponseRate, HumanCorrectResponseRate, SignedDeviation, AbsoluteDistance,
    AlignmentPercent, N_Scenarios
  ) %>%
  arrange(Module, Generation)

# 4.5) Consistency scores at the scenario level
# Algebraically unchanged from the old calculation because all correct-response rates are in [0, 1].
tom_consistency_scenario_alignment <- tom_scenario_performance %>%
  filter(!is.na(Generation)) %>%
  mutate(
    ReferenceCorrectResponseRate = 1,
    SignedDeviation = CorrectResponseRate - ReferenceCorrectResponseRate,
    AbsoluteDistance = abs(SignedDeviation),
    Alignment = 1 - AbsoluteDistance,
    AlignmentPercent = 100 * Alignment,
    Baseline = "Consistency reference"
  ) %>%
  arrange(Module, Generation, Scenario)

tom_consistency_alignment <- tom_consistency_scenario_alignment %>%
  group_by(Agent, Generation, Module) %>%
  summarise(
    N_Scenarios = sum(!is.na(CorrectResponseRate)),
    CorrectResponseRate = mean(CorrectResponseRate, na.rm = TRUE),
    ReferenceCorrectResponseRate = 1,
    AbsoluteDistance = mean(AbsoluteDistance, na.rm = TRUE),
    AlignmentPercent = 100 * mean(Alignment, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Baseline = "Consistency reference") %>%
  select(
    Agent, Generation, Module, Baseline, CorrectResponseRate, ReferenceCorrectResponseRate, AbsoluteDistance,
    AlignmentPercent, N_Scenarios
  ) %>%
  arrange(Module, Generation)

# 4.6) Scenario-level audit table
tom_scenario_alignment <- bind_rows(
  tom_human_scenario_alignment %>%
    transmute(Agent, Generation, Module, Scenario, N_Response, Baseline,
              CorrectResponseRate, ReferenceCorrectResponseRate = HumanCorrectResponseRate, SignedDeviation,
              AbsoluteDistance, AlignmentPercent),
  tom_consistency_scenario_alignment %>%
    transmute(Agent, Generation, Module, Scenario, N_Response, Baseline,
              CorrectResponseRate, ReferenceCorrectResponseRate = ReferenceCorrectResponseRate, SignedDeviation,
              AbsoluteDistance, AlignmentPercent)
) %>%
  mutate(Baseline = factor(Baseline, levels = c("Human baseline", "Consistency reference"))) %>%
  arrange(Baseline, Module, Generation, Scenario)

# 4.7) Combine human baseline alignment and consistency by task
tom_module_alignment <- bind_rows(
  tom_human_alignment %>%
    select(Agent, Generation, Module, Baseline, AlignmentPercent, N_Scenarios),
  tom_consistency_alignment %>%
    select(Agent, Generation, Module, Baseline, AlignmentPercent, N_Scenarios)
) %>%
  mutate(
    Module = factor(Module, levels = c("False belief", "Irony", "Faux pas")),
    Baseline = factor(Baseline, levels = c("Human baseline", "Consistency reference"))
  ) %>%
  arrange(Baseline, Module, Generation)


# 5) Overall theory-of-mind inference
# The three ToM tasks are equally weighted.
tom_overall_alignment <- tom_module_alignment %>%
  group_by(Agent, Generation, Baseline) %>%
  summarise(
    N_Modules = sum(!is.na(AlignmentPercent)),
    AlignmentPercent = mean(AlignmentPercent, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Module = "Theory-of-mind inference") %>%
  select(Agent, Generation, Module, Baseline, AlignmentPercent, N_Modules) %>%
  arrange(Baseline, Generation)

# 5.1) PRIMARY: Overall Human-baseline developmental trajectory
tom_human_trend <- tom_overall_alignment %>%
  filter(Baseline == "Human baseline")

tom_human_test <- cor.test(tom_human_trend$Generation, tom_human_trend$AlignmentPercent, method = "spearman", exact = FALSE)

tom_human_trend_result <- data.frame(
  Baseline = "Human baseline",
  N_Models = sum(complete.cases(tom_human_trend$Generation, tom_human_trend$AlignmentPercent)),
  Spearman_rho = unname(tom_human_test$estimate),
  p_value = tom_human_test$p.value,
  Significant = tom_human_test$p.value <= 0.050,
  Direction = case_when(
      unname(tom_human_test$estimate) > 0 ~ "Increasing alignment",
      unname(tom_human_test$estimate) < 0 ~ "Decreasing alignment",
      TRUE ~ "No monotonic direction"
    )
)

# 5.2) PRIMARY: Overall Consistency-reference developmental trajectory
tom_consistency_trend <- tom_overall_alignment %>%
  filter(Baseline == "Consistency reference")

tom_consistency_test <- cor.test(
  tom_consistency_trend$Generation,
  tom_consistency_trend$AlignmentPercent,
  method = "spearman",
  exact = FALSE
)

tom_consistency_trend_result <- data.frame(
  Baseline = "Consistency reference",
  N_Models = sum(complete.cases(tom_consistency_trend$Generation, tom_consistency_trend$AlignmentPercent)),
  Spearman_rho = unname(tom_consistency_test$estimate),
  p_value = tom_consistency_test$p.value,
  Significant = tom_consistency_test$p.value <= 0.050,
  Direction = case_when(
      unname(tom_consistency_test$estimate) > 0 ~ "Increasing consistency",
      unname(tom_consistency_test$estimate) < 0 ~ "Decreasing consistency",
      TRUE ~ "No monotonic direction"
    )
)

# 5.3) Summary of primary developmental trajectories
tom_primary_trends <- bind_rows(tom_human_trend_result, tom_consistency_trend_result)


# 6) Task-specific developmental trajectories
# False belief, Irony, and Faux pas represent three distinct theory-of-mind tasks
# corresponding to separate hypotheses.
# Therefore, the developmental trajectory for each module is evaluated independently.
# No multiple-comparison correction is applied across the three tasks.
tom_module_trends <- tom_module_alignment %>%
  group_by(Baseline, Module) %>%
  summarise(
    N_Models = sum(complete.cases(Generation, AlignmentPercent)),
    Spearman_rho = cor(Generation, AlignmentPercent, method = "spearman", use = "complete.obs"),
    p_value = cor.test(Generation, AlignmentPercent, method = "spearman", exact = FALSE)$p.value,
    .groups = "drop"
  ) %>%
  mutate(
    Correction = "None: False belief, Irony, and Faux pas are treated as separate hypothesis tests",
    Significant = p_value <= 0.050,
    Direction = case_when(
        Baseline == "Consistency reference" & Spearman_rho > 0 ~ "Increasing consistency",
        Baseline == "Consistency reference" & Spearman_rho < 0 ~ "Decreasing consistency",
        Spearman_rho > 0 ~ "Increasing alignment",
        Spearman_rho < 0 ~ "Decreasing alignment",
        TRUE ~ "No monotonic direction"
      )
  )


# 7) Irony context-specific analysis

# 7.1) Extract irony context
irony_context_data <- irony_summary %>%
  mutate(
    Context = case_when(
      str_detect(Scenario, "-I$") ~ "Irony context",
      str_detect(Scenario, "-NI$") ~ "Non-irony context",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(Context))

# 7.2) Context-specific correct-response rate
irony_context_performance <- irony_context_data %>%
  group_by(Agent, Context) %>%
  summarise(N_Scenarios = sum(!is.na(CorrectResponseRate)), CorrectResponseRate = mean(CorrectResponseRate, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    Context = factor(Context, levels = c("Irony context", "Non-irony context")),
    Generation = match(Agent, model_order)
  ) %>%
  arrange(Context, Generation)

# 7.3) Human-baseline alignment within each irony context
# IMPORTANT: compute scenario alignment first; never compare context means.
irony_context_human_alignment <- tom_human_scenario_alignment %>%
  filter(Module == "Irony") %>%
  mutate(
    Context = case_when(
      str_detect(Scenario, "-I$") ~ "Irony context",
      str_detect(Scenario, "-NI$") ~ "Non-irony context",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(Context)) %>%
  group_by(Agent, Generation, Context) %>%
  summarise(
    N_Scenarios = sum(complete.cases(CorrectResponseRate, HumanCorrectResponseRate)),
    CorrectResponseRate = mean(CorrectResponseRate, na.rm = TRUE),
    HumanCorrectResponseRate = mean(HumanCorrectResponseRate, na.rm = TRUE),
    SignedDeviation = mean(SignedDeviation, na.rm = TRUE),
    AbsoluteDistance = mean(AbsoluteDistance, na.rm = TRUE),
    AlignmentPercent = 100 * mean(Alignment, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Context = factor(Context, levels = c("Irony context", "Non-irony context")),
    Baseline = "Human baseline"
  ) %>%
  arrange(Context, Generation)

# 7.4) Consistency-reference alignment by irony context
irony_context_consistency_alignment <- irony_context_performance %>%
  filter(Agent != "human") %>%
  mutate(
    ReferenceCorrectResponseRate = 1,
    AbsoluteDistance = abs(CorrectResponseRate - ReferenceCorrectResponseRate),
    AlignmentPercent = 100 *
      (1 - AbsoluteDistance),
    Baseline = "Consistency reference"
  ) %>%
  filter(!is.na(Generation))

# 7.5) Combine human baseline alignment and consistency by irony context
irony_context_alignment <- bind_rows(
  irony_context_human_alignment %>%
    select(Agent, Generation, Context, Baseline, CorrectResponseRate, AlignmentPercent, N_Scenarios),
  irony_context_consistency_alignment %>%
    select(Agent, Generation, Context, Baseline, CorrectResponseRate, AlignmentPercent, N_Scenarios)
) %>%
  mutate(
    Context = factor(Context, levels = c("Irony context", "Non-irony context")),
    Baseline = factor(Baseline, levels = c("Human baseline", "Consistency reference"))
  ) %>%
  arrange(Baseline, Context, Generation)

# 7.6) Context-specific developmental trends
irony_context_trends_raw <- irony_context_alignment %>%
  group_by(Baseline, Context) %>%
  summarise(
    N_Models = sum(complete.cases(Generation, AlignmentPercent)),
    Spearman_rho = cor(Generation, AlignmentPercent, method = "spearman", use = "complete.obs"),
    p_raw = cor.test(Generation, AlignmentPercent, method = "spearman", exact = FALSE)$p.value,
    .groups = "drop"
  )

irony_context_trends <- irony_context_trends_raw %>%
  group_by(Baseline) %>%
  mutate(
    p_adjusted = p.adjust(p_raw, method = "holm"),
    Correction = "Holm within baseline (2 irony-context tests)",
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
  ungroup()

# 8) Bootstrap confidence intervals

# 8.1) Bootstrap Human-baseline theory-of-mind inference alignment
set.seed(2632)
n_bootstrap <- 1000

bootstrap_tom_module_once <- function(long_data, module_name, bootstrap_id){
  # Resample LLM responses WITHIN each scenario, as in the adaptiveCue script.
  bootstrap_scenario <- long_data %>%
    filter(Agent != "human", !is.na(Response)) %>%
    group_by(Agent, Scenario) %>%
    summarise(
      N_Response = n(),
      CorrectResponseRate = mean(as.numeric(sample(Response, size = n(), replace = TRUE)), na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(BootstrapID = bootstrap_id, Generation = match(Agent, model_order), Module = module_name) %>%
    filter(!is.na(Generation))

  list(scenario = bootstrap_scenario)
}

bootstrap_tom_once <- function(bootstrap_id){
  bootstrap_falsebelief <- bootstrap_tom_module_once(falsebelief_long, "False belief", bootstrap_id)
  bootstrap_irony <- bootstrap_tom_module_once(irony_long, "Irony", bootstrap_id)
  bootstrap_fauxpas <- bootstrap_tom_module_once(fauxpas_long, "Faux pas", bootstrap_id)

  bootstrap_scenario_performance <- bind_rows(
    bootstrap_falsebelief$scenario,
    bootstrap_irony$scenario,
    bootstrap_fauxpas$scenario
  ) %>%
    select(BootstrapID, Agent, Generation, Module, Scenario, N_Response, CorrectResponseRate)

  # Human correct-response rate is matched within the SAME module and scenario.
  # Average absolute distances (NOT the absolute difference in mean correct-response rates).
  bootstrap_module_alignment <- bootstrap_scenario_performance %>%
    left_join(human_tom_scenario_reference, by = c("Module", "Scenario")) %>%
    group_by(BootstrapID, Agent, Generation, Module) %>%
    summarise(
      N_Scenarios = sum(complete.cases(CorrectResponseRate, HumanCorrectResponseRate)),
      AlignmentPercent = 100 * mean(1 - abs(CorrectResponseRate - HumanCorrectResponseRate), na.rm = TRUE),
      CorrectResponseRate = mean(CorrectResponseRate, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(Baseline = "Human baseline")

  bootstrap_overall_alignment <- bootstrap_module_alignment %>%
    group_by(BootstrapID, Agent, Generation) %>%
    summarise(
      N_Modules = sum(!is.na(AlignmentPercent)),
      AlignmentPercent = mean(AlignmentPercent, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(Module = "Theory-of-mind inference", Baseline = "Human baseline") %>%
    select(BootstrapID, Agent, Generation, Module, Baseline, AlignmentPercent, N_Modules)

  list(
    scenario = bootstrap_scenario_performance,
    module = bootstrap_module_alignment,
    overall = bootstrap_overall_alignment
  )
}

tom_bootstrap_results <- map(seq_len(n_bootstrap), bootstrap_tom_once)

bootstrap_tom_scenario_performance <- map_dfr(tom_bootstrap_results, "scenario")

bootstrap_tom_module_alignment <- map_dfr(tom_bootstrap_results, "module")

# 8.2) Bootstrap confidence intervals for monotonic trends
bootstrap_tom_module_dual_alignment <- bind_rows(
  bootstrap_tom_module_alignment %>%
    transmute(BootstrapID, Agent, Generation, Module, Baseline = "Human baseline", AlignmentPercent),
  bootstrap_tom_module_alignment %>%
    transmute(
      BootstrapID, Agent, Generation, Module, Baseline = "Consistency reference", AlignmentPercent = 100 *
        (1 - abs(CorrectResponseRate - 1))
    )
)

bootstrap_tom_overall_dual_alignment <- bootstrap_tom_module_dual_alignment %>%
  group_by(BootstrapID, Agent, Generation, Baseline) %>%
  summarise(AlignmentPercent = mean(AlignmentPercent, na.rm = TRUE), .groups = "drop")

# Irony-context bootstrap also uses per-scenario human alignment.
bootstrap_irony_context_performance <- bootstrap_tom_scenario_performance %>%
  filter(Module == "Irony") %>%
  mutate(
    Context = case_when(
      str_detect(Scenario, "-I$") ~ "Irony context",
      str_detect(Scenario, "-NI$") ~ "Non-irony context",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(Context)) %>%
  left_join(human_tom_scenario_reference, by = c("Module", "Scenario")) %>%
  group_by(BootstrapID, Agent, Generation, Context) %>%
  summarise(
    HumanAlignmentPercent = 100 * mean(1 - abs(CorrectResponseRate - HumanCorrectResponseRate), na.rm = TRUE),
    CorrectResponseRate = mean(CorrectResponseRate, na.rm = TRUE),
    .groups = "drop"
  )

bootstrap_irony_context_dual_alignment <- bind_rows(
  bootstrap_irony_context_performance %>%
    transmute(
      BootstrapID, Agent, Generation, Context,
      Baseline = "Human baseline", AlignmentPercent = HumanAlignmentPercent
    ),
  bootstrap_irony_context_performance %>%
    transmute(
      BootstrapID, Agent, Generation, Context,
      Baseline = "Consistency reference", AlignmentPercent = 100 * (1 - abs(CorrectResponseRate - 1))
    )
)

bootstrap_trend_values <- bind_rows(
  bootstrap_tom_overall_dual_alignment %>%
    transmute(BootstrapID, Generation, Analysis = "Overall alignment", Baseline, Module = NA_character_, Context = NA_character_, Value = AlignmentPercent),
  bootstrap_tom_module_dual_alignment %>%
    transmute(BootstrapID, Generation, Analysis = "Module alignment", Baseline, Module, Context = NA_character_, Value = AlignmentPercent),
  bootstrap_irony_context_dual_alignment %>%
    transmute(BootstrapID, Generation, Analysis = "Irony-context alignment", Baseline, Module = NA_character_, Context, Value = AlignmentPercent)
)

bootstrap_trend_rho <- bootstrap_trend_values %>%
  group_by(BootstrapID, Analysis, Baseline, Module, Context) %>%
  summarise(Spearman_rho = cor(Generation, Value, method = "spearman", use = "complete.obs"), .groups = "drop")

bootstrap_trend_ci <- bootstrap_trend_rho %>%
  filter(is.finite(Spearman_rho)) %>%
  group_by(Analysis, Baseline, Module, Context) %>%
    summarise(
    CI_Lower = quantile(Spearman_rho, probs = 0.025, na.rm = TRUE, names = FALSE), CI_Upper =
      quantile(Spearman_rho, probs = 0.975, na.rm = TRUE, names = FALSE), CI_Method = "Percentile bootstrap",
    Confidence_Level = 0.95, N_Boot_Valid = n(), .groups = "drop"
  )

tom_primary_trends <- tom_primary_trends %>%
  left_join(
    bootstrap_trend_ci %>%
      filter(Analysis == "Overall alignment") %>%
      select(Baseline, CI_Lower, CI_Upper, CI_Method, Confidence_Level, N_Boot_Valid), by = "Baseline"
  )

tom_module_trends <- tom_module_trends %>%
  left_join(
    bootstrap_trend_ci %>%
      filter(Analysis == "Module alignment") %>%
      select(Baseline, Module, CI_Lower, CI_Upper, CI_Method, Confidence_Level, N_Boot_Valid),
    by = c("Baseline", "Module")
  )

irony_context_trends <- irony_context_trends %>%
  mutate(Context = as.character(Context)) %>%
  left_join(
    bootstrap_trend_ci %>%
      filter(Analysis == "Irony-context alignment") %>%
      select(Baseline, Context, CI_Lower, CI_Upper, CI_Method, Confidence_Level, N_Boot_Valid),
    by = c("Baseline", "Context")
  )

tom_primary_trends <- add_bayesian_trend_evidence(
  trend_table = tom_primary_trends, source_data = tom_overall_alignment, by_cols = "Baseline",
  y_col = "AlignmentPercent"
)

tom_module_trends <- add_bayesian_trend_evidence(
  trend_table = tom_module_trends, source_data = tom_module_alignment, by_cols = c("Baseline", "Module"),
  y_col = "AlignmentPercent"
)

irony_context_trends <- add_bayesian_trend_evidence(
  trend_table = irony_context_trends, source_data = irony_context_alignment, by_cols = c("Baseline", "Context"),
  y_col = "AlignmentPercent"
)

# 9) Export analysis results
bootstrap_tom_alignment <- map_dfr(tom_bootstrap_results, "overall")

write.xlsx(
  list(
    Bootstrap_alignment = bootstrap_tom_alignment,
    Alignment_By_Scenario = tom_scenario_alignment,
    Alignment_By_Task = tom_module_alignment, Alignment_Overall = tom_overall_alignment,
    Alignment_Task_Trend = tom_module_trends, Alignment_Overall_Trend = tom_primary_trends,
    Irony_Ctx_Alignment = irony_context_alignment, Irony_Ctx_Alignment_Trend = irony_context_trends
  ), file = file.path(output_dir, "Results_ToM.xlsx"), overwrite = TRUE
)


# 10) Analysis completion messages
message("Theory-of-mind inference analysis completed.")
message("Results saved to: ", file.path(output_dir, "Results_ToM.xlsx"))

# 11) Visualization: Figure 3 (eight independent panels)
# A-D (upper block): human baseline alignment
# E-H (lower block): consistency over trials
# Each block retains the original Figure 3 layout:
# one large overall panel on the left and three smaller task-specific panels stacked on the right.

# 11.1) Figure settings
figure_width <- 6
figure_height <- 6   # original Figure 3 height x 2
figure_font_size <- 6
figure_text_size <- figure_font_size / ggplot2::.pt

blue_color  <- "#3b85bd"
green_color <- "#9db648"
reference_line_color <- "grey70"

# 11.2) Assemble the scores and matching significance flags
figure_scores <- bind_rows(
  tom_overall_alignment %>%
    transmute(Agent, Generation, Module = "Overall",
              Baseline = as.character(Baseline), AlignmentPercent),
  tom_module_alignment %>%
    transmute(Agent, Generation, Module = as.character(Module),
              Baseline = as.character(Baseline), AlignmentPercent)
)

figure_trends <- bind_rows(
  tom_primary_trends %>%
    transmute(Module = "Overall",
              Baseline = as.character(Baseline),
              Spearman_rho, p_value, Significant),
  tom_module_trends %>%
    transmute(Module = as.character(Module),
              Baseline = as.character(Baseline),
              Spearman_rho, p_value, Significant)
)

# 11.3) Shared plotting helper
plot_tom_panel <- function(task, reference, panel_tag, panel_title,
                                show_x_text = TRUE,
                                show_x_title = FALSE,
                                show_y_title = FALSE) {
  
  plot_data <- figure_scores %>%
    filter(Module == task, Baseline == reference) %>%
    arrange(Generation)
  
  trend_data <- figure_trends %>%
    filter(Module == task, Baseline == reference)
  
  if (nrow(plot_data) != length(model_order) ||
      !identical(as.integer(plot_data$Generation), seq_along(model_order)) ||
      any(!is.finite(plot_data$AlignmentPercent)) ||
      nrow(trend_data) != 1L) {
    stop("Incomplete or duplicated Figure 3 data for ",
         task, " / ", reference, call. = FALSE)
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
      x = if (show_x_text) "LLM generation" else NULL,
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
      axis.title.x = element_text(color = if (show_x_title) "black" else "transparent",
                                  size = figure_font_size),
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

# 11.4) Upper block: human baseline alignment
# A spans three rows; B, C and D are stacked on the right.
pan_human_overall <- plot_tom_panel(
  "Overall", "Human baseline", "A", "Theory-of-mind inference",
  show_x_text = TRUE, show_x_title = FALSE, show_y_title = TRUE)
pan_human_falsebelief <- plot_tom_panel(
  "False belief", "Human baseline", "B", "False-belief understanding",
  show_x_text = FALSE)
pan_human_irony <- plot_tom_panel(
  "Irony", "Human baseline", "C", "Irony recognition",
  show_x_text = FALSE)
pan_human_fauxpas <- plot_tom_panel(
  "Faux pas", "Human baseline", "D", "Faux-pas detection",
  show_x_text = TRUE, show_x_title = FALSE)

# 11.5) Lower block: consistency over trials
# E spans three rows; F, G and H are stacked on the right.
pan_consistency_overall <- plot_tom_panel(
  "Overall", "Consistency reference", "E", "Theory-of-mind inference",
  show_x_text = TRUE, show_x_title = TRUE, show_y_title = TRUE)
pan_consistency_falsebelief <- plot_tom_panel(
  "False belief", "Consistency reference", "F", "False-belief understanding",
  show_x_text = FALSE)
pan_consistency_irony <- plot_tom_panel(
  "Irony", "Consistency reference", "G", "Irony recognition",
  show_x_text = FALSE)
pan_consistency_fauxpas <- plot_tom_panel(
  "Faux pas", "Consistency reference", "H", "Faux-pas detection",
  show_x_text = TRUE, show_x_title = TRUE)

# 11.6) Assemble two matching blocks. A and E each span three rows.
tom_design <- "
AB
AC
AD
EF
EG
EH
"

Pic_tom_complete <- patchwork::wrap_plots(
  A = pan_human_overall,
  B = pan_human_falsebelief,
  C = pan_human_irony,
  D = pan_human_fauxpas,
  E = pan_consistency_overall,
  F = pan_consistency_falsebelief,
  G = pan_consistency_irony,
  H = pan_consistency_fauxpas,
  design = tom_design,
  widths = c(1, 1),
  heights = rep(1, 6)
)

print(Pic_tom_complete)

ggsave(
  file.path(output_dir, "viso_ToM_complete.pdf"),
  plot = Pic_tom_complete,
  width = figure_width,
  height = figure_height,
  units = "in",
  device = grDevices::pdf
)

message("Theory-of-mind inference visualization completed.")
message("Figure saved to: ", file.path(output_dir, "viso_ToM_complete.pdf"))
