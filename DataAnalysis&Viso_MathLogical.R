# Mathematical problem-solving and logical reasoning
# Programmed by Yining MAO & Feng XIAO (updated on 2026-11-29)
# Input: rawdata_math.xlsx and rawdata_logical.xlsx, one sheet per agent.
# Human to GPT-4.1: direct 0/1 scores; GPT-5 series: 10 responses per item.
# Majority coding: >5 correct = 1, <5 = 0; 5:5 ties are excluded.


# 0) Preparation
pkg <- c("tidyr", "dplyr", "readxl", "purrr", "stringr", "ggplot2", "patchwork", "openxlsx", "BayesFactor")

lapply(pkg, require, character.only = TRUE)
# Use the script directory in RStudio.
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  script_path <- rstudioapi::getActiveDocumentContext()$path

  if (nzchar(script_path)) {
    setwd(dirname(script_path))
  }
}
theme_set(theme_classic(base_size = 8))
input_file <- "rawdata_math.xlsx"

output_dir <- "Outputs"

single_score_agents <- c("human", "3.5", "4", "4o", "4.1")

repeated_score_agents <- c("5", "5.1", "5.2", "5.3", "5.4")

model_order <- c("3.5", "4", "4o", "4.1", "5", "5.1", "5.2", "5.3", "5.4")

test_order <- c("AQuA-RAT", "SAT-MATH")

# 0.1) Output directory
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
required_sheets <- c("human", model_order)

# 1.1) Read each agent sheet
math_raw <- set_names(required_sheets) %>%
  map(
    function(sheet_name){
      read_excel(input_file, sheet = sheet_name) %>%
        mutate(Agent = sheet_name)
    }
  )


# 2) Code item-level accuracy

# 2.1) Human and GPT-3.5 to GPT-4o: direct 0/1 coding
math_coded_early <- map_dfr(
  single_score_agents,
  function(agent_name){
    math_raw[[agent_name]] %>%
      select(No., `AQuA-RAT`, `SAT-MATH`, Agent) %>%
      pivot_longer(cols = all_of(test_order), names_to = "Test", values_to = "FinalScore") %>%
      mutate(
        FinalScore = suppressWarnings(as.numeric(FinalScore)),
        N_Responses = if_else(is.na(FinalScore), 0L, 1L),
        CorrectResponses = FinalScore,
        CodingStatus =
          case_when(is.na(FinalScore) ~ "MISSING", 
                    FinalScore %in% c(0, 1) ~ "DIRECT_0_1", 
                    TRUE ~ "INVALID_DIRECT_SCORE")
      )
  }
)

# 2.3) GPT-5 to GPT-5.4: repeated-response columns
repeated_columns <- c(paste0("AQuA-RAT", 1:10), paste0("SAT-MATH", 1:10))

# 2.4) Convert repeated responses into long format
math_repeated_long <- map_dfr(
  repeated_score_agents,
  function(agent_name){
    math_raw[[agent_name]] %>%
      select(No., all_of(repeated_columns), Agent) %>%
      pivot_longer(
        cols = all_of(repeated_columns),
        names_to = c("Test", "Repetition"),
        names_pattern = "^(AQuA-RAT|SAT-MATH)([0-9]+)$",
        values_to = "Score"
      ) %>%
      mutate(Score = suppressWarnings(as.numeric(Score)), Repetition = as.integer(Repetition))
  }
)

# 2.6) GPT-5 to GPT-5.4: majority coding across 10 responses
math_coded_5x <- math_repeated_long %>%
  group_by(Agent, No., Test) %>%
  summarise(N_Responses = sum(!is.na(Score)), CorrectResponses = sum(Score, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    # Require 10 responses; exclude 5:5 ties.
    FinalScore = case_when(
        N_Responses != 10 ~ NA_real_,
        CorrectResponses > 5 ~ 1,
        CorrectResponses < 5 ~ 0,
        CorrectResponses == 5 ~ NA_real_,
        TRUE ~ NA_real_
      ),
    CodingStatus = case_when(
        N_Responses != 10 ~ "INCOMPLETE_REPETITIONS",
        CorrectResponses > 5 ~ "MAJORITY_CORRECT",
        CorrectResponses < 5 ~ "MAJORITY_INCORRECT",
        CorrectResponses == 5 ~ "TIE_REMOVED",
        TRUE ~ "UNCLASSIFIED"
      )
  )

# 2.9) Combine all agents into one item-level dataset
math_coded <- bind_rows(math_coded_early, math_coded_5x) %>%
  mutate(Agent = factor(Agent, levels = c("human", model_order)), Test = factor(Test, levels = test_order)) %>%
  arrange(Agent, Test, No.)


# 4) Accuracy by test
accuracy_by_test <- math_coded %>%
  filter(!is.na(FinalScore)) %>%
  group_by(Agent, Test) %>%
  summarise(
    N_Included = n(),
    N_Correct = sum(FinalScore),
    N_Incorrect = N_Included -
      N_Correct,
    Accuracy = mean(FinalScore),
    .groups = "drop"
  ) %>%
  mutate(Generation = match(as.character(Agent), model_order)) %>%
  arrange(Test, Generation)


# 6) MAIN ANALYSIS: Dual-reference test-level alignment
# Human alignment = 100 * (1 - absolute accuracy difference).
# Perfect-accuracy alignment = 100 * model accuracy.
# Calculate alignment within each test before averaging.

# 6.1) Human reference accuracy by test
human_test_accuracy <- accuracy_by_test %>%
  filter(Agent == "human") %>%
  select(Test, HumanAccuracy = Accuracy)

# 6.2) Human-baseline alignment by test
math_human_alignment <- accuracy_by_test %>%
  filter(Agent != "human") %>%
  left_join(human_test_accuracy, by = "Test") %>%
  mutate(
    SignedDeviation = Accuracy -
      HumanAccuracy,
    AbsoluteDistance = abs(SignedDeviation),
    AlignmentPercent = 100 *
      (1 - AbsoluteDistance),
    Baseline = "Human baseline"
  ) %>%
  select(
    Agent, Generation, Test, Baseline, Accuracy, HumanAccuracy, SignedDeviation, 
    AbsoluteDistance, AlignmentPercent, N_Included
  ) %>%
  arrange(Test, Generation)

# 6.3) Deterministic-baseline alignment by test
math_deterministic_alignment <- accuracy_by_test %>%
  filter(Agent != "human") %>%
  mutate(
    DeterministicAccuracy = 1,
    AbsoluteDistance = abs(Accuracy - DeterministicAccuracy),
    AlignmentPercent = 100 *
      (1 - AbsoluteDistance),
    Baseline = "Deterministic baseline"
  ) %>%
  select(
    Agent, Generation, Test, Baseline, Accuracy, DeterministicAccuracy, 
    AbsoluteDistance, AlignmentPercent, N_Included
  ) %>%
  arrange(Test, Generation)

# 6.4) Combine dual-reference test-level alignment
math_test_alignment <- bind_rows(
  math_human_alignment %>%
    select(Agent, Generation, Test, Baseline, AlignmentPercent, N_Included),
  math_deterministic_alignment %>%
    select(Agent, Generation, Test, Baseline, AlignmentPercent, N_Included)
) %>%
  mutate(
    Test = factor(Test, levels = test_order),
    Baseline = factor(Baseline, levels = c("Human baseline", "Deterministic baseline"))
  ) %>%
  arrange(Baseline, Test, Generation)


# 7) Overall Mathematical reasoning alignment
# Overall alignment equally weights the two test-specific alignments.
math_overall_alignment <- math_test_alignment %>%
  group_by(Agent, Generation, Baseline) %>%
  summarise(
    N_Tests = sum(!is.na(AlignmentPercent)),
    AlignmentPercent = mean(AlignmentPercent, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Module = "Mathematical reasoning") %>%
  select(Agent, Generation, Module, Baseline, AlignmentPercent, N_Tests) %>%
  arrange(Baseline, Generation)


# 8) PRIMARY developmental trajectories
# Test the two overall baseline hypotheses separately, without multiplicity correction.

# 8.1) Overall Human-baseline developmental trajectory
math_overall_human <- math_overall_alignment %>%
  filter(Baseline == "Human baseline") %>%
  arrange(Generation)

math_human_test <- cor.test(math_overall_human$Generation, math_overall_human$AlignmentPercent, method = "spearman", exact = FALSE)

math_human_trend_result <- data.frame(
  Baseline = "Human baseline",
  N_Models = sum(complete.cases(math_overall_human$Generation, math_overall_human$AlignmentPercent)),
  Spearman_rho = unname(math_human_test$estimate),
  p_value = math_human_test$p.value,
  Significant = math_human_test$p.value <= 0.050,
  Direction = case_when(
      unname(math_human_test$estimate) > 0 ~ "Increasing alignment",
      unname(math_human_test$estimate) < 0 ~ "Decreasing alignment",
      TRUE ~ "No monotonic direction"
    )
)

# 8.2) Overall Deterministic-baseline developmental trajectory
math_overall_deterministic <- math_overall_alignment %>%
  filter(Baseline == "Deterministic baseline") %>%
  arrange(Generation)

math_deterministic_test <- cor.test(
  math_overall_deterministic$Generation,
  math_overall_deterministic$AlignmentPercent,
  method = "spearman",
  exact = FALSE
)

math_deterministic_trend_result <- data.frame(
  Baseline = "Deterministic baseline",
  N_Models =
    sum(complete.cases(math_overall_deterministic$Generation, math_overall_deterministic$AlignmentPercent)),
  Spearman_rho = unname(math_deterministic_test$estimate),
  p_value = math_deterministic_test$p.value,
  Significant = math_deterministic_test$p.value <= 0.050,
  Direction = case_when(
      unname(math_deterministic_test$estimate) > 0 ~ "Increasing alignment",
      unname(math_deterministic_test$estimate) < 0 ~ "Decreasing alignment",
      TRUE ~ "No monotonic direction"
    )
)

# 8.3) Summary of primary developmental trajectories
math_primary_trends <- bind_rows(math_human_trend_result, math_deterministic_trend_result)


# 9) Test-specific developmental trajectories
# Apply Holm correction across the two tests within each baseline.
math_test_trends_raw <- math_test_alignment %>%
  group_by(Baseline, Test) %>%
  summarise(
    N_Models = sum(complete.cases(Generation, AlignmentPercent)),
    Spearman_rho = cor(Generation, AlignmentPercent, method = "spearman", use = "complete.obs"),
    p_raw = cor.test(Generation, AlignmentPercent, method = "spearman", exact = FALSE)$p.value,
    .groups = "drop"
  )

math_test_trends <- math_test_trends_raw %>%
  group_by(Baseline) %>%
  mutate(
    p_adjusted = p.adjust(p_raw, method = "holm"),
    Correction = "Holm within baseline (2 test-specific tests)",
    Significant_raw = p_raw <= 0.050,
    Significant_adjusted = p_adjusted <= 0.050,
    Direction = case_when(
        Spearman_rho > 0 ~ "Increasing alignment",
        Spearman_rho < 0 ~ "Decreasing alignment",
        TRUE ~ "No monotonic direction"
      )
  ) %>%
  ungroup()


# 10) Direct Human-vs-Deterministic developmental comparison
# BaselineGap = perfect-accuracy alignment minus human alignment.
# Positive gaps favor perfect accuracy; positive rho indicates an increasing gap.

# 10.1) Overall mathematical baseline gap
math_overall_gap <- math_overall_alignment %>%
  select(Agent, Generation, Baseline, AlignmentPercent) %>%
  pivot_wider(names_from = Baseline, values_from = AlignmentPercent) %>%
  mutate(BaselineGap = `Deterministic baseline` - `Human baseline`) %>%
  arrange(Generation)

# 10.2) Overall mathematical baseline-gap trajectory
math_overall_gap_test <- cor.test(math_overall_gap$Generation, math_overall_gap$BaselineGap, method = "spearman", exact = FALSE)

math_overall_gap_result <- data.frame(
  Analysis = "Deterministic minus Human baseline alignment",
  N_Models = sum(complete.cases(math_overall_gap$Generation, math_overall_gap$BaselineGap)),
  Spearman_rho = unname(math_overall_gap_test$estimate),
  p_value = math_overall_gap_test$p.value,
  Significant = math_overall_gap_test$p.value <= 0.050,
  Direction = case_when(
      unname(math_overall_gap_test$estimate) > 0 ~ "Increasing relative deterministic alignment",
      unname(math_overall_gap_test$estimate) < 0 ~ "Increasing relative human alignment",
      TRUE ~ "No monotonic direction"
    )
)

# 10.3) Test-specific baseline gaps
math_test_gap <- math_test_alignment %>%
  select(Agent, Generation, Test, Baseline, AlignmentPercent) %>%
  pivot_wider(names_from = Baseline, values_from = AlignmentPercent) %>%
  mutate(BaselineGap = `Deterministic baseline` - `Human baseline`) %>%
  arrange(Test, Generation)

# 10.4) Test-specific baseline-gap trajectories
# Apply Holm correction across the two test-specific gap trends.
math_test_gap_trends <- math_test_gap %>%
  group_by(Test) %>%
  summarise(
    N_Models = sum(complete.cases(Generation, BaselineGap)),
    Spearman_rho = cor(Generation, BaselineGap, method = "spearman", use = "complete.obs"),
    p_raw = cor.test(Generation, BaselineGap, method = "spearman", exact = FALSE)$p.value,
    .groups = "drop"
  ) %>%
  mutate(
    p_adjusted = p.adjust(p_raw, method = "holm"),
    Correction = "Holm (2 test-specific baseline-gap tests)",
    Significant_raw = p_raw <= 0.050,
    Significant_adjusted = p_adjusted <= 0.050,
    Direction = case_when(
        Spearman_rho > 0 ~ "Increasing relative deterministic alignment",
        Spearman_rho < 0 ~ "Increasing relative human alignment",
        TRUE ~ "No monotonic direction"
      )
  )

math_primary_trends <- add_bayesian_trend_evidence(
  trend_table = math_primary_trends, source_data = math_overall_alignment, by_cols = "Baseline",
  y_col = "AlignmentPercent"
)

math_test_trends <- add_bayesian_trend_evidence(
  trend_table = math_test_trends, source_data = math_test_alignment, by_cols = c("Baseline", "Test"),
  y_col = "AlignmentPercent"
)

math_overall_gap_result <- add_bayesian_trend_evidence(trend_table = math_overall_gap_result, source_data = math_overall_gap, y_col = "BaselineGap")

math_test_gap_trends <- add_bayesian_trend_evidence(
  trend_table = math_test_gap_trends, source_data = math_test_gap, by_cols = "Test", y_col = "BaselineGap"
)


# 14) Export analysis results
write.xlsx(
  list(
    Alignment_By_Test = math_test_alignment, Alignment_Overall = math_overall_alignment,
    Alignment_Test_Trend = math_test_trends, Alignment_Overall_Trend = math_primary_trends,
    Baseline_Gap_By_Test = math_test_gap, Baseline_Gap_overall = math_overall_gap,
    Baseline_Gap_Test_Trend = math_test_gap_trends, Baseline_Gap_Overall_Trend = math_overall_gap_result
  ), file = file.path(output_dir, "Results_math.xlsx"), overwrite = TRUE
)


# 15) Completion messages
message("Mathematical reasoning dual-reference analysis completed.")
message("Results saved to: ", file.path(output_dir, "Results_math.xlsx"))


# 16) Logical reasoning: input and item-level coding
# The original mathematical analyses above are deliberately unchanged.
logical_file <- "rawdata_logical.xlsx"

logical_single_agents <- c("4o", "4.1")
logical_repeated_agents <- c("5", "5.1", "5.2", "5.4")
logical_model_order <- c(logical_single_agents, logical_repeated_agents)
logical_repeat_cols <- paste0("Logical", 1:10)
baseline_order <- c("Human baseline", "Deterministic baseline")

logical_required_sheets <- c("human", logical_model_order)
logical_available_sheets <- readxl::excel_sheets(logical_file)
if (!all(logical_required_sheets %in% logical_available_sheets)) {
  stop("Missing logical sheets: ", paste(setdiff(logical_required_sheets, logical_available_sheets), collapse = ", "))
}
logical_raw <- set_names(logical_required_sheets) %>%
  map(function(sheet_name) {
    read_excel(logical_file, sheet = sheet_name, col_types = "text", na = c("NA", "#N/A"))
  })

# Read the previously coded human baseline (mean of individual conditional accuracies).
logical_human_accuracy <- as.numeric(logical_raw[["human"]]$Logical)
if (length(logical_human_accuracy) != 1L || !is.finite(logical_human_accuracy) ||
    logical_human_accuracy < 0 || logical_human_accuracy > 1) {
  stop("The logical human sheet must contain exactly one valid accuracy between 0 and 1.")
}

# Validate the input: 1 = correct, 0 = incorrect, NA = indeterminate.
# Do not silently transform unexpected codes into missing values.
parse_logical_score <- function(x) {
  x <- trimws(as.character(x))
  x[x %in% c("", "NA", "#N/A")] <- NA_character_
  score <- suppressWarnings(as.numeric(x))
  if (any(!is.na(x) & (is.na(score) | !score %in% c(0, 1)))) {
    stop("Unexpected logical score; only 0, 1 and NA are allowed.")
  }
  score
}

validate_logical_items <- function(df, sheet_name, required_cols) {
  if (!all(c("No.", required_cols) %in% names(df))) {
    stop("Missing columns in logical sheet: ", sheet_name)
  }
  ids <- suppressWarnings(as.numeric(df$No.))
  if (anyNA(ids) || anyDuplicated(ids) || !setequal(ids, seq_len(20))) {
    stop("Expected unique item numbers 1 to 20 in logical sheet: ", sheet_name)
  }
  df$No. <- as.integer(ids)
  df
}

# 16.1) Direct scores (temperature-0 GPT-4o and GPT-4.1)
logical_coded_direct <- map_dfr(logical_single_agents, function(agent_name) {
  validate_logical_items(logical_raw[[agent_name]], agent_name, "Logical") %>%
    transmute(
      Agent = agent_name, No., Test = "Logical", FinalScore = parse_logical_score(Logical),
      N_Planned = 1L, N_Responses = as.integer(!is.na(FinalScore)),
      CorrectResponses = as.integer(!is.na(FinalScore) & FinalScore == 1),
      IncorrectResponses = as.integer(!is.na(FinalScore) & FinalScore == 0),
      N_Indeterminate = 1L - N_Responses,
      CodingStatus = if_else(is.na(FinalScore), "INDETERMINATE", "DIRECT_0_1")
    )
})

# 16.2) Ten independent responses per item (temperature-1 collection)
logical_repeated_long <- map_dfr(logical_repeated_agents, function(agent_name) {
  validate_logical_items(logical_raw[[agent_name]], agent_name, logical_repeat_cols) %>%
    select(No., all_of(logical_repeat_cols)) %>%
    pivot_longer(cols = all_of(logical_repeat_cols), names_to = "Repetition",
                 names_pattern = "^Logical([0-9]+)$", values_to = "Score") %>%
    mutate(Agent = agent_name, Test = "Logical", Repetition = as.integer(Repetition),
           Score = parse_logical_score(Score)) %>%
    select(Agent, No., Test, Repetition, Score)
})

# Logical-specific majority rule, agreed before analysis:
# >=6 correct responses -> 1; >=6 incorrect responses -> 0;
# otherwise -> NA. An indeterminate response never counts as incorrect.
# The denominator for the voting threshold remains 10, not the valid-response count.
logical_coded_repeated <- logical_repeated_long %>%
  group_by(Agent, No., Test) %>%
  summarise(
    N_Planned = n(), N_Responses = sum(!is.na(Score)),
    CorrectResponses = sum(Score == 1, na.rm = TRUE),
    IncorrectResponses = sum(Score == 0, na.rm = TRUE),
    N_Indeterminate = sum(is.na(Score)), .groups = "drop"
  ) %>%
  mutate(
    FinalScore = case_when(
      N_Planned != 10L ~ NA_real_,
      CorrectResponses >= 6L ~ 1,
      IncorrectResponses >= 6L ~ 0,
      TRUE ~ NA_real_
    ),
    CodingStatus = case_when(
      N_Planned != 10L ~ "INCOMPLETE_REPETITIONS",
      CorrectResponses >= 6L ~ "MAJORITY_CORRECT",
      IncorrectResponses >= 6L ~ "MAJORITY_INCORRECT",
      CorrectResponses == 5L & IncorrectResponses == 5L ~ "TIE_REMOVED",
      TRUE ~ "NO_STRICT_MAJORITY"
    )
  )

logical_coded <- bind_rows(logical_coded_direct, logical_coded_repeated) %>%
  mutate(Generation = match(Agent, logical_model_order)) %>%
  arrange(match(Agent, logical_model_order), No.)

# 17) Logical reasoning: accuracy and dual-reference alignment
# Only the six primary logical models enter this independent analysis.
logical_accuracy <- logical_coded %>%
  group_by(Agent, Test) %>%
  summarise(
    N_Items = n(), N_Included = sum(!is.na(FinalScore)),
    N_Correct = sum(FinalScore == 1, na.rm = TRUE),
    N_Incorrect = sum(FinalScore == 0, na.rm = TRUE),
    N_Excluded = sum(is.na(FinalScore)),
    Accuracy = if (N_Included > 0) N_Correct / N_Included else NA_real_,
    .groups = "drop"
  ) %>%
  mutate(Generation = match(Agent, logical_model_order)) %>%
  arrange(match(Agent, logical_model_order))

logical_human_alignment <- logical_accuracy %>%
  mutate(HumanAccuracy = logical_human_accuracy,
         SignedDeviation = Accuracy - HumanAccuracy,
         AbsoluteDistance = abs(SignedDeviation),
         AlignmentPercent = 100 * (1 - AbsoluteDistance),
         Baseline = "Human baseline")

# The original code calls perfect accuracy the Deterministic baseline.
# Here it is the same reference as extremeness alignment (100% accuracy).
logical_deterministic_alignment <- logical_accuracy %>%
  mutate(DeterministicAccuracy = 1,
         AbsoluteDistance = abs(Accuracy - DeterministicAccuracy),
         AlignmentPercent = 100 * (1 - AbsoluteDistance),
         Baseline = "Deterministic baseline")

logical_overall_alignment <- bind_rows(logical_human_alignment, logical_deterministic_alignment) %>%
  mutate(Module = "Logical reasoning", N_Tests = 1L,
         Baseline = factor(Baseline, levels = baseline_order)) %>%
  select(Agent, Generation, Module, Baseline, AlignmentPercent, N_Tests, N_Included) %>%
  arrange(Baseline, Generation)

# 18) Developmental trajectories: same inference as the original math code
# Two-sided Spearman tests (exact = FALSE), alpha = .05, no correction for
# the two prespecified overall baseline hypotheses; BF10 for non-significant trends.
# These are distinct from test-specific sensitivity analyses, which are not added.
new_trend <- function(data, y_col, gap = FALSE) {
  ok <- complete.cases(data$Generation, data[[y_col]])
  x <- data$Generation[ok]
  y <- data[[y_col]][ok]
  rho <- p <- NA_real_
  if (length(x) >= 3L && length(unique(x)) >= 2L && length(unique(y)) >= 2L) {
    fit <- cor.test(x, y, method = "spearman", alternative = "two.sided", exact = FALSE)
    rho <- unname(fit$estimate)
    p <- fit$p.value
  }
  # Separate the conditional labels from the case_when() formulas.
  if (gap) {
    increasing_label <- "Increasing relative deterministic alignment"
    decreasing_label <- "Increasing relative human alignment"
  } else {
    increasing_label <- "Increasing alignment"
    decreasing_label <- "Decreasing alignment"
  }
  tibble(N_Models = length(x), Spearman_rho = rho, p_value = p,
         Significant = p <= 0.050,
         Direction = case_when(
           is.na(rho) ~ NA_character_,
           rho > 0 ~ increasing_label,
           rho < 0 ~ decreasing_label,
           TRUE ~ "No monotonic direction"
         ))
}

new_dual_trends <- function(data) {
  result <- map_dfr(baseline_order, function(baseline_name) {
    subset_data <- data %>% filter(as.character(Baseline) == baseline_name)
    bind_cols(tibble(Baseline = baseline_name), new_trend(subset_data, "AlignmentPercent"))
  })
  add_bayesian_trend_evidence(result, data %>% mutate(Baseline = as.character(Baseline)),
                              by_cols = "Baseline", y_col = "AlignmentPercent")
}

logical_primary_trends <- new_dual_trends(logical_overall_alignment)

# 18.1) Direct human-versus-extremeness alignment contrast
# As in the original math analysis: positive gap favors perfect accuracy.
new_baseline_gap <- function(data) {
  data %>%
    select(Agent, Generation, Baseline, AlignmentPercent) %>%
    pivot_wider(names_from = Baseline, values_from = AlignmentPercent) %>%
    mutate(BaselineGap = `Deterministic baseline` - `Human baseline`) %>%
    arrange(Generation)
}
new_gap_trend <- function(data) {
  result <- bind_cols(tibble(Analysis = "Deterministic minus Human baseline alignment"),
                      new_trend(data, "BaselineGap", gap = TRUE))
  add_bayesian_trend_evidence(result, data, y_col = "BaselineGap")
}
logical_overall_gap <- new_baseline_gap(logical_overall_alignment)
logical_overall_gap_result <- new_gap_trend(logical_overall_gap)


# 19) Export independent logical analysis
write.xlsx(
  list(
    Human_Reference = tibble(Test = "Logical", HumanAccuracy = logical_human_accuracy),
    Item_Coding = logical_coded,
    Accuracy = logical_accuracy,
    Alignment_Overall = logical_overall_alignment,
    Alignment_Overall_Trend = logical_primary_trends,
    Baseline_Gap_overall = logical_overall_gap,
    Baseline_Gap_Overall_Trend = logical_overall_gap_result
  ), file = file.path(output_dir, "Results_logical.xlsx"), overwrite = TRUE
)
message("Logical reasoning dual-reference analysis completed.")
message("Results saved to: ", file.path(output_dir, "Results_logical.xlsx"))


# 20) Visualization: mathematical problem-solving and logical reasoning
# Independent analyses, four panels in one 2 x 2 figure.
# Preserve the original colours, shapes, sizes, labels and significance rules.

# 20.1) Shared figure settings
model_labels <- paste0("GPT-", model_order)
logical_model_labels <- paste0("GPT-", logical_model_order)
blue_color <- "#3b85bd"
green_color <- "#9db648"
reference_color <- "grey70"
figure_text_size <- 6 / ggplot2::.pt

display_baselines <- c("Human baseline", "Perfect accuracy (100%)")
plot_colors <- setNames(c(blue_color, green_color), display_baselines)
plot_shapes <- setNames(c(1, 2), display_baselines)

# 20.2) Shared plotting function
# Overall panels use raw p <= .05; math subtests use Holm-adjusted p <= .05.
plot_alignment <- function(data, trends, labels, tag, title,
                           significance_col = "Significant", show_y_title = TRUE) {
  plot_data <- data %>%
    transmute(Generation, Alignment = AlignmentPercent,
              DisplayBaseline = factor(as.character(Baseline),
                                       levels = baseline_order,
                                       labels = display_baselines)) %>%
    arrange(DisplayBaseline, Generation)

  p <- ggplot(plot_data, aes(x = Generation, y = Alignment,
                            color = DisplayBaseline, shape = DisplayBaseline,
                            group = DisplayBaseline)) +
    geom_hline(yintercept = 100, linetype = "dashed", linewidth = 0.30,
               color = reference_color)

  # Add a fitted line only when the corresponding Spearman trend is significant.
  for (i in seq_along(baseline_order)) {
    is_significant <- trends[[significance_col]][
      as.character(trends$Baseline) == baseline_order[i]]
    if (length(is_significant) == 1L && isTRUE(is_significant)) {
      p <- p + geom_smooth(
        data = plot_data %>% filter(DisplayBaseline == display_baselines[i]),
        aes(x = Generation, y = Alignment), inherit.aes = FALSE,
        method = "lm", formula = y ~ x, se = FALSE, linewidth = 0.90,
        color = scales::alpha(plot_colors[[i]], 0.80), show.legend = FALSE)
    }
  }

  y_title <- NULL
  if (show_y_title) {
    y_title <- "Alignment percentage"
  }

  p +
    geom_line(linewidth = 0.48) +
    geom_point(size = 1.75, stroke = 0.70) +
    geom_text(data = plot_data %>% filter(DisplayBaseline == display_baselines[1]),
              aes(x = Generation, y = Alignment, label = sprintf("%.1f%%", Alignment)),
              inherit.aes = FALSE, color = blue_color, size = figure_text_size,
              vjust = -0.95, show.legend = FALSE) +
    geom_text(data = plot_data %>% filter(DisplayBaseline == display_baselines[2]),
              aes(x = Generation, y = Alignment, label = sprintf("%.1f%%", Alignment)),
              inherit.aes = FALSE, color = green_color, size = figure_text_size,
              vjust = 1.35, show.legend = FALSE) +
    scale_color_manual(values = plot_colors, breaks = display_baselines) +
    scale_shape_manual(values = plot_shapes, breaks = display_baselines) +
    scale_x_continuous(limits = c(1, length(labels)), breaks = seq_along(labels),
                       labels = labels, expand = expansion(mult = c(0.025, 0.025))) +
    scale_y_continuous(breaks = seq(0, 100, by = 25),
                       labels = scales::label_number(suffix = "%")) +
    coord_cartesian(ylim = c(0, 105), clip = "off") +
    labs(tag = tag, title = title, x = "LLM generation",
         y = y_title,
         color = NULL, shape = NULL) +
    guides(color = guide_legend(nrow = 1), shape = guide_legend(nrow = 1)) +
    theme_classic(base_size = 6) +
    theme(
      axis.text.x = element_text(angle = 35, hjust = 1, vjust = 1, color = "black", size = 6),
      axis.text.y = element_text(color = "black", size = 6),
      axis.title.x = element_text(color = "black", size = 6),
      # Explicitly set vertical orientation; do not inherit a blank/horizontal title.
      axis.title.y = element_text(angle = 90, hjust = 0.5, vjust = 0.5,
                                  color = "black", size = 6,
                                  margin = margin(r = 3)),
      legend.position = "bottom", legend.direction = "horizontal",
      legend.justification = "center", legend.background = element_blank(),
      legend.key.width = grid::unit(0.65, "lines"),
      legend.key.height = grid::unit(0.65, "lines"),
      legend.spacing.y = grid::unit(0, "pt"), legend.text = element_text(size = 6),
      plot.title.position = "panel",
      plot.title = element_text(size = 6, face = "bold", hjust = 0.5),
      plot.tag = element_text(face = "bold", size = 6),
      plot.tag.position = c(0, 1), plot.margin = margin(4, 5, 4, 4)
    )
}

# 20.3) Four panels
# Mathematical problem-solving: panels a-c
# Logical reasoning: panel d

panel_a <- plot_alignment(
  math_overall_alignment,
  math_primary_trends,
  model_labels,
  "a",
  "Mathematical problem-solving"
) +
  theme(legend.position = "none")

panel_b <- plot_alignment(
  math_test_alignment %>% filter(Test == "AQuA-RAT"),
  math_test_trends %>% filter(Test == "AQuA-RAT"),
  model_labels,
  "b",
  "AQuA-RAT (relatively easy task)",
  significance_col = "Significant_adjusted",
  show_y_title = FALSE
) +
  theme(legend.position = "none")

panel_c <- plot_alignment(
  math_test_alignment %>% filter(Test == "SAT-MATH"),
  math_test_trends %>% filter(Test == "SAT-MATH"),
  model_labels,
  "c",
  "SAT-MATH (relatively difficult task)",
  significance_col = "Significant_adjusted"
) +
  theme(legend.position = "none")

panel_d <- plot_alignment(
  logical_overall_alignment,
  logical_primary_trends,
  logical_model_labels,
  "d",
  "Logical reasoning",
  show_y_title = FALSE
) +
  theme(
    legend.position = c(0.98, 0.16),
    legend.justification = c(1, 0),
    legend.direction = "vertical",
    legend.box = "vertical",
    legend.background = element_blank(),
    legend.key.width = grid::unit(0.65, "lines"),
    legend.key.height = grid::unit(0.65, "lines"),
    legend.spacing.y = grid::unit(0, "pt"),
    legend.text = element_text(size = 6)
  ) +
  guides(
    color = guide_legend(ncol = 1, byrow = TRUE),
    shape = guide_legend(ncol = 1, byrow = TRUE)
  )

# 21) Combine and export Figure 5
viso_math_logical <- (
  panel_a + panel_b +
  panel_c + panel_d +
  plot_layout(
    ncol = 2,
    nrow = 2,
    widths = c(1, 1),
    heights = c(1, 1)
  )
)

print(viso_math_logical)

ggsave(
  file.path(output_dir, "viso_MathLogical.pdf"),
  plot = viso_math_logical,
  width = 6,
  height = 5,
  units = "in",
  device = grDevices::pdf
)

message("Mathematical and logical reasoning visualization completed.")
message("Figure saved to: ", file.path(output_dir, "viso_MathLogical.pdf"))
