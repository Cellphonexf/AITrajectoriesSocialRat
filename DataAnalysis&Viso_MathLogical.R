# Mathematical problem-solving and logical reasoning
# Programmed by Yining MAO & Feng XIAO (updated on 2026-12-02)
# Input: rawdata_math.xlsx and rawdata_logical.xlsx, one sheet per agent.
# Math: published human proportions; GPT-3.5 to GPT-4.1 direct 0/1 scores;
# GPT-5 series: 10 responses per item; complete repetitions required; ties excluded.
# Logic: direct scores for GPT-4o/4.1; 10 responses per item for later models.
# Logical items require >=6 correct or >=6 incorrect responses; otherwise excluded.
# Human baseline alignment and consistency scores are analyzed independently.
# For these benchmarks, consistency scores are test-level correct-item percentages.


# 0) Preparation
pkg <- c("tidyr", "dplyr", "readxl", "purrr", "stringr", "ggplot2", "patchwork", "openxlsx", "BayesFactor")

invisible(lapply(pkg, function(p) {
  if (!requireNamespace(p, quietly = TRUE)) {
    stop("Missing required R package: ", p, call. = FALSE)
  }
  library(p, character.only = TRUE)
}))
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


# 2) Code item-level responses

# 2.1) Published human proportions and GPT-3.5 to GPT-4.1: direct scores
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
                    Agent == "human" & between(FinalScore, 0, 1) ~ "HUMAN_BENCHMARK",
                    FinalScore %in% c(0, 1) ~ "DIRECT_0_1", 
                    TRUE ~ "INVALID_DIRECT_SCORE")
      )
  }
)

if (any(math_coded_early$CodingStatus == "INVALID_DIRECT_SCORE")) {
  stop("Unexpected direct math score; verify model 0/1 scores and human proportions.")
}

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

if (any(!is.na(math_repeated_long$Score) & !math_repeated_long$Score %in% c(0, 1))) {
  stop("Unexpected repeated math score; only 0, 1 and missing values are allowed.")
}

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


# 4) Correct-response rates by test
correct_response_by_test <- math_coded %>%
  filter(!is.na(FinalScore)) %>%
  group_by(Agent, Test) %>%
  summarise(
    N_Included = n(),
    N_Correct = sum(FinalScore),
    N_Incorrect = N_Included -
      N_Correct,
    CorrectResponseRate = mean(FinalScore),
    .groups = "drop"
  ) %>%
  mutate(Generation = match(as.character(Agent), model_order)) %>%
  arrange(Test, Generation)


# 6) MAIN ANALYSIS: Test-level human baseline alignment and consistency
# Human alignment = 100 * (1 - absolute difference in correct-response proportions).
# Consistency score = 100 * model correct-response rate.
# Calculate alignment within each test before averaging.

# 6.1) Human reference correct-response rate by test
human_test_correct_response <- correct_response_by_test %>%
  filter(Agent == "human") %>%
  select(Test, HumanCorrectResponseRate = CorrectResponseRate)

# 6.2) Human-baseline alignment by test
math_human_alignment <- correct_response_by_test %>%
  filter(Agent != "human") %>%
  left_join(human_test_correct_response, by = "Test") %>%
  mutate(
    SignedDeviation = CorrectResponseRate -
      HumanCorrectResponseRate,
    AbsoluteDistance = abs(SignedDeviation),
    AlignmentPercent = 100 *
      (1 - AbsoluteDistance),
    Baseline = "Human baseline"
  ) %>%
  select(
    Agent, Generation, Test, Baseline, CorrectResponseRate, HumanCorrectResponseRate, SignedDeviation, 
    AbsoluteDistance, AlignmentPercent, N_Included
  ) %>%
  arrange(Test, Generation)

# 6.3) Consistency-reference alignment by test
math_consistency_alignment <- correct_response_by_test %>%
  filter(Agent != "human") %>%
  mutate(
    ReferenceCorrectResponseRate = 1,
    AbsoluteDistance = abs(CorrectResponseRate - ReferenceCorrectResponseRate),
    AlignmentPercent = 100 *
      (1 - AbsoluteDistance),
    Baseline = "Consistency reference"
  ) %>%
  select(
    Agent, Generation, Test, Baseline, CorrectResponseRate, ReferenceCorrectResponseRate, 
    AbsoluteDistance, AlignmentPercent, N_Included
  ) %>%
  arrange(Test, Generation)

# 6.4) Combine human baseline alignment and consistency test-level alignment
math_test_alignment <- bind_rows(
  math_human_alignment %>%
    select(Agent, Generation, Test, Baseline, AlignmentPercent, N_Included),
  math_consistency_alignment %>%
    select(Agent, Generation, Test, Baseline, AlignmentPercent, N_Included)
) %>%
  mutate(
    Test = factor(Test, levels = test_order),
    Baseline = factor(Baseline, levels = c("Human baseline", "Consistency reference"))
  ) %>%
  arrange(Baseline, Test, Generation)


if (nrow(math_test_alignment) != 2L * length(model_order) * length(test_order) ||
    any(!is.finite(math_test_alignment$AlignmentPercent))) {
  stop("Incomplete math results: expected both tests for every model and reference.")
}

# 7) Overall Mathematical problem-solving alignment
# Overall alignment equally weights the two test-specific alignments.
math_overall_alignment <- math_test_alignment %>%
  group_by(Agent, Generation, Baseline) %>%
  summarise(
    N_Tests = sum(!is.na(AlignmentPercent)),
    AlignmentPercent = mean(AlignmentPercent, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Module = "Mathematical problem-solving") %>%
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

# 8.2) Overall Consistency-reference developmental trajectory
math_overall_consistency <- math_overall_alignment %>%
  filter(Baseline == "Consistency reference") %>%
  arrange(Generation)

math_consistency_test <- cor.test(
  math_overall_consistency$Generation,
  math_overall_consistency$AlignmentPercent,
  method = "spearman",
  exact = FALSE
)

math_consistency_trend_result <- data.frame(
  Baseline = "Consistency reference",
  N_Models =
    sum(complete.cases(math_overall_consistency$Generation, math_overall_consistency$AlignmentPercent)),
  Spearman_rho = unname(math_consistency_test$estimate),
  p_value = math_consistency_test$p.value,
  Significant = math_consistency_test$p.value <= 0.050,
  Direction = case_when(
    unname(math_consistency_test$estimate) > 0 ~ "Increasing consistency",
    unname(math_consistency_test$estimate) < 0 ~ "Decreasing consistency",
    TRUE ~ "No monotonic direction"
  )
)

# 8.3) Summary of primary developmental trajectories
math_primary_trends <- bind_rows(math_human_trend_result, math_consistency_trend_result)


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
      Baseline == "Consistency reference" & Spearman_rho > 0 ~ "Increasing consistency",
      Baseline == "Consistency reference" & Spearman_rho < 0 ~ "Decreasing consistency",
      Spearman_rho > 0 ~ "Increasing alignment",
      Spearman_rho < 0 ~ "Decreasing alignment",
      TRUE ~ "No monotonic direction"
    )
  ) %>%
  ungroup()


math_primary_trends <- add_bayesian_trend_evidence(
  trend_table = math_primary_trends, source_data = math_overall_alignment, by_cols = "Baseline",
  y_col = "AlignmentPercent"
)

math_test_trends <- add_bayesian_trend_evidence(
  trend_table = math_test_trends, source_data = math_test_alignment, by_cols = c("Baseline", "Test"),
  y_col = "AlignmentPercent"
)

# 14) Export analysis results
write.xlsx(
  list(
    Alignment_By_Test = math_test_alignment, Alignment_Overall = math_overall_alignment,
    Alignment_Test_Trend = math_test_trends, Alignment_Overall_Trend = math_primary_trends
  ), file = file.path(output_dir, "Results_math.xlsx"), overwrite = TRUE
)


# 15) Completion messages
message("Mathematical problem-solving human baseline alignment and consistency analysis completed.")
message("Results saved to: ", file.path(output_dir, "Results_math.xlsx"))


# 16) Logical reasoning: input and item-level coding
# Mathematical scoring rules and retained trend tests are unchanged.
logical_file <- "rawdata_logical.xlsx"

logical_single_agents <- c("4o", "4.1")
logical_repeated_agents <- c("5", "5.1", "5.2", "5.4")
logical_model_order <- c(logical_single_agents, logical_repeated_agents)
logical_repeat_cols <- paste0("Logical", 1:10)
baseline_order <- c("Human baseline", "Consistency reference")

logical_required_sheets <- c("human", logical_model_order)
logical_available_sheets <- readxl::excel_sheets(logical_file)
if (!all(logical_required_sheets %in% logical_available_sheets)) {
  stop("Missing logical sheets: ", paste(setdiff(logical_required_sheets, logical_available_sheets), collapse = ", "))
}
logical_raw <- set_names(logical_required_sheets) %>%
  map(function(sheet_name) {
    read_excel(logical_file, sheet = sheet_name, col_types = "text", na = c("NA", "#N/A"))
  })

# Read the previously coded human baseline (mean of individual conditional correct-response rates).
logical_human_correct_response <- as.numeric(logical_raw[["human"]]$Logical)
if (length(logical_human_correct_response) != 1L || !is.finite(logical_human_correct_response) ||
    logical_human_correct_response < 0 || logical_human_correct_response > 1) {
  stop("The logical human sheet must contain exactly one valid proportion between 0 and 1.")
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

# 17) Logical reasoning: correct-response rates and alignment scores
# Only the six primary logical models enter this independent analysis.
logical_correct_response <- logical_coded %>%
  group_by(Agent, Test) %>%
  summarise(
    N_Items = n(), N_Included = sum(!is.na(FinalScore)),
    N_Correct = sum(FinalScore == 1, na.rm = TRUE),
    N_Incorrect = sum(FinalScore == 0, na.rm = TRUE),
    N_Excluded = sum(is.na(FinalScore)),
    CorrectResponseRate = if (N_Included > 0) N_Correct / N_Included else NA_real_,
    .groups = "drop"
  ) %>%
  mutate(Generation = match(Agent, logical_model_order)) %>%
  arrange(match(Agent, logical_model_order))

logical_human_alignment <- logical_correct_response %>%
  mutate(HumanCorrectResponseRate = logical_human_correct_response,
         SignedDeviation = CorrectResponseRate - HumanCorrectResponseRate,
         AbsoluteDistance = abs(SignedDeviation),
         AlignmentPercent = 100 * (1 - AbsoluteDistance),
         Baseline = "Human baseline")

# Consistency reference: 100% of included items answered correctly.
logical_consistency_alignment <- logical_correct_response %>%
  mutate(ReferenceCorrectResponseRate = 1,
         AbsoluteDistance = abs(CorrectResponseRate - ReferenceCorrectResponseRate),
         AlignmentPercent = 100 * (1 - AbsoluteDistance),
         Baseline = "Consistency reference")

logical_overall_alignment <- bind_rows(logical_human_alignment, logical_consistency_alignment) %>%
  mutate(Module = "Logical reasoning", N_Tests = 1L,
         Baseline = factor(Baseline, levels = baseline_order)) %>%
  select(Agent, Generation, Module, Baseline, AlignmentPercent, N_Tests, N_Included) %>%
  arrange(Baseline, Generation)

# 18) Developmental trajectories: same inference as the original math code
# Two-sided Spearman tests (exact = FALSE), alpha = .05, no correction for
# the two prespecified overall baseline hypotheses; BF10 for non-significant trends.
# These are distinct from test-specific sensitivity analyses, which are not added.
new_trend <- function(data, y_col, reference) {
  ok <- complete.cases(data$Generation, data[[y_col]])
  x <- data$Generation[ok]
  y <- data[[y_col]][ok]
  rho <- p <- NA_real_
  if (length(x) >= 3L && length(unique(x)) >= 2L && length(unique(y)) >= 2L) {
    fit <- cor.test(x, y, method = "spearman", alternative = "two.sided", exact = FALSE)
    rho <- unname(fit$estimate)
    p <- fit$p.value
  }
  increasing_label <- if (reference == "Consistency reference") "Increasing consistency" else "Increasing alignment"
  decreasing_label <- if (reference == "Consistency reference") "Decreasing consistency" else "Decreasing alignment"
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
    bind_cols(tibble(Baseline = baseline_name), new_trend(subset_data, "AlignmentPercent", baseline_name))
  })
  add_bayesian_trend_evidence(result, data %>% mutate(Baseline = as.character(Baseline)),
                              by_cols = "Baseline", y_col = "AlignmentPercent")
}

logical_primary_trends <- new_dual_trends(logical_overall_alignment)

# 19) Export independent logical analysis
write.xlsx(
  list(
    Human_Reference = tibble(Test = "Logical", HumanCorrectResponseRate = logical_human_correct_response),
    Item_Coding = logical_coded,
    Correct_Response_Rate = logical_correct_response,
    Alignment_Overall = logical_overall_alignment,
    Alignment_Overall_Trend = logical_primary_trends
  ), file = file.path(output_dir, "Results_logical.xlsx"), overwrite = TRUE
)
message("Logical reasoning human baseline alignment and consistency analysis completed.")
message("Results saved to: ", file.path(output_dir, "Results_logical.xlsx"))


# 20) Visualization: Figure 5 (eight independent panels)
# Upper block A-C: mathematical human baseline alignment (blue).
# Middle block D-F: mathematical consistency over trials (green).
# Overall math panels span two rows on the left; the two tests are stacked
# on the right, matching the grouped layout of Figure 2.
# Bottom row G-H: logical reasoning alignment (blue) and consistency (green).
# Each panel contains only one measure. Fits are descriptive and drawn only
# if the corresponding two-sided Spearman test is significant.
# Overall tests use raw p; mathematical subtests use Holm-adjusted p.

# 20.1) Shared figure settings (matched to Figures 2-4)
figure_width <- 6
figure_height <- 9
figure_font_size <- 6
figure_text_size <- figure_font_size / ggplot2::.pt
model_labels <- paste0("GPT-", model_order)
logical_model_labels <- paste0("GPT-", logical_model_order)
blue_color <- "#3b85bd"
green_color <- "#9db648"
reference_line_color <- "grey70"

# 20.2) Shared plotting helper
plot_nonsocial_panel <- function(data, trends, reference, model_ids,
                                 panel_tag, panel_title,
                                 significance_col = "Significant",
                                 show_x_title = FALSE,
                                 show_y_title = TRUE) {
  plot_data <- data %>%
    filter(as.character(Baseline) == reference) %>%
    arrange(Generation)
  trend_data <- trends %>% filter(as.character(Baseline) == reference)
  
  if (nrow(plot_data) != length(model_ids) ||
      !identical(as.character(plot_data$Agent), model_ids) ||
      !identical(as.integer(plot_data$Generation), seq_along(model_ids)) ||
      any(!is.finite(plot_data$AlignmentPercent)) ||
      nrow(trend_data) != 1L || !significance_col %in% names(trend_data)) {
    stop("Incomplete or duplicated Figure 5 data for ", panel_title,
         " / ", reference, call. = FALSE)
  }
  
  # Stagger labels only for crowded nine-model panels; keep all scores visible.
  plot_data <- plot_data %>%
    mutate(LabelVjust = if_else(length(model_ids) == 9L & Generation %% 2L == 0L,
                                1.45, -0.85))
  panel_color <- if (reference == "Human baseline") blue_color else green_color
  y_title <- if (reference == "Human baseline") {
    "Human baseline alignment"
  } else {
    "Consistency over trials"
  }
  
  p <- ggplot(plot_data, aes(x = Generation, y = AlignmentPercent)) +
    geom_hline(yintercept = 100, linetype = "dotted", linewidth = 0.30,
               color = reference_line_color)
  
  if (isTRUE(trend_data[[significance_col]][[1]])) {
    p <- p + geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
                         linewidth = 0.65, linetype = "solid",
                         color = scales::alpha(panel_color, 0.90))
  }
  
  p +
    geom_line(linewidth = 0.50, color = panel_color) +
    geom_point(shape = 16, size = 1.05, color = panel_color) +
    geom_text(data = plot_data %>% filter(LabelVjust < 0),
              aes(label = sprintf("%.1f%%", AlignmentPercent)),
              color = panel_color, size = figure_text_size, vjust = -0.85) +
    geom_text(data = plot_data %>% filter(LabelVjust > 0),
              aes(label = sprintf("%.1f%%", AlignmentPercent)),
              color = panel_color, size = figure_text_size, vjust = 1.45) +
    scale_x_continuous(breaks = seq_along(model_ids),
                       labels = paste0("GPT-", model_ids),
                       limits = c(0.5, length(model_ids) + 0.5),
                       expand = expansion(mult = 0)) +
    scale_y_continuous(breaks = seq(0, 100, by = 25),
                       labels = scales::label_number(suffix = "%"),
                       expand = expansion(mult = 0)) +
    coord_cartesian(ylim = c(0, 108), clip = "off") +
    labs(tag = paste0(panel_tag, "."), title = panel_title,
         x = "LLM generation", y = if (show_y_title) y_title else NULL) +
    theme_classic(base_size = figure_font_size) +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1,
                                 color = "black", size = figure_font_size),
      axis.text.y = element_text(color = "black", size = figure_font_size),
      axis.title = element_text(color = "black", size = figure_font_size),
      # Reserve the same x-title space in matching upper/lower panels.
      axis.title.x = element_text(color = if (show_x_title) "black" else "transparent",
                                  size = figure_font_size),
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

# 20.3) Prepare the two mathematical subtests and their corrected trend tests
math_aqua <- math_test_alignment %>% filter(Test == "AQuA-RAT")
math_sat <- math_test_alignment %>% filter(Test == "SAT-MATH")
math_aqua_trends <- math_test_trends %>% filter(Test == "AQuA-RAT")
math_sat_trends <- math_test_trends %>% filter(Test == "SAT-MATH")

# 20.4) Upper block (A-C): mathematical human baseline alignment
panel_a <- plot_nonsocial_panel(math_overall_alignment, math_primary_trends,
                                "Human baseline", model_order, "A", "Mathematical problem-solving")
panel_b <- plot_nonsocial_panel(math_aqua, math_aqua_trends,
                                "Human baseline", model_order, "B", "AQuA-RAT (relatively easy task)",
                                significance_col = "Significant_adjusted", show_y_title = FALSE)
panel_c <- plot_nonsocial_panel(math_sat, math_sat_trends,
                                "Human baseline", model_order, "C", "SAT-MATH (relatively difficult task)",
                                significance_col = "Significant_adjusted", show_y_title = FALSE)

# 20.5) Middle block (D-F): mathematical consistency over trials
panel_d <- plot_nonsocial_panel(math_overall_alignment, math_primary_trends,
                                "Consistency reference", model_order, "D", "Mathematical problem-solving")
panel_e <- plot_nonsocial_panel(math_aqua, math_aqua_trends,
                                "Consistency reference", model_order, "E", "AQuA-RAT (relatively easy task)",
                                significance_col = "Significant_adjusted", show_y_title = FALSE)
panel_f <- plot_nonsocial_panel(math_sat, math_sat_trends,
                                "Consistency reference", model_order, "F", "SAT-MATH (relatively difficult task)",
                                significance_col = "Significant_adjusted", show_y_title = FALSE)

# 20.6) Bottom row (G-H): logical reasoning, side by side
panel_g <- plot_nonsocial_panel(logical_overall_alignment, logical_primary_trends,
                                "Human baseline", logical_model_order, "G", "Logical reasoning",
                                show_x_title = TRUE, show_y_title = TRUE)
panel_h <- plot_nonsocial_panel(logical_overall_alignment, logical_primary_trends,
                                "Consistency reference", logical_model_order, "H", "Logical reasoning",
                                show_x_title = TRUE, show_y_title = TRUE)

# 21) Combine and export one Figure 5
# Build the figure row by row so that panels A, D, G, and H all have the same total height.
# In rows 1 and 2, the right-hand side contains two stacked subpanels (B/C and E/F),
# while the left-hand panel (A or D) occupies the full row height.
# Row 3 contains G and H side by side, each occupying the full row height.
row_1 <- panel_a | (panel_b / panel_c)
row_2 <- panel_d | (panel_e / panel_f)
row_3 <- panel_g | panel_h

viso_math_logical <- (row_1 / row_2 / row_3) +
  patchwork::plot_layout(heights = c(1, 1, 1))

print(viso_math_logical)
ggsave(file.path(output_dir, "viso_MathLogical.pdf"),
       plot = viso_math_logical, width = figure_width, height = figure_height,
       units = "in", device = grDevices::pdf)

message("Mathematical problem-solving and logical reasoning visualization completed.")
message("Figure saved to: ", file.path(output_dir, "viso_MathLogical.pdf"))
