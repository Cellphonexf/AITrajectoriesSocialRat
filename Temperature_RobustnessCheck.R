# Temperature robustness check: mathematical problem-solving and logical reasoning
# Programmed by Feng XIAO (2026-11-27)
# Input: rawdata_math.xlsx and rawdata_logical.xlsx; GPT-4o and GPT-4.1, temperature 0 vs. 1.
# Temperature 1: 10 responses per item, coded by majority vote.
# Math: >5 correct = 1, <5 = 0; 5:5 ties are excluded.
# Logical: >=6 correct = 1, >=6 incorrect = 0; otherwise NA.
# Statistical test: two-sided exact McNemar test on paired item scores.


# 0) Preparation
pkg <- c("readxl", "dplyr", "purrr", "openxlsx")
lapply(pkg, require, character.only = TRUE)

# Use the script directory in RStudio.
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  script_path <- rstudioapi::getActiveDocumentContext()$path
  if (nzchar(script_path)) {
    setwd(dirname(script_path))
  }
}

input_file <- "rawdata_math.xlsx"
output_dir <- "Outputs"
model_order <- c("4o", "4.1")
test_order <- c("AQuA-RAT", "SAT-MATH")
test_items <- c("AQuA-RAT" = 254L, "SAT-MATH" = 220L)


# 1) Data input
required_sheets <- c(model_order, paste0(model_order, "_robustcheck"))
math_raw <- setNames(required_sheets, required_sheets) %>%
  purrr::map(function(sheet_name) readxl::read_excel(input_file, sheet = sheet_name))


# 2) Code item-level accuracy
# Temperature 0: single binary score per item.
# Temperature 1: ten binary scores; 5:5 ties are removed.
math_coded <- purrr::map_dfr(model_order, function(model_name) {
  original <- math_raw[[model_name]]
  robust <- math_raw[[paste0(model_name, "_robustcheck")]]

  purrr::map_dfr(test_order, function(test_name) {
    n_items <- test_items[[test_name]]
    score_cols <- paste0(test_name, 1:10)

    original_test <- original %>%
      dplyr::select(`No.`, Temp0 = dplyr::all_of(test_name)) %>%
      dplyr::filter(`No.` %in% seq_len(n_items))

    robust_test <- robust %>%
      dplyr::select(`No.`, dplyr::all_of(score_cols)) %>%
      dplyr::filter(`No.` %in% seq_len(n_items))

    paired <- dplyr::inner_join(original_test, robust_test, by = "No.") %>%
      dplyr::arrange(`No.`)

    if (nrow(paired) != n_items ||
        anyDuplicated(original_test$`No.`) || anyDuplicated(robust_test$`No.`)) {
      stop(paste("Item matching failed:", model_name, test_name))
    }

    temp0 <- as.numeric(paired$Temp0)
    repetitions <- as.matrix(paired[, score_cols])
    storage.mode(repetitions) <- "numeric"

    if (anyNA(temp0) || anyNA(repetitions) ||
        any(!temp0 %in% c(0, 1)) || any(!repetitions %in% c(0, 1))) {
      stop(paste("Missing or invalid binary scores:", model_name, test_name))
    }

    n_correct <- rowSums(repetitions)
    temp1 <- dplyr::case_when(
      n_correct > 5 ~ 1,
      n_correct < 5 ~ 0,
      TRUE ~ NA_real_
    )

    tibble::tibble(
      Agent = paste0("GPT-", model_name),
      Test = test_name,
      Item = paired$`No.`,
      Temp0 = temp0,
      Temp1 = temp1
    )
  })
})


# 3) Robustness analysis: exact McNemar test
# Compare scores from the SAME items, removing 5:5 ties from both conditions.
math_robustness <- math_coded %>%
  dplyr::group_by(Agent, Test) %>%
  dplyr::group_modify(function(data, key) {
    n_ties <- sum(is.na(data$Temp1))
    valid <- data %>% dplyr::filter(!is.na(Temp1))

    gain <- sum(valid$Temp0 == 0 & valid$Temp1 == 1)
    loss <- sum(valid$Temp0 == 1 & valid$Temp1 == 0)
    n_discordant <- gain + loss

    # Exact two-sided McNemar = binomial test of discordant pairs.
    p_value <- if (n_discordant == 0) 1 else
      stats::binom.test(gain, n_discordant, p = 0.5, alternative = "two.sided")$p.value

    tibble::tibble(
      N_Included = nrow(valid),
      N_Ties_Removed = n_ties,
      Accuracy_Temp0 = 100 * mean(valid$Temp0),
      Accuracy_Temp1 = 100 * mean(valid$Temp1),
      Difference_pp = 100 * (mean(valid$Temp1) - mean(valid$Temp0)),
      N_Gained = gain,
      N_Lost = loss,
      McNemar_p = p_value
    )
  }) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(
    Agent = factor(Agent, levels = paste0("GPT-", model_order)),
    Test = factor(Test, levels = test_order)
  ) %>%
  dplyr::arrange(Agent, Test)


# 4) Logical reasoning: data input and item-level coding
# Keep the mathematical analysis above unchanged.
logical_file <- "rawdata_logical.xlsx"
logical_n_items <- 20L
logical_score_cols <- paste0("Logical", 1:10)

logical_raw <- setNames(required_sheets, required_sheets) %>%
  purrr::map(function(sheet_name) {
    readxl::read_excel(logical_file, sheet = sheet_name,
                       col_types = "text", na = c("NA", "#N/A"))
  })

# Allow 0, 1 and NA only. An indeterminate answer is not an incorrect answer.
parse_logical_score <- function(x) {
  x <- trimws(as.character(x))
  x[x %in% c("", "NA", "#N/A")] <- NA_character_
  score <- suppressWarnings(as.numeric(x))
  if (any(!is.na(x) & (is.na(score) | !score %in% c(0, 1)))) {
    stop("Unexpected logical score: only 0, 1 and NA are allowed.")
  }
  score
}

logical_coded <- purrr::map_dfr(model_order, function(model_name) {
  original <- logical_raw[[model_name]] %>%
    dplyr::select(`No.`, Temp0 = Logical) %>%
    dplyr::mutate(`No.` = suppressWarnings(as.numeric(`No.`)))
  robust <- logical_raw[[paste0(model_name, "_robustcheck")]] %>%
    dplyr::select(`No.`, dplyr::all_of(logical_score_cols)) %>%
    dplyr::mutate(`No.` = suppressWarnings(as.numeric(`No.`)))

  # Require the same 20 unique item IDs in both temperature conditions.
  expected_items <- seq_len(logical_n_items)
  if (anyNA(original$`No.`) || anyNA(robust$`No.`) ||
      anyDuplicated(original$`No.`) || anyDuplicated(robust$`No.`) ||
      !setequal(original$`No.`, expected_items) ||
      !setequal(robust$`No.`, expected_items)) {
    stop(paste("Logical item matching failed:", model_name))
  }

  paired <- dplyr::inner_join(original, robust, by = "No.") %>%
    dplyr::arrange(`No.`)
  temp0 <- parse_logical_score(paired$Temp0)
  repetitions <- as.matrix(paired[, logical_score_cols])
  repetitions <- matrix(parse_logical_score(repetitions),
                        nrow = nrow(paired), ncol = 10L)

  # Strict majority across all ten planned responses (not only non-NA votes).
  n_correct <- rowSums(repetitions == 1, na.rm = TRUE)
  n_incorrect <- rowSums(repetitions == 0, na.rm = TRUE)
  n_indeterminate <- rowSums(is.na(repetitions))
  temp1 <- dplyr::case_when(
    n_correct >= 6L ~ 1,
    n_incorrect >= 6L ~ 0,
    TRUE ~ NA_real_
  )

  tibble::tibble(
    Agent = paste0("GPT-", model_name),
    Test = "Logical",
    Item = paired$`No.`,
    Temp0 = temp0,
    Temp1 = temp1,
    N_Correct_Temp1 = n_correct,
    N_Incorrect_Temp1 = n_incorrect,
    N_Indeterminate_Temp1 = n_indeterminate,
    Tie_Temp1 = n_correct == 5L & n_incorrect == 5L
  )
})


# 5) Logical robustness analysis: two-sided exact McNemar test
# Remove a pair if either temperature has an indeterminate final score.
logical_robustness <- logical_coded %>%
  dplyr::group_by(Agent, Test) %>%
  dplyr::group_modify(function(data, key) {
    valid <- data %>% dplyr::filter(!is.na(Temp0), !is.na(Temp1))
    n_included <- nrow(valid)
    gain <- sum(valid$Temp0 == 0 & valid$Temp1 == 1)
    loss <- sum(valid$Temp0 == 1 & valid$Temp1 == 0)
    n_discordant <- gain + loss

    # No valid pairs -> no test; valid pairs but no discordance -> p = 1.
    p_value <- if (n_included == 0L) {
      NA_real_
    } else if (n_discordant == 0L) {
      1
    } else {
      stats::binom.test(gain, n_discordant, p = 0.5,
                        alternative = "two.sided")$p.value
    }

    acc0 <- if (n_included > 0L) mean(valid$Temp0) else NA_real_
    acc1 <- if (n_included > 0L) mean(valid$Temp1) else NA_real_

    tibble::tibble(
      N_Included = n_included,
      N_Ties_Removed = sum(data$Tie_Temp1),
      N_Excluded = nrow(data) - n_included,
      N_Indeterminate_Temp0 = sum(is.na(data$Temp0)),
      N_No_Majority_Temp1 = sum(is.na(data$Temp1)),
      N_Indeterminate_Responses_Temp1 = sum(data$N_Indeterminate_Temp1),
      Accuracy_Temp0 = 100 * acc0,
      Accuracy_Temp1 = 100 * acc1,
      Difference_pp = 100 * (acc1 - acc0),
      N_Gained = gain,
      N_Lost = loss,
      McNemar_p = p_value
    )
  }) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(Agent = factor(Agent, levels = paste0("GPT-", model_order))) %>%
  dplyr::arrange(Agent)


# 6) Export both independent analyses to one workbook
# Logical exclusion columns can overlap; N_Excluded counts unique removed pairs.
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

output_file <- file.path(output_dir, "Results_nonsocial_temperature_robustness.xlsx")
openxlsx::write.xlsx(
  list(Math_Temperature_Robustness = math_robustness,
       Logical_Temperature_Robustness = logical_robustness),
  file = output_file,
  overwrite = TRUE
)

print(math_robustness, n = Inf)
print(logical_robustness, n = Inf)
message("Non-social temperature robustness checks completed.")
message("Results saved to: ", output_file)
