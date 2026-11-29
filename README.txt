# Trajectories and Boundaries of Human-Like Social Rationality in AI: Evidence from Nine Successive Versions of ChatGPT

Welcome to the GitHub repository for our research project. This repository contains the data and R scripts used to reproduce the behavioral-alignment analyses, robustness checks, statistical tests, and figures reported in the study. The analysis covers three domains of social rationality (social cues for adaptation, theory-of-mind inference, and moral dilemma choice) and two domains of nonsocial problem-solving (mathematical problem-solving and logical reasoning). Social rationality and mathematical problem-solving were assessed across nine GPT models, from GPT-3.5 through GPT-5.4. Logical reasoning was assessed separately across six available models (GPT-4o, GPT-4.1, GPT-5, GPT-5.1, GPT-5.2, and GPT-5.4).

**Data-use notice:** These files are shared to support transparency and reproduction of the reported analyses. Human benchmark data originate from previously published studies and datasets; users should consult and respect the terms of the original sources. Please contact the authors before reusing any non-public project data for purposes beyond reproducing this study.

## Data

The seven Excel workbooks contain GPT responses or coded outcomes, together with the corresponding human benchmark data where applicable.

**Social rationality:**
- `rawdata_socialcue.xlsx`: Risk decisions involving group size and kinship constituents under positive and negative framing (social cues for adaptation).
- `rawdata_falsebelief.xlsx`: False-belief detection responses and human comparison data.
- `rawdata_irony.xlsx`: Irony detection responses in ironic and non-ironic contexts and human comparison data.
- `rawdata_fauxpas.xlsx`: Faux-pas detection responses and human comparison data.
- `rawdata_moraldilemmas.xlsx`: Moral choices in original, Action–Omission, and Yes–No versions of five dilemmas (moral dilemma choice).

**Mathematical and logical problem-solving:**
- `rawdata_math.xlsx`: Item-level correctness data for AQuA-RAT (254 items) and SAT-MATH (220 items) across nine GPT models, together with the human accuracy benchmarks. The workbook also contains supplementary GPT-4o and GPT-4.1 temperature-robustness responses in the `4o_robustcheck` and `4.1_robustcheck` worksheets.
- `rawdata_logical.xlsx`: Item-level correctness data for 20 ABox consistency items across six GPT models, together with the human accuracy benchmark. Scores are coded as 1 (correct), 0 (incorrect), or NA (indeterminate, corresponding to “I don't know”). The `human` worksheet contains the aggregate human accuracy used in the analysis; `human_items` contains participant-level item scores and accuracies, and `item_key` provides the correct answers. The `coding_overall` and `summary` worksheets provide supporting coding and accuracy summaries. Supplementary GPT-4o and GPT-4.1 responses are stored in `4o_robustcheck` and `4.1_robustcheck`.

**Human benchmark sources:**
- Social cues for adaptation: previously collected in-person human experiments compiled in Xiao and Wang (2025).
- Theory-of-mind inference: human theory-of-mind data from Strachan et al. (2024).
- Moral dilemma choice: human responses from Study 2 of Cheung et al. (2025).
- Mathematical problem-solving: published aggregate human accuracy benchmarks from AGIEval (Zhong et al., 2024): 85% for AQuA-RAT and 66% for SAT-MATH. These benchmarks are not newly collected item-level human responses.
- Logical reasoning: human data from Fokkens and Engström (2026; data DOI: 10.5878/5739-da47). The human benchmark (88.35%) is the mean of individual accuracies across 84 participants, excluding “I don't know” responses within each participant.

## Scripts

The eight R scripts below correspond to the repository filenames.

- `DataAnalysis&Viso_adaptiveCue.R`  
  Calculates condition-level risk-averse choice proportions; alignment with empirical human behavior and the uniformly risk-averse reference; framing effects and framing invariance; cue-sensitivity slopes; baseline-alignment differences; developmental trends; bootstrap results; and visualizations.

- `DataAnalysis&Viso_socialInference.R`  
  Calculates scenario-level accuracy and alignment in theory-of-mind inference tasks (false belief, irony, and faux pas), including ironic and non-ironic contexts. It evaluates human-baseline alignment, perfect-detection alignment, their differences, bootstrap results, developmental trends, and visualizations.

- `DataAnalysis&Viso_normative.R`  
  Calculates utilitarian-choice proportions for the original moral dilemmas and contextual reformulations. It evaluates alignment with human and uniformly utilitarian references, Action–Omission and Yes–No reformulation effects, context invariance, alignment differences, bootstrap results, developmental trends, and visualizations.

- `DataAnalysis&Viso_MathLogical.R`  
  Reads `rawdata_math.xlsx` and `rawdata_logical.xlsx` and independently analyzes mathematical problem-solving across nine GPT models and logical reasoning across six GPT models. It calculates accuracy, human-baseline alignment, perfect-accuracy alignment (labeled `Deterministic baseline` in the result workbooks), alignment differences, Spearman trends, and Bayes factors for initially nonsignificant trends, with Holm correction for mathematical test-specific comparisons. Overall mathematical alignment equally weights AQuA-RAT and SAT-MATH; logical reasoning is not combined with mathematical problem-solving. For GPT-3.5 through GPT-4.1, where available, each item is scored from one response at temperature 0. For GPT-5 and later models, each item is evaluated 10 times at temperature 1. Mathematical items are coded by majority vote, excluding 5–5 ties and incomplete sets of ten responses. For logical reasoning, indeterminate responses are treated as missing; at least six correct or six incorrect responses out of ten are required to assign a final item score, and items without a strict majority are excluded. Indeterminate single responses are also excluded. The script exports separate mathematical and logical result workbooks and generates the combined four-panel Figure 5.

- `DataAnalysis&Viso_socialRat.R`  
  Integrates social cues for adaptation, theory-of-mind inference, and moral dilemma choice with equal domain weights. Analyses include overall human-baseline alignment, overall task-specific extremeness alignment (uniform risk aversion, perfect detection, and uniform utilitarian responding), the model-wise extremeness-minus-human alignment difference, and leave-one-domain-out robustness checks for both reference types. It also combines domain-level human-alignment bootstrap outputs and produces the overall dual-reference trajectory and nine-model domain-profile figure. The source bootstrap data support the overall human-alignment confidence interval; no extremeness-alignment or overall-gap confidence interval is imputed from those human-only bootstrap results.

- `DataAnalysis&Viso_social_vs_nonSocial.R`  
  Compares human-baseline alignment between overall social rationality and mathematical problem-solving across nine models, and between overall social rationality and logical reasoning across six common models. It calculates social-minus-nonsocial alignment differences and tests their developmental trends separately. Supplementary comparisons with AQuA-RAT and SAT-MATH are Holm-adjusted. The six-model comparison matches models by name and indexes them consecutively in release order. The script exports both comparisons and generates the two-panel Figure 6. Cross-domain extremeness-alignment comparisons are not part of the reported analysis.

- `Temperature_RobustnessCheck.R`  
  Robustness check: compares GPT-4o and GPT-4.1 performance on the same AQuA-RAT, SAT-MATH, and logical reasoning items under the original temperature-0, single-response setting and a temperature-1, 10-response majority-vote setting. For mathematical tests, items with a 5–5 tie in the repeated-response condition are excluded from both paired conditions. For logical reasoning, at least six correct or six incorrect responses are required in the repeated-response condition; item pairs with an indeterminate final score in either condition are excluded. Two-sided exact McNemar tests (exact binomial tests of discordant item pairs) assess differences in item-level correctness. The script reports paired accuracies, percentage-point differences, exclusions, discordant-pair counts, and test results in separate mathematical and logical worksheets within one workbook.

- `PermutationTest.R`  
  Robustness check: evaluates initially significant monotonic trends in the nine-model analyses using exact two-sided permutation tests over all 9! (362,880) permutations of the model scores. For comparisons involving Holm correction, it recomputes permutation-based adjusted p-values using the complete corresponding test families, including initially nonsignificant members. It also conducts a separate exact test of the perfect-accuracy-minus-human-baseline alignment difference in logical reasoning over all 6! (720) permutations, without multiplicity correction. Tied scores are assigned average ranks. The script exports the originally significant nine-model results, an all-trends audit for the registered nine-model analyses, and the separate six-model result. It checks whether correlations recomputed from exported Excel values match the original statistics and flags precision discrepancies where applicable. The supplementary permutation-distribution figure (Fig. S1) displays only the originally significant nine-model trends; the six-model logical reasoning result is reported in the Excel workbook and is not plotted.

## Output Files

Generated results are saved in the `Outputs/` directory. Principal outputs include:

**Statistical results:**
- `Results_socialcue.xlsx`: Social-cue alignment, framing, sensitivity, and bootstrap analyses.
- `Results_ToM.xlsx`: Theory-of-mind inference alignment and bootstrap analyses.
- `Results_moral.xlsx`: Moral dilemma choice alignment, reformulation, and bootstrap analyses.
- `Results_math.xlsx`: Mathematical benchmark alignment, developmental trends, and baseline-alignment differences.
- `Results_logical.xlsx`: Human reference accuracy, item coding, model accuracy, dual-reference alignment, developmental trends, and baseline-alignment differences for logical reasoning.
- `Results_SocialRat.xlsx`: Overall social-rationality human and extremeness alignment, their difference, leave-one-domain-out robustness, and supporting scores.
- `Results_social_vs_nonsocial.xlsx`: Separate social-minus-mathematical and social-minus-logical human-baseline alignment differences and trend analyses, including test-specific mathematical comparisons.
- `Results_nonsocial_temperature_robustness.xlsx`: Temperature robustness and exact McNemar results for GPT-4o and GPT-4.1 (`Math_Temperature_Robustness` and `Logical_Temperature_Robustness`).
- `Results_Permutation.xlsx`: Exact permutation results (`Significant_Trends` and `All_Trend_Audit` for nine-model analyses; `Logical_Baseline_Gap` for the separate six-model test).

**Figures:**
- `viso_socialcue_complete.pdf` (Fig. 2)
- `viso_ToM_complete.pdf` (Fig. 3)
- `viso_moral_complete.pdf` (Fig. 4)
- `viso_MathLogical.pdf` (Fig. 5: overall mathematics, AQuA-RAT, SAT-MATH, and logical reasoning)
- `viso_social_rationality.pdf` (Fig. 1)
- `viso_social_vs_nonsocial.pdf` (Fig. 6: social versus mathematical problem-solving and social versus logical reasoning)
- `viso_Permutation.pdf` (Fig. S1)

The manuscript figures may have received additional formatting in Adobe Illustrator. In Figures 5 and 6, fitted linear lines are descriptive visualizations of trends that were significant in the initial Spearman analyses (Holm-adjusted where applicable); the permutation tests are reported separately. Item-bootstrap confidence intervals are not calculated for mathematical problem-solving, logical reasoning, or the social-versus-nonsocial comparisons.

## Usage

1. Place the seven data workbooks and eight R scripts in the same directory. Use the canonical script filenames listed above. In RStudio, the scripts attempt to use the active script's directory as the working directory; otherwise, set the working directory manually to the project folder.
2. Run the four domain/benchmark scripts in any order: `DataAnalysis&Viso_adaptiveCue.R`, `DataAnalysis&Viso_socialInference.R`, `DataAnalysis&Viso_normative.R`, and `DataAnalysis&Viso_MathLogical.R`. These generate the source results in `Outputs/`, including the domain-level `Bootstrap_alignment` worksheets needed for the integrated social-rationality bootstrap and the separate `Results_math.xlsx` and `Results_logical.xlsx` workbooks.
3. Run `DataAnalysis&Viso_socialRat.R` once `Results_socialcue.xlsx`, `Results_ToM.xlsx`, and `Results_moral.xlsx` are available. It generates `Results_SocialRat.xlsx` and `viso_social_rationality.pdf`.
4. Run `DataAnalysis&Viso_social_vs_nonSocial.R` once `Results_SocialRat.xlsx`, `Results_math.xlsx`, and `Results_logical.xlsx` are available. It performs the two independent cross-domain human-baseline alignment comparisons.
5. Run `Temperature_RobustnessCheck.R` using `rawdata_math.xlsx` and `rawdata_logical.xlsx`. Both workbooks must contain the original `4o` and `4.1` worksheets and the supplementary `4o_robustcheck` and `4.1_robustcheck` worksheets. This analysis is independent of the other analysis scripts and creates `Outputs/` if needed.
6. Run `PermutationTest.R` after the seven upstream result workbooks (`Results_socialcue.xlsx`, `Results_ToM.xlsx`, `Results_moral.xlsx`, `Results_math.xlsx`, `Results_logical.xlsx`, `Results_SocialRat.xlsx`, and `Results_social_vs_nonsocial.xlsx`) have been generated. Inspect the `RhoMatches` and `NeedsFullPrecisionData` audit columns for the nine-model results and `RhoMatches` for the separate logical reasoning result before treating a permutation result as verified. The temperature-robustness workbook is not required for this script.

## Software Requirements

- R version 4.6.0 (as reported in the manuscript).
- R packages: `tidyr`, `dplyr`, `readxl`, `purrr`, `stringr`, `ggplot2`, `patchwork`, `openxlsx`, `BayesFactor`, `scales`, and `tibble`.
- RStudio is recommended for automatic working-directory detection; install `rstudioapi` for this convenience. Without RStudio, set the working directory manually.

## Updated November 29, 2026、
