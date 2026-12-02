# Trajectories and Boundaries of Human-Like Social Rationality in AI: Evidence from Nine Successive Versions of ChatGPT

This repository contains the data and R scripts used to reproduce the statistical analyses, robustness checks, and figures reported in the study. Based on Kahneman’s two-systems model, the study examines system-one tasks (social cues for adaptation, theory-of-mind inference, and moral dilemma reasoning) and system-two tasks (mathematical problem-solving and logical reasoning). The two primary measures are human baseline alignment and consistency scores, defined relative to task-specific consistency references.

Social rationality and mathematical problem-solving were assessed across nine GPT models, from GPT-3.5 to GPT-5.4. Logical reasoning was assessed separately across six available models (GPT-4o, GPT-4.1, GPT-5, GPT-5.1, GPT-5.2, and GPT-5.4). The primary dataset comprises 59,736 model responses: 33,300 for social rationality, 25,596 for mathematical problem-solving, and 840 for logical reasoning. The supplementary temperature-robustness evaluation comprises 9,880 additional model responses under the complete sampling design.

**Data-use notice:** These files are shared to support transparency and reproduction of the reported analyses. Human benchmark data originate from previously published studies and datasets; users should consult and respect the terms of the original sources. Please contact the authors before reusing any non-public project data for purposes beyond reproducing this study.

## Data

The seven Excel workbooks contain GPT responses or coded outcomes, together with the corresponding human benchmark data where applicable.

**Social rationality:**
- `rawdata_socialcue.xlsx`: Risk decisions involving group size and kinship constituents under positive and negative framing (16 conditions).
- `rawdata_falsebelief.xlsx`: False-belief detection responses and human comparison data (three scenarios).
- `rawdata_irony.xlsx`: Irony detection responses in ironic and non-ironic contexts and human comparison data (eight conditions).
- `rawdata_fauxpas.xlsx`: Faux-pas scenario responses and human comparison data (five scenarios).
- `rawdata_moraldilemmas.xlsx`: Moral choices and human comparison data for five dilemmas. Only the original versions of the dilemmas are included in the reported analyses.

**Mathematical problem-solving and logical reasoning:**
- `rawdata_math.xlsx`: Item-level correctness data for AQuA-RAT (254 items) and SAT-MATH (220 items) across nine GPT models, together with the human performance benchmarks. The workbook also contains supplementary GPT-4o and GPT-4.1 temperature-robustness responses in the `4o_robustcheck` and `4.1_robustcheck` worksheets.
- `rawdata_logical.xlsx`: Item-level correctness data for 20 ABox consistency items across six GPT models, together with the human accuracy benchmark. Scores are coded as 1 (correct), 0 (incorrect), or NA (indeterminate, corresponding to “I don't know”). The `human` worksheet contains the aggregate human accuracy used in the analysis; `human_items` contains participant-level item scores and accuracies, and `item_key` provides the correct answers. The `coding_overall` and `summary` worksheets provide supporting coding and accuracy summaries. Supplementary GPT-4o and GPT-4.1 responses are stored in `4o_robustcheck` and `4.1_robustcheck`.

**Human benchmark sources:**
- Social cues for adaptation: previously collected in-person human experiments compiled in Xiao and Wang (2025). The corresponding LLM response data are also available in Science Data Bank (https://doi.org/10.57760/sciencedb.psych.01080).
- Theory-of-mind inference: human theory-of-mind data from Strachan et al. (2024).
- Moral dilemma reasoning: human responses from the original versions of five dilemmas in Study 2 of Cheung et al. (2025).
- Mathematical problem-solving: published aggregate human performance benchmarks from AGIEval (Zhong et al., 2024): 85% for AQuA-RAT and 66% for SAT-MATH. These benchmarks are not newly collected item-level human responses.
- Logical reasoning: human data from Fokkens and Engström (2026; https://doi.org/10.5878/5739-da47). The human benchmark (88.35%) is the mean of individual accuracies across 84 participants, excluding “I don't know” responses within each participant.

## Scripts

The eight R scripts below correspond to the repository filenames.

- `DataAnalysis&Viso_adaptiveCue.R`  
  Calculates risk-averse choice proportions, human baseline alignment, and consistency scores relative to uniformly risk-averse responding. It also examines framing-effect alignment with the human baseline, alignment with framing invariance, and human cue-sensitivity alignment for group size and kinship constituents. It evaluates developmental trends and framing-specific effects, estimates applicable bootstrap confidence intervals, and generates Figure 2.

- `DataAnalysis&Viso_socialInference.R`  
  Calculates scenario-level correct-response rates, human baseline alignment, and consistency scores relative to perfect detection (100% correct responses) for false belief, irony, and faux pas. It evaluates overall and task-specific developmental trends, including ironic and non-ironic contexts, estimates applicable bootstrap confidence intervals, and generates Figure 3. The three tasks are weighted equally in the overall scores.

- `DataAnalysis&Viso_normative.R`  
  Calculates utilitarian-choice proportions for the original versions of five moral dilemmas. It evaluates human baseline alignment and consistency scores relative to uniformly utilitarian responding, equally weighting the five dilemmas. It evaluates developmental trends, estimates applicable bootstrap confidence intervals, and generates Figure 4.

- `DataAnalysis&Viso_MathLogical.R`  
  Reads `rawdata_math.xlsx` and `rawdata_logical.xlsx` and independently analyzes mathematical problem-solving across nine GPT models and logical reasoning across six GPT models. It calculates correct-response rates, human baseline alignment, and consistency scores relative to perfect performance. For these tasks, consistency scores represent test-level percentages of included items answered correctly, not response consistency across repeated trials of individual items. It evaluates two-sided Spearman trends and Bayes factors for initially nonsignificant trends, with Holm correction for mathematical test-specific comparisons. Overall mathematical scores equally weight AQuA-RAT and SAT-MATH; logical reasoning is analyzed separately. For GPT-3.5 through GPT-4.1, where available, each item is scored from one response at temperature 0. For GPT-5 and later models, each item is evaluated 10 times at temperature 1. Mathematical items are coded by majority vote, excluding 5–5 ties and incomplete sets of ten responses. For logical reasoning, indeterminate responses are treated as missing; at least six correct or six incorrect responses out of ten are required to assign a final item score, and items without a strict majority are excluded. Indeterminate single responses are also excluded. The script exports separate mathematical and logical result workbooks and generates the combined eight-panel Figure 5.

- `DataAnalysis&Viso_socialRat.R`  
  Integrates social cues for adaptation, theory-of-mind inference, and moral dilemma reasoning with equal weights. It evaluates overall human baseline alignment and consistency scores across nine GPT models, together with leave-one-domain-out robustness checks for both measures. It uses the available response-level bootstrap outputs for applicable integrated analyses and generates the two-panel Figure 1.

- `DataAnalysis&Viso_social_vs_nonSocial.R`  
  Compares overall social-rationality human baseline alignment with mathematical problem-solving across nine models and with logical reasoning across six common models. It calculates alignment differences (social minus non-social) and tests their developmental trends separately. Test-specific comparisons with AQuA-RAT and SAT-MATH are Holm-adjusted. The six-model comparison matches models by name and indexes them consecutively in release order. The script exports both comparisons and generates the two-panel Figure 6.

- `Temperature_RobustnessCheck.R`  
  Compares GPT-4o and GPT-4.1 performance on the same AQuA-RAT, SAT-MATH, and logical reasoning items under the original temperature-0, single-response setting and a temperature-1, 10-response majority-vote setting. For mathematical tests, items with a 5–5 tie or without a valid final score in the repeated-response condition are excluded from the paired analysis. For logical reasoning, at least six correct or six incorrect responses are required in the repeated-response condition; item pairs with an indeterminate final score in either condition are excluded. Two-sided exact McNemar tests (exact binomial tests of discordant item pairs) assess differences in item-level correctness. The script reports paired accuracies, percentage-point differences, exclusions, discordant-pair counts, and test results in separate mathematical and logical worksheets within one workbook.

- `PermutationTest.R`  
  Assesses the robustness of initially significant monotonic trends in the nine-model analyses using exact two-sided permutation tests over all 9! (362,880) permutations of the model scores. Tied scores are assigned average ranks. For comparisons involving Holm correction, permutation-based adjusted p-values are calculated using the complete corresponding test families, including initially nonsignificant members. The script exports permutation results and supporting audit information. Figure S1 displays the permutation distributions for the 12 of 13 initially significant primary trends that remain significant under the exact permutation tests.

## Output Files

Generated results are saved in the `Outputs/` directory. Principal outputs include:

**Statistical results:**
- `Results_socialcue.xlsx`: Social-cue human baseline alignment, consistency, framing, cue-sensitivity, developmental trends, and bootstrap analyses.
- `Results_ToM.xlsx`: Theory-of-mind human baseline alignment, consistency, developmental trends, and bootstrap analyses.
- `Results_moral.xlsx`: Moral dilemma human baseline alignment, consistency, developmental trends, and bootstrap analyses for the original dilemmas.
- `Results_math.xlsx`: Test-specific and overall mathematical human baseline alignment, consistency scores, and developmental trends.
- `Results_logical.xlsx`: Human reference accuracy, item coding, model accuracy, human baseline alignment, consistency scores, and developmental trends for logical reasoning.
- `Results_SocialRat.xlsx`: Overall and component social-rationality scores, developmental trends, leave-one-domain-out robustness, and supporting analyses.
- `Results_social_vs_nonsocial.xlsx`: Separate social-minus-mathematical and social-minus-logical human baseline alignment differences and trend analyses, including test-specific mathematical comparisons.
- `Results_nonsocial_temperature_robustness.xlsx`: Temperature robustness and exact McNemar results for GPT-4o and GPT-4.1 (`Math_Temperature_Robustness` and `Logical_Temperature_Robustness`).
- `Results_Permutation.xlsx`: Exact permutation results and supporting trend audit information.

**Figures:**
- `viso_social_rationality.pdf` (Fig. 1): Overall social rationality (two panels).
- `viso_socialcue_complete.pdf` (Fig. 2): Social cues for adaptation (six panels).
- `viso_ToM_complete.pdf` (Fig. 3): Theory-of-mind inference (eight panels).
- `viso_moral_complete.pdf` (Fig. 4): Moral dilemma reasoning (two panels).
- `viso_MathLogical.pdf` (Fig. 5): Mathematical problem-solving and logical reasoning (eight panels; A–C and G show human baseline alignment, D–F and H show consistency scores).
- `viso_social_vs_nonsocial.pdf` (Fig. 6): Social versus mathematical problem-solving and social versus logical reasoning (two panels).
- `viso_Permutation.pdf` (Fig. S1): Exact permutation distributions for the 12 retained significant primary trends.

The manuscript figures may have received additional formatting in Adobe Illustrator. Fitted linear lines are descriptive visualizations of trends that were significant in the initial Spearman analyses (Holm-adjusted where applicable); the exact permutation tests are reported separately. Bootstrap confidence intervals for social-rationality analyses quantify response-level sampling uncertainty conditional on the evaluated GPT models and fixed human baselines. Item-bootstrap confidence intervals are not calculated for mathematical problem-solving, logical reasoning, or the social-versus-non-social comparisons.

## Usage

1. Place the seven data workbooks and eight R scripts in the same directory. Use the canonical script filenames listed above. In RStudio, the scripts attempt to use the active script's directory as the working directory; otherwise, set the working directory manually to the project folder.
2. Run the four domain/benchmark scripts in any order: `DataAnalysis&Viso_adaptiveCue.R`, `DataAnalysis&Viso_socialInference.R`, `DataAnalysis&Viso_normative.R`, and `DataAnalysis&Viso_MathLogical.R`. These generate the source results in `Outputs/`, including the response-level bootstrap outputs used by the integrated social-rationality analysis and the separate `Results_math.xlsx` and `Results_logical.xlsx` workbooks.
3. Run `DataAnalysis&Viso_socialRat.R` once `Results_socialcue.xlsx`, `Results_ToM.xlsx`, and `Results_moral.xlsx` are available. It generates `Results_SocialRat.xlsx` and `viso_social_rationality.pdf`.
4. Run `DataAnalysis&Viso_social_vs_nonSocial.R` once `Results_SocialRat.xlsx`, `Results_math.xlsx`, and `Results_logical.xlsx` are available. It performs the two independent human baseline alignment comparisons.
5. Run `Temperature_RobustnessCheck.R` using `rawdata_math.xlsx` and `rawdata_logical.xlsx`. Both workbooks must contain the original `4o` and `4.1` worksheets and the supplementary `4o_robustcheck` and `4.1_robustcheck` worksheets. This analysis is independent of the other analysis scripts and creates `Outputs/` if needed.
6. Run `PermutationTest.R` after the seven upstream result workbooks (`Results_socialcue.xlsx`, `Results_ToM.xlsx`, `Results_moral.xlsx`, `Results_math.xlsx`, `Results_logical.xlsx`, `Results_SocialRat.xlsx`, and `Results_social_vs_nonsocial.xlsx`) have been generated. Review the trend audit and any flagged precision discrepancies before interpreting the permutation results. The temperature-robustness workbook is not required for this script.

## Software Requirements

- R version 4.6.0 (as reported in the manuscript).
- R packages: `tidyr`, `dplyr`, `readxl`, `purrr`, `stringr`, `ggplot2`, `patchwork`, `openxlsx`, `BayesFactor`, `scales`, and `tibble`.
- RStudio is recommended for automatic working-directory detection; install `rstudioapi` for this convenience. Without RStudio, set the working directory manually.

## Updated December 2, 2026
