DS 340W — LINEAR MIXED-EFFECTS NOVEL ANALYSIS

CONTENTS
 data/0.Final.Data.xlsx : unchanged uploaded workbook
 1.Functions_Shreyas_DS340W_LMM.R : existing data preparation and retained original helpers, plus new LMM helpers
 2-5 : one LMM script each for BDNF, IGF-1, CatB, IL-6
 6.Correlations_Shreyas_DS340W_LMM.R : frequentist supporting correlations

RUNNING IN RSTUDIO
 1. Unzip, open the extracted folder as your working directory (setwd if necessary).
 2. Install packages once:
    install.packages(c("readxl","dplyr","tidyr","lmerTest","lme4","emmeans","ggplot2"))
 3. Run: source("1.Functions_Shreyas_DS340W_LMM.R")
 4. Run scripts 2, 3, 4, 5, and 6 in order (each can also source functions automatically).
 5. Review Models/*.rds, Tables/*.csv and *.txt, and Plots/*.pdf.

METHODOLOGY
 Baseline data: excludes the 'RPE 7-9+' condition, matching the original scripts.
 Technical duplicate assay wells: averaged before modeling (one observation per participant x visit).
 Acute model: biomarker ~ week * session * centered_RPE + (1 | participant)
 Chronic model: biomarker ~ time + time:centered_RPE + (1 | participant)
 Models: linear mixed-effects regression fitted by REML, participant random intercept.
 Tables: raw-scale coefficients, Wald 95% CIs, sequential ANOVA, contrasts and diagnostic messages.
 Correlations: participant-level Pearson correlations with 95% confidence intervals.

IMPORTANT INTERPRETATION
 * This is not the same likelihood/prior or uncertainty procedure as the original Bayesian analysis.
 * A random-intercept model is a parsimonious alternative to the Bayesian random-slope model.
 * RPE is continuous; group labels are not independent fixed-effect predictors.
 * Chronic model matches the original 'time + time:RPE' specification; RPE main effect is not separately fitted.
 * The actual R scripts have NOT been executed in this environment (R interpreter unavailable).
 * Check residual assumptions, singularity, convergence and missing data in RStudio before reporting findings.
 * No results or statistical significance have been asserted or fabricated.
