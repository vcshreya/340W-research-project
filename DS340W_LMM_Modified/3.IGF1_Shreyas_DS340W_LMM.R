# DS 340W NOVEL APPROACH: IGF1 LINEAR MIXED-EFFECTS REGRESSION
# Original study: Effect of Proximity to Failure in Resistance Training on
# Circulating Levels of Neuroprotective Biomarkers
# Run 1.Functions_Shreyas_DS340W_LMM.R first or source it here.
# The original Bayesian code has been replaced with frequentist models.
# The study's RPE 7-9+ exclusion and acute/chronic definitions are preserved.

if (!exists("fit.lmm") || !exists("df.acute.long.minus")) {
  source("1.Functions_Shreyas_DS340W_LMM.R")
}
for (pkg in c("lmerTest","ggplot2","emmeans")) {
  if (!requireNamespace(pkg,quietly=TRUE))
    stop("Required package missing: ",pkg,". Install with install.packages('",pkg,"')")
}

# ACUTE: Week 1/7 x before/after session x mean RPE, with participant random intercept.
igf1.acute.lmm <- fit.lmm(df.acute.long.minus, "igf1", "acute")
save.lmm.results(igf1.acute.lmm, "igf1.acute")

# CHRONIC: baseline vs end-of-intervention resting concentration; time x RPE.
igf1.chronic.lmm <- fit.lmm(df.resting.long.minus, "igf1", "chronic")
save.lmm.results(igf1.chronic.lmm, "igf1.chronic")

cat("Completed IGF1 LMM analyses. See Models/, Tables/, Plots/.\n")
