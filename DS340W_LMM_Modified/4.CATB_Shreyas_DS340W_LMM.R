# DS 340W NOVEL APPROACH: CATB LINEAR MIXED-EFFECTS REGRESSION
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
catb.acute.lmm <- fit.lmm(df.acute.long.minus, "catb", "acute")
save.lmm.results(catb.acute.lmm, "catb.acute")

# CHRONIC: baseline vs end-of-intervention resting concentration; time x RPE.
catb.chronic.lmm <- fit.lmm(df.resting.long.minus, "catb", "chronic")
save.lmm.results(catb.chronic.lmm, "catb.chronic")

cat("Completed CATB LMM analyses. See Models/, Tables/, Plots/.\n")
