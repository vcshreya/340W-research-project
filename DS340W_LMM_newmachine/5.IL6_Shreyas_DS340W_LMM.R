# IL-6: acute and chronic linear mixed-effects models
if (!exists("fit.lmm", mode="function") || !exists("df.acute.long.minus"))
  source("1.Functions_Shreyas_DS340W_LMM.R")

il6.acute.lmm <- fit.lmm(df.acute.long.minus, "il6", "acute")
save.lmm.results(il6.acute.lmm, "il6.acute")

il6.chronic.lmm <- fit.lmm(df.resting.long.minus, "il6", "chronic")
save.lmm.results(il6.chronic.lmm, "il6.chronic")

message("Completed IL-6 acute and chronic models.")
