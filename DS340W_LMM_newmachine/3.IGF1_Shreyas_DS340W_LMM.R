# IGF-1: acute and chronic linear mixed-effects models
if (!exists("fit.lmm", mode="function") || !exists("df.acute.long.minus"))
  source("1.Functions_Shreyas_DS340W_LMM.R")

igf1.acute.lmm <- fit.lmm(df.acute.long.minus, "igf1", "acute")
save.lmm.results(igf1.acute.lmm, "igf1.acute")

igf1.chronic.lmm <- fit.lmm(df.resting.long.minus, "igf1", "chronic")
save.lmm.results(igf1.chronic.lmm, "igf1.chronic")

message("Completed IGF-1 acute and chronic models.")
