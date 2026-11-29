# BDNF: acute and chronic linear mixed-effects models
if (!exists("fit.lmm", mode="function") || !exists("df.acute.long.minus"))
  source("1.Functions_Shreyas_DS340W_LMM.R")

bdnf.acute.lmm <- fit.lmm(df.acute.long.minus, "bdnf", "acute")
save.lmm.results(bdnf.acute.lmm, "bdnf.acute")

bdnf.chronic.lmm <- fit.lmm(df.resting.long.minus, "bdnf", "chronic")
save.lmm.results(bdnf.chronic.lmm, "bdnf.chronic")

message("Completed BDNF acute and chronic models.")
