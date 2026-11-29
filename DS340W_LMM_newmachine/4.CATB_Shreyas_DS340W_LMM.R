# CatB: acute and chronic linear mixed-effects models
if (!exists("fit.lmm", mode="function") || !exists("df.acute.long.minus"))
  source("1.Functions_Shreyas_DS340W_LMM.R")

catb.acute.lmm <- fit.lmm(df.acute.long.minus, "catb", "acute")
save.lmm.results(catb.acute.lmm, "catb.acute")

catb.chronic.lmm <- fit.lmm(df.resting.long.minus, "catb", "chronic")
save.lmm.results(catb.chronic.lmm, "catb.chronic")

message("Completed CatB acute and chronic models.")
