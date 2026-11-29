# One-click analysis for a clean Windows/macOS RStudio installation.
# First run source('setup.R') once (needs internet).
# Open DS340W_LMM_GitHub_Ready.Rproj before running this file.

if (!file.exists("1.Functions_Shreyas_DS340W_LMM.R") ||
    !file.exists(file.path("data", "0.Final.Data.xlsx"))) {
  stop("Open the .Rproj file from the project root before running run_all.R.")
}

start <- Sys.time()
log_file <- file.path("Tables", "run_log.txt")
dir.create("Tables", showWarnings=FALSE, recursive=TRUE)

# Catch failures so recordings never falsely claim all analyses succeeded.
run_script <- function(path) {
  message("\n--- Running ",path," ---")
  tryCatch(source(path, local=.GlobalEnv, echo=FALSE),
           error=function(e) stop("Analysis stopped in ",path,": ", conditionMessage(e), call.=FALSE))
}

run_script("1.Functions_Shreyas_DS340W_LMM.R")
for (script in c("2.BDNF_Shreyas_DS340W_LMM.R",
                 "3.IGF1_Shreyas_DS340W_LMM.R",
                 "4.CATB_Shreyas_DS340W_LMM.R",
                 "5.IL6_Shreyas_DS340W_LMM.R",
                 "6.Correlations_Shreyas_DS340W_LMM.R")) {
  run_script(script)
}

# Verify that actual outputs exist (rather than relying on console messages).
prefixes <- as.vector(outer(c("bdnf","igf1","catb","il6"),c("acute","chronic"),paste,sep="."))
required_outputs <- c(
  unlist(lapply(prefixes, function(p) file.path("Models", paste0(p,".lmm.rds")))),
  unlist(lapply(prefixes, function(p) file.path("Tables", paste0(p,".lmm.coefficients.csv")))),
  unlist(lapply(prefixes, function(p) file.path("Tables", paste0(p,".lmm.contrasts.csv")))),
  unlist(lapply(prefixes, function(p) file.path("Plots", paste0(p,".lmm.responses.pdf")))),
  unlist(lapply(prefixes, function(p) file.path("Plots", paste0(p,".lmm.residuals.pdf")))),
  file.path("Tables", "biomarker_correlations_frequentist.csv"))
not_found <- required_outputs[!file.exists(required_outputs)]
if (length(not_found)) stop("Missing output files:\n", paste(not_found,collapse="\n"))

# Save package/R versions and run metadata for reproducibility.
log <- c("DS 340W LMM run complete",paste("Completed at:", Sys.time()),
         paste("Elapsed minutes:",round(as.numeric(difftime(Sys.time(),start,units="mins")),2)),
         paste("Data SHA256: see DATA_SHA256.txt for original workbook hash"),
         "",capture.output(sessionInfo()),"",
         paste("Output verification: PASSED (",length(required_outputs)," files)",sep=""))
writeLines(log, log_file)
message("\nSUCCESS: 8 LMM models, correlations, tables, and plots generated.")
message("Check Tables/run_log.txt for your R/package versions.")
