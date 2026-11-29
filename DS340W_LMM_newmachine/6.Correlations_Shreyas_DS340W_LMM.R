# DS 340W NOVEL APPROACH: FREQUENTIST BIOMARKER CORRELATIONS
# This is a supporting analysis (not an LMM). It replaces the original
# Bayesian correlations with Pearson r, confidence intervals, and p-values.
# Correlations are computed across participants, never duplicate assay wells.
if (!exists("df.acute.long.minus")) source("1.Functions_Shreyas_DS340W_LMM.R")
for (pkg in c("dplyr","tidyr","ggplot2"))
  if (!requireNamespace(pkg, quietly=TRUE)) stop("Install package: ",pkg)

markers <- c("bdnf","igf1","catb","il6")
# Average technical duplicate wells within participant x week x session.
a <- df.acute.long.minus |>
  dplyr::group_by(id, week, session) |>
  dplyr::summarise(dplyr::across(dplyr::all_of(markers),~mean(.x,na.rm=TRUE)),.groups="drop") |>
  tidyr::pivot_wider(id_cols=c(id,week),names_from=session,values_from=dplyr::all_of(markers), names_sep="_")
for (m in markers) a[[m]] <- a[[paste0(m,"_1")]] - a[[paste0(m,"_0")]]
a <- a |>
  dplyr::group_by(id) |>
  dplyr::summarise(dplyr::across(dplyr::all_of(markers),~mean(.x,na.rm=TRUE)),.groups="drop")
# Average technical wells within participant x resting time.
r <- df.resting.long.minus |>
  dplyr::group_by(id,time) |>
  dplyr::summarise(dplyr::across(dplyr::all_of(markers),~mean(.x,na.rm=TRUE)),.groups="drop") |>
  tidyr::pivot_wider(id_cols=id,names_from=time,values_from=dplyr::all_of(markers),names_sep="_")
for (m in markers) r[[m]] <- r[[paste0(m,"_1")]] - r[[paste0(m,"_0")]]

correlations <- function(data,analysis) {
  pairs <- utils::combn(markers,2,simplify=FALSE)
  do.call(rbind,lapply(pairs,function(pair) {
    x <- data[[pair[1]]]; y <- data[[pair[2]]]
    keep <- is.finite(x) & is.finite(y)
    if (sum(keep)<4L || sd(x[keep])==0 || sd(y[keep])==0) return(NULL)
    fit <- cor.test(x[keep],y[keep],method="pearson")
    data.frame(Analysis=analysis,Marker1=pair[1],Marker2=pair[2],
      N=sum(keep),Pearson_r=unname(fit$estimate),
      CI_lower=fit$conf.int[1],CI_upper=fit$conf.int[2],p_value=fit$p.value)
  }))
}
results <- rbind(correlations(a,"Acute"),correlations(r,"Chronic"))
dir.create("Tables",showWarnings=FALSE,recursive=TRUE)
write.csv(results,"Tables/biomarker_correlations_frequentist.csv",row.names=FALSE)
print(results)
cat("Saved frequentist correlation results to Tables/.\n")
