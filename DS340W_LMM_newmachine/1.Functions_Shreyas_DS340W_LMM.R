# DS 340W: Cross-platform linear mixed-effects reanalysis
# Run from the RStudio project root. No Mac/Windows-specific file paths.
# Requires R >= 4.2 and packages installed with setup.R.

required <- c("readxl", "dplyr", "tidyr", "lme4", "lmerTest", "emmeans", "ggplot2")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Missing R packages: ", paste(missing, collapse=", "),
                         ". Run source('setup.R') first.")
if (!file.exists(file.path("data", "0.Final.Data.xlsx"))) {
  stop("Dataset missing: data/0.Final.Data.xlsx. Open DS340W_LMM_GitHub_Ready.Rproj from extracted project root.")
}
for (folder in c("Models", "Plots", "Tables", "RData"))
  dir.create(folder, showWarnings=FALSE, recursive=TRUE)

# Match the parent study's exclusion of the RPE 7-9+ condition.
df.acute.long <- readxl::read_excel(file.path("data", "0.Final.Data.xlsx"), sheet="Acute Long")
df.resting.long <- readxl::read_excel(file.path("data", "0.Final.Data.xlsx"), sheet="Resting Long")
df.acute.long.minus <- dplyr::filter(df.acute.long, .data$condition.rpe != "RPE 7-9+")
df.resting.long.minus <- dplyr::filter(df.resting.long, .data$condition.rpe != "RPE 7-9+")

# The same blood sample appears in multiple assay wells; average technical
# replicates within each participant and biological measurement time.
prepare.lmm.data <- function(data.frame, marker, analysis) {
  if (!analysis %in% c("acute", "chronic")) stop("Analysis must be acute or chronic.")
  needed <- c("id", "avg.rpe", marker,
              if (analysis == "acute") c("week", "session") else "time")
  if (!all(needed %in% names(data.frame)))
    stop("Missing columns: ", paste(setdiff(needed, names(data.frame)), collapse=", "))
  d <- data.frame[, needed, drop=FALSE]
  d <- d[stats::complete.cases(d), , drop=FALSE]
  d$id <- factor(d$id)
  keys <- if (analysis == "acute") c("id", "week", "session") else c("id", "time")
  d <- dplyr::group_by(d, dplyr::across(dplyr::all_of(keys)))
  d <- dplyr::summarise(d,
    biomarker=mean(.data[[marker]], na.rm=TRUE),
    avg.rpe=mean(.data$avg.rpe, na.rm=TRUE), .groups="drop")
  d$id <- droplevels(factor(d$id))
  d$rpe.centered <- d$avg.rpe - mean(d$avg.rpe)
  if (analysis == "acute") {
    d$week <- as.numeric(d$week)
    d$session <- as.numeric(d$session)
    if (!all(d$week %in% 0:1) || !all(d$session %in% 0:1))
      stop("Unexpected week/session coding; expected 0/1.")
  } else {
    d$time <- as.numeric(d$time)
    if (!all(d$time %in% 0:1)) stop("Unexpected time coding; expected 0/1.")
  }
  if (!nrow(d) || any(!is.finite(d$biomarker)) || any(!is.finite(d$rpe.centered)))
    stop("No usable finite biomarker and RPE observations for ", marker, " ", analysis)
  d
}

fit.lmm <- function(data.frame, marker, analysis) {
  d <- prepare.lmm.data(data.frame, marker, analysis)
  if (nlevels(d$id) < 3L) stop("Too few participants for mixed-effects modeling.")
  fixed <- if (analysis == "acute")
    biomarker ~ week * session * rpe.centered + (1 | id)
  else biomarker ~ time + time:rpe.centered + (1 | id)
  model <- lmerTest::lmer(fixed, data=d, REML=TRUE,
    control=lme4::lmerControl(optimizer="bobyqa", optCtrl=list(maxfun=100000)))
  list(model=model, data=d, marker=marker, analysis=analysis,
       n_participants=nlevels(d$id), n_measurements=nrow(d),
       singular=lme4::isSingular(model, tol=1e-4))
}

# Uses Satterthwaite degrees of freedom explicitly, irrespective of whether
# optional pbkrtest happens to be installed on the lab machine.
# All scientific model formulas are preserved from the earlier LMM version.
save.lmm.results <- function(fit, prefix) {
  model <- fit$model
  saveRDS(fit, file.path("Models", paste0(prefix, ".lmm.rds")))
  coefficient.table <- as.data.frame(coef(summary(model)))
  coefficient.table$Term <- rownames(coefficient.table)
  rownames(coefficient.table) <- NULL
  bounds <- suppressMessages(stats::confint(model, parm="beta_", method="Wald"))
  coefficient.table$CI.lower <- bounds[coefficient.table$Term, 1]
  coefficient.table$CI.upper <- bounds[coefficient.table$Term, 2]
  coefficient.table <- coefficient.table[, c("Term", setdiff(names(coefficient.table), "Term"))]
  utils::write.csv(coefficient.table, file.path("Tables",paste0(prefix,".lmm.coefficients.csv")), row.names=FALSE)

  # Sequential tests, identical to the original adapted workflow; these
  # are order-dependent in the presence of interactions.
  anova.table <- as.data.frame(stats::anova(model, type=1))
  anova.table$Term <- rownames(anova.table)
  utils::write.csv(anova.table, file.path("Tables",paste0(prefix,".lmm.anova.csv")), row.names=FALSE)

  diagnostic.path <- file.path("Tables",paste0(prefix,".lmm.diagnostics.txt"))
  out <- c(paste("Marker:", fit$marker), paste("Analysis:",fit$analysis),
           paste("Participants:",fit$n_participants),
           paste("Biological timepoint observations:",fit$n_measurements),
           paste("Singular fit:",fit$singular),
           "", capture.output(summary(model)), "", "Random effects:",
           capture.output(print(lme4::VarCorr(model))), "", "Convergence messages:",
           capture.output(print(model@optinfo$conv$lme4$messages)))
  writeLines(out, diagnostic.path)

  if (fit$analysis=="acute") {
    emm <- emmeans::emmeans(model, ~ session | week,
      at=list(week=c(0,1), session=c(0,1), rpe.centered=0),
      lmer.df="satterthwaite")
  } else {
    emm <- emmeans::emmeans(model, ~ time,
      at=list(time=c(0,1), rpe.centered=0),
      lmer.df="satterthwaite")
  }
  utils::write.csv(as.data.frame(summary(emm)),
    file.path("Tables",paste0(prefix,".lmm.marginal_means.csv")), row.names=FALSE)
  utils::write.csv(as.data.frame(summary(pairs(emm))),
    file.path("Tables",paste0(prefix,".lmm.contrasts.csv")), row.names=FALSE)

  d <- fit$data
  if (fit$analysis=="acute") {
    d$visit <- factor(paste0("Week ",ifelse(d$week==0,"1","7")," ",
                             ifelse(d$session==0,"Pre","Post")),
      levels=c("Week 1 Pre","Week 1 Post","Week 7 Pre","Week 7 Post"))
  } else {
    d$visit <- factor(ifelse(d$time==0,"Pre","Post"), levels=c("Pre","Post"))
  }
  # Blue line is observed mean, NOT an adjusted model prediction.
  p <- ggplot2::ggplot(d,ggplot2::aes(x=visit,y=biomarker,group=id)) +
    ggplot2::geom_line(alpha=.22) + ggplot2::geom_point(alpha=.5) +
    ggplot2::stat_summary(ggplot2::aes(group=1), fun=mean, geom="line", linewidth=1.2, color="blue") +
    ggplot2::stat_summary(ggplot2::aes(group=1), fun=mean, geom="point", size=2.5, color="blue") +
    ggplot2::theme_classic() +
    ggplot2::labs(title=paste(toupper(fit$marker),fit$analysis,"participant responses"),
                  x="Measurement time", y=paste(toupper(fit$marker),"concentration"))
  ggplot2::ggsave(file.path("Plots",paste0(prefix,".lmm.responses.pdf")), p, width=8,height=5)

  diagnostics <- data.frame(fitted=stats::fitted(model), residual=stats::residuals(model))
  p2 <- ggplot2::ggplot(diagnostics,ggplot2::aes(x=fitted,y=residual)) +
    ggplot2::geom_point() + ggplot2::geom_hline(yintercept=0,linetype="dashed") +
    ggplot2::theme_classic() + ggplot2::labs(title=paste(prefix,"residual diagnostics"))
  ggplot2::ggsave(file.path("Plots",paste0(prefix,".lmm.residuals.pdf")), p2, width=6,height=4)
  message("Saved ",prefix," (",fit$n_participants," participants; ",fit$n_measurements," biological timepoints)")
  invisible(coefficient.table)
}
