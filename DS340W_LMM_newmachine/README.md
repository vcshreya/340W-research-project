# DS 340W — Cross-platform linear mixed-effects reanalysis

This repository provides the **frequentist linear mixed-effects** reanalysis of circulating BDNF, IGF-1, CatB, and IL-6 in the resistance-training parent study. It uses the original Excel workbook and has **no Mac-only or Windows-only paths**. The code is intended for a clean RStudio installation on either operating system.

## Fresh-machine requirements

1. **Install R 4.2 or newer** from https://cran.r-project.org/ (R includes `Rscript`).
2. **Install RStudio Desktop** from https://posit.co/download/rstudio-desktop/ . It is an IDE; install R first.
3. **Connect to the internet** for the one-time R package installation. Some university machines restrict installing software or downloading packages; check permissions before the recording.
4. Download this whole GitHub repository using **Code → Download ZIP**. Extract the ZIP fully; **do not run scripts inside the ZIP or upload only the `.R` files**.
5. In the extracted folder, double-click `DS340W_LMM_GitHub_Ready.Rproj` to open it in RStudio. The Console's working directory should be this folder.

In the RStudio **Console** run these **two commands** in order:

```r
source("setup.R")     # once per new machine: install/check CRAN dependencies
source("run_all.R")   # run the full, reproducible analysis
```

No Stan, CmdStanR, C++, Python, or other study-specific software is needed for this **frequentist** version. The packages used are `readxl`, `dplyr`, `tidyr`, `lme4`, `lmerTest`, `emmeans`, and `ggplot2`. Dependencies of those packages are installed by R as necessary. The package-install step requires an internet connection and may require lab computer privileges.

## What each file does

- `data/0.Final.Data.xlsx`: the **original source workbook** (seven sheets; includes `Acute Long`, `Resting Long`). **Keep this file unchanged and in this exact location.**
- `setup.R`: installs any missing packages from CRAN.
- `run_all.R`: executes scripts 1–6 and verifies expected files were generated.
- `1.Functions_Shreyas_DS340W_LMM.R`: data loading, study exclusions, assay-well averaging, model estimation, summaries and plotting.
- `2.BDNF_Shreyas_DS340W_LMM.R`: BDNF acute and chronic models.
- `3.IGF1_Shreyas_DS340W_LMM.R`: IGF-1 acute and chronic models.
- `4.CATB_Shreyas_DS340W_LMM.R`: Cathepsin B acute and chronic models.
- `5.IL6_Shreyas_DS340W_LMM.R`: IL-6 acute and chronic models.
- `6.Correlations_Shreyas_DS340W_LMM.R`: participant-level Pearson correlations for acute and resting changes.

## Data/model definitions

- Filter out the `RPE 7-9+` condition, as in the original scripts.
- Each duplicate assay well is averaged within participant and measurement occasion before fitting.
- **Acute:** `biomarker ~ week * session * rpe.centered + (1 | id)`. Here `week = 0/1` is Week 1/7, and `session = 0/1` is pre/post exercise.
- **Chronic:** `biomarker ~ time + time:rpe.centered + (1 | id)`. Here `time = 0/1` is resting before/after intervention.
- The mixed-effects regressions are fitted with **REML**, using participant random intercepts; coefficients remain in concentration units.
- **Satterthwaite** degrees of freedom are specified in `emmeans` for consistent contrasts across machines, regardless of whether `pbkrtest` is available. Wald 95% coefficient intervals are written to CSV.
- The plotted blue lines are **observed means**, not fitted LMM predictions.

This reanalysis is **not identical** to the parent Bayesian random-slope analysis. Interpretation should account for estimation method, random-effects specification, and possible differences in package versions. Inspect diagnostics and report meaningful differences instead of asserting a perfect reproduction.

## Automatically generated output

Running `run_all.R` creates these folders on the new computer (they are excluded from GitHub by `.gitignore`):

| Folder | Files |
| --- | --- |
| `Models/` | Eight fitted `.lmm.rds` model objects |
| `Tables/` | Coefficients, sequential ANOVA, marginal means, contrasts, diagnostics; biomarker correlation results; `run_log.txt` recording R/package versions |
| `Plots/` | Eight participant response plots and eight residual plots as PDFs |

For the course video, **start Zoom recording before navigating to GitHub**, download/extract the repository while recording, run both console commands, let each team member explain their own part, and open actual generated CSVs/PDFs that match the paper. Confirm all teammates appear on webcam per the rubric.

## Quick checks and troubleshooting

```r
getwd()
file.exists("data/0.Final.Data.xlsx")   # must print TRUE
list.files("Tables")
list.files("Plots")
```

- `Cannot open file ...`: open the `.Rproj` file in the extracted root, not a script from a different folder.
- `there is no package called ...`: run `source("setup.R")` on an internet-connected computer. If installs are blocked, ask the computer lab administrator.
- `anova` / `VarCorr`: the corrected functions use `stats::anova` and `lme4::VarCorr` explicitly.
- If results slightly differ from previously submitted tables, compare `Tables/run_log.txt`, inspect the new tables, and use the same version of the analysis in your paper. **Do not silently substitute old saved results.**
- Large differences or singular fits require statistical review; `run_all.R` does not guarantee that every statistical assumption is met.

## Validation status

The workbook contents, file layout and paths were checked while packaging, and the required source files are included. **The R models were not executable in the packaging environment because R was unavailable.** Perform a clean-machine test in RStudio before the graded recording. This repository is designed for reproducibility but is not a guarantee of zero installation/runtime errors on an unknown lab computer.
