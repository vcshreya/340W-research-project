# 340W-research-project

# Resistance Training and Neuroplasticity-Associated Biomarkers

## Project Overview

This research project investigates the effects of resistance training on circulating biomarkers associated with neuroplasticity and brain health. It examines acute and chronic responses of brain-derived neurotrophic factor (BDNF), insulin-like growth factor 1 (IGF-1), cathepsin B (CatB), and interleukin-6 (IL-6).

## Methodology

This project implements frequentist linear mixed-effects regression as an alternative to the Bayesian hierarchical modeling approach utilized in the original parent paper. The analysis was conducted in R, incorporating fixed effects, participant-specific random effects, and interaction terms to account for repeated measurements, training conditions, and individual variability.

## Key Findings

- BDNF and IL-6 exhibited acute increases following resistance exercise.
- Cathepsin B demonstrated a week-dependent response.
- IGF-1 exhibited substantial individual variability and inconsistent responses.
- Chronic biomarker responses demonstrated relatively modest aggregate changes.
- Model diagnostics revealed convergence issues, extreme residuals, and potential limitations of the alternative methodology.

The results demonstrated descriptive agreement with the original Bayesian findings while highlighting areas requiring further statistical investigation.

## Repository Contents

This repository contains the R scripts, experimental data, biomarker visualizations, and model diagnostics associated with the research project.

## Research Objective

The primary objective is to evaluate the robustness of previously published findings across statistical frameworks while providing a transparent and reproducible alternative analytical pipeline for exercise neuroscience research.

## Technologies

- R and RStudio
- Linear mixed-effects regression
- Statistical modeling and visualization
- Reproducible research

## Acknowledgments

This project builds on previously published research investigating the effects of proximity to muscular failure in resistance training on circulating neuroprotective biomarkers. All original experimental data and methodological foundations are included in my final research paper. 
