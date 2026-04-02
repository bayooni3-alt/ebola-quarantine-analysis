# Ebola Quarantine Public Opinion Analysis

## Bayesian Analysis of Public Attitudes Toward Mandatory Quarantine During the 2014 Ebola Outbreak in New York City

[![R Version](https://img.shields.io/badge/R-4.5.3-blue)](https://www.r-project.org/)
[![License](https://img.shields.io/badge/License-MIT-green)](https://opensource.org/licenses/MIT)

---

## Overview

This repository contains the complete reproducible R code for the analysis of public attitudes toward mandatory quarantine during the 2014 Ebola outbreak in New York City.

**Research Question:** What proportion of New York City adults supported mandatory 21-day quarantine for individuals exposed to Ebola during the 2014 outbreak?

**Key Finding:** 81.96% of respondents favored mandatory quarantine, with decisive Bayesian evidence (BF₁₀ = 2.85 × 10⁹⁸) supporting majority support.

---

## Repository Contents

| File | Description |
| :--- | :--- |
| `ebola_quarantine_analysis.R` | Complete R script for all analyses |
| `phd_complete_results_table.csv` | Output results table (generated when run) |
| `README.md` | This file |

---

## Requirements

| Requirement | Version |
| :--- | :--- |
| **R** | 4.5.3 or higher |
| **Packages** | None required (uses base R only) |

No additional packages need to be installed. The script uses only base R functions from the `stats` and `graphics` packages.

---

## How to Run the Code

### Option 1: Run directly from R console (easiest)

```r
# Load data directly from online source
data <- read.csv("https://vincentarelbundock.github.io/Rdatasets/csv/openintro/ebola_survey.csv")

# Source the script from GitHub
source("https://raw.githubusercontent.com/YOUR_USERNAME/ebola-quarantine-analysis/main/ebola_quarantine_analysis.R")