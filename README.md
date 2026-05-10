# Istanbul Park Satisfaction — Regression Analysis

OLS regression analysis of park satisfaction across 579 Istanbul neighborhoods, examining how **structural conditions** (park access, socioeconomic status, density) and **review-derived perception scores** jointly predict average Google ratings.

> This repository contains my contribution (the OLS regression component, **Section 6.5 of the paper**) to a larger group project for **CMPE59U Computational Techniques for Social Science** at Boğaziçi University. The full paper integrates GIS spatial analysis, LLM-based sentiment analysis of ~68,000 reviews, Random Forest predictive modeling, and policy-focused index design. The complete co-authored paper is included in this repository for context.

## Authors

This was a group project. The **full paper** is co-authored by:

- **Mehmet Selman Baysan**
- **Mükerrem Said Özdemir** (this repository)
- **Özge Naz Pala**

**My specific contribution in this repository:** the OLS regression code (`regression_project.R`) — data cleaning, model specification, diagnostics, and interpretation of Models 1 and 2. The GIS spatial analysis, NLP/LLM pipeline, Random Forest modeling, and Park Equity Index design were carried out by my collaborators and are documented in the paper.

The paper is uploaded with permission from all co-authors.

---

## What This Code Does

Two OLS regression models predicting weighted Google rating of parks at the neighborhood level:

**Model 1 — Structural Access and Socioeconomic Model:**
```
Rating ~ log1p(park_m²_per_capita) + edu_ratio + population_density
```

**Model 2 — Extended Model with Perception Layers:**
```
Rating ~ log1p(park_m²_per_capita) + edu_ratio + population_density
       + sentiment_score + crowding_score + greenery_score
```

**Diagnostics performed:** VIF (multicollinearity), Breusch-Pagan (heteroskedasticity), Ramsey RESET (functional form), residual / Q-Q / scale-location / leverage plots, robust HC1 standard errors.

## Key Findings (from the regression)

### Model 1 — Structural baseline

| Variable | Coefficient | Direction |
|----------|-------------|-----------|
| log1p(park m² per capita) | **+0.094** (p < 0.001) | More green space per capita → higher ratings |
| Education ratio | **+0.116** (p < 0.001) | Higher-SES neighborhoods rate parks higher |
| Population density | **−4.01e−06** (p < 0.001) | Density pressure → lower ratings |

R² ≈ 0.253 (Adj. R² ≈ 0.249).

### Model 2 — Adding perception layers

| Variable | Coefficient | Direction |
|----------|-------------|-----------|
| log1p(park m² per capita) | **+0.083** (p < 0.001) | Access effect persists |
| Education ratio | **+0.113** (p < 0.001) | SES halo persists |
| Population density | **−3.38e−06** (p < 0.001) | Density penalty persists |
| Sentiment score | **+0.297** (p < 0.001) | Strongest single predictor |
| Crowding score | **+0.034** (p < 0.001) | Positive (interpreted as popularity proxy in paper) |
| Greenery score | **−0.028** (p ≈ 0.022) | Small negative; interpreted cautiously |

R² ≈ 0.389 (Adj. R² ≈ 0.382). VIFs all ≈ 1.0–1.3.

### What the regression tells us

Adding perception variables raises explained variance substantially (Adj. R² from ~0.25 to ~0.38), but the **structural and SES coefficients remain stable**. This is the paper's central regression-based argument: structural conditions (access, SES, density) shape satisfaction *beyond* what residents explicitly express in reviews. Quantity and neighborhood context aren't artifacts of omitted perception variables.

## How to Run

### Requirements
- R (≥ 4.0)
- Packages: `readxl`, `dplyr`, `tidyr`, `stringr`, `ggplot2`, `tidyverse`, `readr`, `janitor`, `car`, `lmtest`, `sandwich`

```r
install.packages(c("readxl", "dplyr", "tidyr", "stringr", "ggplot2",
                   "tidyverse", "readr", "janitor", "car", "lmtest", "sandwich"))
```

### Steps
1. Place `final_data.xlsx` (the group's compiled dataset) in the working directory. The data file is not included in this public repository because it was assembled by the project group from multiple sources (Istanbul Open Data, OpenStreetMap, TÜİK, Google reviews processed via Gemini-1.5-Flash).
2. Open `regression_project.R` in RStudio.
3. The script is exploratory in places — earlier sections test alternative specifications. The two **final models** referenced in the paper are `m1_4` (Model 1) and `m2_2` (Model 2), located near the end of the script.

## The Broader Project (for context)

The full paper, *"Urban Green Space Equity in Istanbul: A Spatial-Textual Analysis of Accessibility and Public Perception"*, examines environmental justice across 966 Istanbul neighborhoods. Beyond the regression in this repo, the paper includes:

- **GIS spatial analysis:** park inventory and neighborhood-level per-capita green space metrics
- **LLM-driven Aspect-Based Sentiment Analysis:** ~68,000 Google reviews scored on five dimensions (Safety, Maintenance, Amenities, Crowding, Greenery) using Gemini-1.5-Flash
- **Random Forest predictive modeling:** feature importance analysis showing park m²/capita (19.9%) and education ratio (18.3%) as the top predictors of satisfaction
- **Mediation analysis:** testing whether maintenance quality mediates the SES → satisfaction relationship
- **Neighborhood clustering:** a 6-cluster typology
- **Park Equity Index (PEI):** a policy-facing composite metric

The headline finding of the broader paper: low-SES neighborhoods face a **"double jeopardy"** — they have less park space *and* the parks they have are rated lower. See the included PDF (`paper.pdf`) for full details, figures, and policy recommendations.

## Repository Structure

```
.
├── regression_project.R    # OLS regression analysis (my contribution)
├── paper.pdf               # Full co-authored paper
└── README.md               # This file
```

## Notes

- Variable names mix Turkish and English due to the underlying census data structure.
- The cleaning pipeline drops rows with missing district/neighborhood identifiers and restricts the regression sample to neighborhoods with at least one park.
- The R script contains exploratory model variants (`m_big`, `m_vif1`, `m1`, `m1_2`, `m1_3`, etc.); the two specifications reported in the paper are `m1_4` and `m2_2`.
