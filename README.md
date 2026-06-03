# Bubble Period & Lost Decade: Effects on Japanese Economic Well-Being

Master's thesis project — University of Gdańsk, Faculty of Economics (2023–2025)

## Overview

This project examines the **long-term effects of Japan's Bubble Period (1986–1991) and Lost Decade (1992–2001) on individual economic well-being**, measured through Purchasing Power Parity (PPP). Using annual macroeconomic data spanning 1961–2023, it identifies which economic, social, and cultural factors most strongly affected Japanese living standards across four historical periods.

## Research Question

Which factors — economic, social, or cultural — had the greatest impact on Japanese economic well-being following the Bubble Period and Lost Decade?

## Data

- **Source:** World Bank, OECD
- **Coverage:** Japan, 1961–2023 (63 observations)
- **Dependent variable:** Purchasing Power Parity (PPP) — proxy for individual economic well-being
- **Independent variables:**

| Group | Variables |
|-------|-----------|
| Economic | Unemployment rate, public debt (% GDP), inflation, education spending, bubble/lost decade dummies |
| Social | Poverty rate, population aged 65+, birth rate |
| Cultural | Average working hours, suicide rate, net migration |

## Methods

**1. ANOVA** — tests whether PPP differed significantly across historical periods (pre-bubble, bubble, lost decade, post-2002)

**2. OLS Model 1 — grouped predictors** — three composite variables (economic, social, cultural) as standardised predictors of PPP; allows direct comparison of group-level effects

**3. OLS Model 2 — individual predictors** — disaggregated model showing the specific contribution of each variable; includes Lost Decade dummy, birth rate, public debt, inflation, net migration, and others

**4. Pearson correlation matrix** — assesses strength and direction of associations between all variables and PPP, including comparison between bubble and lost decade sub-periods

## Key Findings

- Economic indicators (unemployment, public debt, inflation) showed the strongest negative association with PPP 
- Cultural factors (working hours, suicide rate) had the second largest negative effect 
- Birth rate and public debt were the most significant individual 
- The Lost Decade dummy showed a *positive* coefficient, consistent with government stimulus packages and household over-saving documented in the literature (Koo, 2003; Kuttner & Posen, 2001)
- Net migration showed a positive effect, reflecting labour market gap-filling in an ageing economy

## Tech Stack

- **Language:** R
- **Key packages:** `readxl`, `dplyr`, `tidyr`, `ggplot2`, `gt`, `modelsummary`, `flextable`, `broom`

## Files

```
analysis_japan_wellbeing.R   # Full analysis: data prep, ANOVA, OLS models,
DataMaster.xlsx              # Macroeconomic panel dataset (1961–2023)
ppp_over_time.png            # Generated figure: PPP over time by period
```

## Author

Mateusz Piesiak  
M.Transport & Logistics, University of Gdańsk  
[LinkedIn](linkedin.com/in/mateusz-piesiak-aa964124b) · [Email](mailto: mateusz.pie321@gmail.com)
