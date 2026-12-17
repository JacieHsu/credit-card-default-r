# Credit Card Default Early-Warning Analysis

Does recent repayment behavior signal credit card default better than demographics?
An analysis of 30,000 credit card clients in Taiwan, written in R.

**📊 [Read the full report](https://jaciehsu.github.io/credit-card-default-r/)**

![Default rate by number of late months](images/02_default_by_late_months.png)

## Key findings

- **Repayment behavior dominates.** A model using demographics alone barely beats
  chance (AUC = 0.551). Adding September repayment status raises AUC to 0.729,
  and adding 6-month payment history raises it to 0.753.
- **The first late payment matters most.** The default rate jumps from 11.7% with
  no late months to 29.8% after one. Each additional late month multiplies the
  odds of default by 1.35.
- **Demographics have negligible effects.** Education, age, and marriage are
  statistically significant only because of the large sample (Cramér's V < 0.1).
- **Lower credit limits reflect risk, not cause it.** Defaulters had lower limits
  (median NT$90,000 vs NT$150,000), likely because the bank had already
  identified their risk.

## Approach

1. **Cleaning:** Combined undocumented category codes and inferred the meaning of
   undocumented payment codes from bill amounts (see the cleaning log in the report).
2. **Exploration:** Six ggplot2 charts comparing default rates across groups.
3. **Statistical tests:** Chi-square and Wilcoxon rank-sum tests, reported with
   effect sizes (Cramér's V, rank-biserial r) rather than p-values alone.
4. **Modeling:** Four nested logistic regression models compared by test-set AUC
   and DeLong's test; odds ratios for the preferred model.

**Tools:** R, tidyverse, ggplot2, gt, pROC, broom, Quarto

## Repository structure

```
├── data/          Raw data (UCI, CC BY 4.0)
├── R/
│   ├── 01_load.R        Load and clean categorical variables
│   ├── 02_features.R    Create analysis features
│   ├── 03_eda.R         Charts
│   ├── 04_tests.R       Chi-square and Wilcoxon tests
│   └── 05_models.R      Logistic regression and AUC comparison
├── report/        Data cleaning log
├── images/        Exported charts
├── docs/          Rendered report (GitHub Pages)
└── index.qmd      Report source
```

## How to reproduce

1. Open `credit-card-default-r.Rproj` in RStudio
2. Install packages:
   `install.packages(c("tidyverse", "readxl", "janitor", "scales", "broom", "pROC", "gt"))`
3. Render `index.qmd` (Render button in RStudio, or `quarto render` in the terminal).
   This reruns every step from the raw data.

## Data

Yeh, I. C., & Lien, C. H. (2009). The comparisons of data mining techniques for
the predictive accuracy of probability of default of credit card clients.
*Expert Systems with Applications, 36*(2), 2473–2480.
Data from the [UCI Machine Learning Repository](https://archive.ics.uci.edu/dataset/350/default+of+credit+card+clients),
licensed under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).

**Author:** Jui-Chin Hsu