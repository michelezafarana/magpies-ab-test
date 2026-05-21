# Sound Judgement: Frequentist and Bayesian Insights from a Public Health A/B Test

## Overview
This project analyses a randomised A/B test commissioned by the New Zealand Public Health Authority to evaluate a road and railway safety campaign. The campaign targeted parents of children entering primary school and involved showing two versions of a road safety video differing only in background music.

## Study Design
- **Version A:** Dark & Ominous music
- **Version B:** Happy & Bright music
- **Sample:** 1,532 parents recruited between January 2023 and December 2024
- **Assignment:** Random pairwise allocation (766 pairs)

## Research Questions
1. **Q1:** Does the type of music affect parents' perception that children will be hit by a car? *(binary outcome)*
2. **Q2:** Does the type of music during the road safety video affect parents' ratings of the subsequent railway safety video? *(continuous outcome, 1–10)*
3. **Q3:** Was running the A/B test for two years excessive — could a shorter experiment have reached the same conclusions? *(sequential analysis)*

## Methods

| Question | Outcome | Frequentist Method | Bayesian Model |
|---|---|---|---|
| Q1 | Binary (hit) | Two-proportion z-test | Beta-Binomial |
| Q2 | Continuous (rating) | Welch two-sample t-test | Normal-Normal |
| Q3 | Both | — | Sequential Bayesian updating |

### Bayesian Priors
- **Q1:** Non-informative prior Beta(1, 1) — all proportions equally plausible
- **Q2:** Weakly informative prior N(5.5, 4) — centred at midpoint of scale

### Sequential Analysis (Q3)
The Bayesian models were re-run pair by pair in chronological order, tracking P(Happy & Bright wins) after each new pair. A stopping rule was applied: the experiment could have been stopped as soon as the probability crossed 0.95 or 0.05.

## Key Results

| | Dark & Ominous | Happy & Bright |
|---|---|---|
| **Q1 — P(hit)** | 39.0% | 34.6% |
| **Q2 — Mean rating** | 6.80 | 6.67 |

- **Q1:** P(DO > HB) = 96.6% → Dark & Ominous music significantly increases perceived danger
- **Q2:** p = 0.299, P(HB > DO) = 14.95% → No meaningful effect on railway video ratings
- **Q3:** Decisive evidence was available after <2% of the experiment's duration

## Structure
```
├── ab_test_analysis.R    # Main analysis script
├── README.md             # Project documentation
└── slides/               # Presentation slides (PDF)
```

## How to Run
1. Clone the repository
2. Open `ab_test_analysis.R` in R or RStudio
3. Run the script (all data is simulated to reproduce published results)

## Requirements
```r
install.packages(c("dplyr", "ggplot2", "patchwork", "scales"))
```

## Software
- R (packages: tidyverse, ggplot2, patchwork, scales)
- Monte Carlo simulation: 300,000 iterations per group

## Author
Michele Zafarana — MSc Business Analytics, University of Bologna
