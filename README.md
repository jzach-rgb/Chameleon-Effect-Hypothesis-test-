# The Chameleon Effect — Hypothesis Testing

## Abstract

This project investigates whether smiling during customer interactions influences customers' perceived friendliness. Inspired by concepts learned in AP Psychology and AP Statistics, I collected data in 2024 while working at Walgreens and conducted a statistical analysis using R in January 2026.

## Methodology

- Collected data from 47 customer interactions across two pharmacy drive-through lanes and in-person interactions.
- Randomly assigned smiling and non-smiling conditions using a random number generator.
- Constructed observed and expected frequency matrices.
- Developed a custom R function to calculate expected frequencies.
- Conducted a chi-square test at a significance level of 0.05.

## Results

| Condition | Friendly | Unfriendly |
|---|---:|---:|
| Smile | 22 | 4 |
| No Smile | 7 | 14 |

The chi-square test produced a p-value of 0.0009882, providing statistically significant evidence of an association between smiling and perceived customer friendliness.

## Limitations

The study was informal and limited by its small sample size, subjective assessment of friendliness, potential confounding variables, and data collection at a single location. Therefore, the results should not be generalized to a broader population.

## Technologies Used

- R
- Statistical hypothesis testing
- Experimental design
- Categorical data analysis
