# Figures

Place the following PNG files in this directory after running the R analysis script.
The manuscript references them by filename; they must also be copied to the
`manuscript/` directory before compiling the PDF.

| File | Description | Manuscript reference |
|------|-------------|---------------------|
| `fig_vip.png` | Variable importance (% increase in MSE) for Topic 1 score, sports dropout experiment | Figure 1 |
| `fig_power.png` | Power curve for main effect detection under split-plot model | Figure 2 |
| `fig_housing_interaction.png` | Tenure × proximity interaction, housing simulation study | Figure 3 |
| `fig_interaction.png` | Ethnic group × distance interaction, sports dropout | Supplementary |
| `fig_crossmodel.png` | Cross-model consistency check (GPT-4o vs Claude) | Supplementary |
| `fig_combined.png` | Combined diagnostic panel (VIP + power + interaction) | Supplementary |

## Generating the Figures

All figures are produced by Section 10 of the analysis script:

```r
source("../code/prompt_engineering_analysis.R")
```

Figures are saved at 300 dpi as PNG, suitable for journal submission.
