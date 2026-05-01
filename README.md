# Prompt Engineering as Experimental Design

### A Statistical Framework for Generative AI-Based Survey Research

**Diego Andrés Pérez Ruiz**  
Lecturer in Social Statistics  
Department of Social Statistics, University of Manchester  
[![ORCID](https://img.shields.io/badge/ORCID-0000--0002--9969--6065-green?logo=orcid)](https://orcid.org/0000-0002-9969-6065)

---

## Overview

This repository contains the manuscript, R analysis code, and supplementary
materials for the paper submitted to the *International Statistical Review*.

The paper argues that structured prompt variation in large language model (LLM)
experiments is formally equivalent to a designed experiment. We develop a
framework that maps prompt engineering onto classical design of experiments
(DoE) structures — full factorials, fractional factorials, D-optimal designs,
and split-plot arrangements for replicated LLM queries — and provide formal
results on:

- **Design efficiency** in the LLM split-plot setting (Proposition 1)
- **Non-identifiability** of social vs corpus effects (Theorem 1)
- **Partial identification bounds** under bounded corpus bias (Proposition 2)
- **SHAP as a non-additivity diagnostic** for LLM response surfaces (Proposition 3)
- **$(N, r)$ budget optimisation** under differential query costs

---

## Repository Structure

```
.
├── README.md
├── manuscript/
│   ├── prompt_engineering_ISR.tex   # Main LaTeX manuscript
│   ├── references_ISR.bib           # BibTeX bibliography (42 entries)
│   └── response_letter.tex          # Reviewer response letter
├── code/
│   └── prompt_engineering_analysis.R  # Full R analysis script
├── figures/
│   ├── fig_vip.png                  # Variable importance (Figure 1)
│   ├── fig_power.png                # Power curve (Figure 2)
│   └── fig_housing_interaction.png  # Tenure × proximity interaction (Figure 3)
└── .gitignore
```

---

## Reproducing the Analysis

### Requirements

R (≥ 4.2.0) with the following packages:

```r
install.packages(c(
  "tidyverse", "AlgDesign", "lme4", "lmerTest",
  "FrF2", "DoE.base", "irlba", "tidytext",
  "httr2", "jsonlite", "Matrix", "ggplot2",
  "patchwork", "emmeans", "randomForest",
  "corrplot", "knitr", "kableExtra"
))
```

### Running the Code

The analysis script is fully self-contained and runs in sections:

```r
source("code/prompt_engineering_analysis.R")
```

The script is structured in ten sections:

| Section | Content |
|---------|---------|
| 0 | Setup and package loading |
| 1 | Design construction (full factorial, fractional factorial, D-optimal) |
| 2 | LLM query interface (OpenAI / Anthropic API functions) |
| 3 | Response operationalisation (LSA, sentiment, BERT) |
| 4 | Split-plot variance model and ANOVA |
| 5 | Main effects, interactions, and SHAP values |
| 6 | Validity checks (benchmark, cross-model, temporal stability) |
| 7 | Example 1 reanalysis: Sports dropout |
| 8 | Simulation study: Housing policy attitudes |
| 9 | D-efficiency summary table |
| 10 | Figures for manuscript |

### LLM API Keys

To run the live LLM query functions (Section 2), set your API keys as
environment variables before running the script:

```r
Sys.setenv(OPENAI_API_KEY   = "your-openai-key")
Sys.setenv(ANTHROPIC_API_KEY = "your-anthropic-key")
```

Sections 1 and 3–10 run fully without API keys using the built-in
`simulate_responses()` function.

---

## Compiling the Manuscript

```bash
pdflatex prompt_engineering_ISR
bibtex   prompt_engineering_ISR
pdflatex prompt_engineering_ISR
pdflatex prompt_engineering_ISR
```

Place the three figure PNGs in the same directory as the `.tex` file before
compiling.

---

## Key Results

| Result | Value |
|--------|-------|
| D-optimal design (100 runs, 7 factors) | D-efficiency 21.30% |
| Convenience sample (100 runs) | D-efficiency 18.73% |
| Relative efficiency | 0.880 |
| ICC ($\hat{\rho}$), sports dropout | 0.042 |
| Whole-plot variance ($\hat{\sigma}^2_w$) | 0.0031 |
| Sub-plot variance ($\hat{\sigma}^2_s$) | 0.0717 |
| Cross-model consistency (GPT-4o vs Claude) | Pearson $r = 0.947$ |
| Temporal drift (paired $t$-test) | $t_{19} = 3.35$, $p = 0.003$ |
| Housing: tenure effect | $F_{1,73} = 157.5$, $p < 0.001$ |
| Housing: tenure × proximity interaction | $F_{1,73} = 27.8$, $p < 0.001$ |

---

## Citation

If you use this code or framework, please cite:

```bibtex
@article{PerezRuiz.2026,
  author  = {P\'{e}rez Ruiz, Diego Andr\'{e}s},
  title   = {Prompt Engineering as Experimental Design:
             A Statistical Framework for Generative {AI}-Based Survey Research},
  journal = {International Statistical Review},
  year    = {2026},
  note    = {Under review}
}
```

---

## License

Code: [MIT License](LICENSE)  
Manuscript text: © Diego Andrés Pérez Ruiz. All rights reserved pending
journal publication. Pre-print available on request.

---

## Contact

Diego Andrés Pérez Ruiz  
Department of Social Statistics, University of Manchester  
[diego.perezruiz@manchester.ac.uk](mailto:diego.perezruiz@manchester.ac.uk)  
[https://orcid.org/0000-0002-9969-6065](https://orcid.org/0000-0002-9969-6065)
