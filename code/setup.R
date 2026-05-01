## setup.R
## Run this script once to install all required packages
## before running prompt_engineering_analysis.R
##
## Usage: source("code/setup.R")

required_packages <- c(
  ## Core data wrangling
  "tidyverse",

  ## Design of experiments
  "AlgDesign",    # D-optimal designs (optFederov)
  "FrF2",         # Fractional factorial 2^(k-p) designs
  "DoE.base",     # General DoE utilities

  ## Mixed models
  "lme4",         # Split-plot model (lmer)
  "lmerTest",     # Satterthwaite p-values for lmer
  "emmeans",      # Estimated marginal means

  ## Text analytics
  "irlba",        # Truncated SVD for LSA
  "tidytext",     # Tokenisation and stop words
  "Matrix",       # Sparse DTM

  ## Machine learning
  "randomForest", # Variable importance

  ## HTTP / API
  "httr2",        # LLM API calls
  "jsonlite",     # JSON parsing

  ## Visualisation
  "ggplot2",
  "patchwork",    # Combine ggplots
  "corrplot",

  ## Reporting
  "knitr",
  "kableExtra"
)

new_packages <- required_packages[
  !required_packages %in% installed.packages()[, "Package"]
]

if (length(new_packages) > 0) {
  message("Installing ", length(new_packages), " package(s): ",
          paste(new_packages, collapse = ", "))
  install.packages(new_packages, dependencies = TRUE)
} else {
  message("All required packages are already installed.")
}

## Optional: Python-based packages via reticulate
## Only needed for BERT classification (Section 3c of the analysis script)
## Uncomment and run if you have a Python environment available:
# library(reticulate)
# use_virtualenv("r-reticulate", required = FALSE)
# py_install(c("transformers", "torch", "sentence-transformers",
#              "bertopic", "umap-learn", "hdbscan"), pip = TRUE)

message("Setup complete. Run source('code/prompt_engineering_analysis.R') to proceed.")
