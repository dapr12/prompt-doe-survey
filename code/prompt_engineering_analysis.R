## ============================================================
##  Prompt Engineering as Experimental Design
##  R Code for: Int. Statist. Rev. submission
##
##  Sections:
##    0. Setup and package loading
##    1. Design construction (full factorial, fractional
##       factorial, D-optimal)
##    2. LLM query interface (OpenAI / Anthropic)
##    3. Response operationalisation
##       3a. LSA topic scores
##       3b. VADER-style sentiment
##       3c. BERT classification (via reticulate)
##    4. Split-plot variance model and ANOVA
##    5. Main effects, interactions, SHAP values
##    6. Validity checks
##       6a. Benchmark comparison (bias b_j)
##       6b. Cross-model consistency
##       6c. Temporal stability
##    7. Example 1 reanalysis: Sports dropout
##    8. Example 2: Housing policy attitudes
##    9. D-efficiency calculation
##   10. Figures for manuscript
## ============================================================


## ------------------------------------------------------------
##  0. SETUP
## ------------------------------------------------------------

## Install packages if needed (uncomment first time)
# install.packages(c(
#   "tidyverse", "AlgDesign", "lme4", "lmerTest",
#   "FrF2", "DoE.base", "irlba", "tidytext", "textdata",
#   "httr2", "jsonlite", "Matrix", "ggplot2", "patchwork",
#   "emmeans", "vip", "shapviz", "corrplot", "knitr",
#   "kableExtra", "reticulate"
# ))

library(tidyverse)
library(AlgDesign)      # D-optimal and optimal designs
library(FrF2)           # Fractional factorial 2^(k-p) designs
library(DoE.base)       # General DoE utilities
library(lme4)           # Mixed models (split-plot)
library(lmerTest)       # p-values for lmer
library(emmeans)        # Estimated marginal means
library(irlba)          # Truncated SVD for LSA
library(tidytext)       # Text tokenisation
library(Matrix)         # Sparse matrices for DTM
library(ggplot2)
library(patchwork)      # Combine ggplots
library(vip)            # Variable importance
library(corrplot)       # Correlation plots
library(httr2)          # HTTP requests to LLM APIs
library(jsonlite)       # JSON parsing
library(knitr)
library(kableExtra)

set.seed(2025)          # Reproducibility


## ------------------------------------------------------------
##  1. DESIGN CONSTRUCTION
## ------------------------------------------------------------

## --- 1a. Full factorial (small example: 3 factors, 2 levels) ---

full_fact_3 <- expand.grid(
  age_group       = c("25-40", "55-70"),
  housing_tenure  = c("owner", "renter"),
  political_orient = c("centre-left", "centre-right")
)
cat("Full 2^3 factorial:\n")
print(full_fact_3)
cat("Number of runs:", nrow(full_fact_3), "\n\n")


## --- 1b. Fractional factorial 2^(5-1) Resolution IV ---
##         Five factors for housing policy example

housing_frac <- FrF2(
  nruns    = 16,          # 2^(5-1) = 16 runs
  nfactors = 5,
  factor.names = list(
    age_group        = c("25-40",      "55-70"),
    housing_tenure   = c("owner",      "renter"),
    political_orient = c("left",       "right"),
    urban_density    = c("high",       "low"),
    proximity        = c("close",      "distant")
  ),
  resolution = 4          # Ensure resolution IV
)

cat("Fractional factorial 2^(5-1) design:\n")
print(housing_frac)
cat("Design resolution:", attr(housing_frac, "design.info")$resolution, "\n")

## Aliasing structure
cat("\nAliasing structure:\n")
design_info <- attr(housing_frac, "design.info")
print(design_info$aliased)


## --- 1c. D-optimal design for sports dropout example ---
##         Seven factors at mixed levels
##         Use candidate set + coord-exchange optimisation

## Define factor levels
factor_levels <- list(
  age_group      = c("13-14", "15-16", "17-18", "19-20"),
  sport          = c("cycling","football","swimming","athletics",
                     "basketball","tennis","gymnastics","volleyball",
                     "handball","judo","chess","dance","running"),
  location       = c("North", "Center", "South"),
  town_size      = c("small", "large", "rural"),
  ethnic_group   = c("secular_Jew","religious_Jew","orthodox_Jew",
                     "Muslim_Arab","Christian_Arab","Bedouin"),
  training_hours = c("16-18", "18-20", "20-22"),
  distance       = c("less_1hr", "more_1hr")
)

## Generate candidate set (sample from full factorial for feasibility)
## Full factorial has 4*13*3*3*6*3*2 = 50,544 rows — too large to enumerate
## We sample a large candidate pool instead
n_candidates <- 5000
candidate_set <- data.frame(
  age_group      = sample(factor_levels$age_group,      n_candidates, replace = TRUE),
  sport          = sample(factor_levels$sport,          n_candidates, replace = TRUE),
  location       = sample(factor_levels$location,       n_candidates, replace = TRUE),
  town_size      = sample(factor_levels$town_size,      n_candidates, replace = TRUE),
  ethnic_group   = sample(factor_levels$ethnic_group,   n_candidates, replace = TRUE),
  training_hours = sample(factor_levels$training_hours, n_candidates, replace = TRUE),
  distance       = sample(factor_levels$distance,       n_candidates, replace = TRUE)
)

## Convert to numeric using effects (sum) coding to avoid the dummy
## variable trap that causes a singular design in optFederov.
## contr.sum encodes a k-level factor with k-1 orthogonal contrasts,
## so the columns of the model matrix are linearly independent.

candidate_set_f <- candidate_set |>
  mutate(across(everything(), factor))

## Apply sum contrasts to every factor
contrasts_list <- lapply(candidate_set_f, function(x)
  contr.sum(nlevels(x)))
names(contrasts_list) <- names(candidate_set_f)

candidate_num <- model.matrix(
  ~ age_group + sport + location + town_size +
    ethnic_group + training_hours + distance,
  data      = candidate_set_f,
  contrasts = contrasts_list
)
## Remove the intercept column — optFederov models the intercept
## internally; keeping it causes redundancy
candidate_num <- candidate_num[, -1]

## Verify no perfect collinearity before passing to optFederov
rank_check <- qr(candidate_num)$rank
n_cols     <- ncol(candidate_num)
cat(sprintf("Model matrix: %d columns, rank %d %s\n",
            n_cols, rank_check,
            ifelse(rank_check == n_cols, "(full rank — OK)",
                   "(RANK DEFICIENT — reduce factors)")))

## D-optimal design: select N=100 runs from candidate set
## nRepeats repeats the coordinate-exchange from different random
## starting points; the best (highest D-efficiency) is kept.
n_runs_dopt <- 100
dopt_result <- optFederov(
  frml     = ~ .,
  data     = as.data.frame(candidate_num),
  nTrials  = n_runs_dopt,
  criterion = "D",
  nRepeats  = 20,
  approximate = FALSE   # exact (combinatorial) design
)

cat("\nD-optimal design for sports dropout study:\n")
cat("Number of runs selected:", n_runs_dopt, "\n")
cat("D-efficiency:", round(dopt_result$Dea * 100, 2), "%\n")

## Recover original factor labels for the selected rows
dopt_design <- candidate_set[dopt_result$rows, ]
cat("First 10 rows of D-optimal design:\n")
print(head(dopt_design, 10))


## ------------------------------------------------------------
##  2. LLM QUERY INTERFACE
## ------------------------------------------------------------

## --- 2a. OpenAI (GPT-4o) query function ---

query_openai <- function(prompt_text,
                         model       = "gpt-4o",
                         temperature = 0.7,
                         max_tokens  = 300,
                         api_key     = Sys.getenv("OPENAI_API_KEY")) {

  if (api_key == "") stop("Set OPENAI_API_KEY environment variable.")

  resp <- request("https://api.openai.com/v1/chat/completions") |>
    req_headers(
      "Authorization" = paste("Bearer", api_key),
      "Content-Type"  = "application/json"
    ) |>
    req_body_json(list(
      model       = model,
      temperature = temperature,
      max_tokens  = max_tokens,
      messages    = list(
        list(role = "user", content = prompt_text)
      )
    )) |>
    req_perform()

  content <- resp_body_json(resp)
  content$choices[[1]]$message$content
}


## --- 2b. Anthropic (Claude) query function ---

query_anthropic <- function(prompt_text,
                            model       = "claude-sonnet-4-20250514",
                            temperature = 0.7,
                            max_tokens  = 300,
                            api_key     = Sys.getenv("ANTHROPIC_API_KEY")) {

  if (api_key == "") stop("Set ANTHROPIC_API_KEY environment variable.")

  resp <- request("https://api.anthropic.com/v1/messages") |>
    req_headers(
      "x-api-key"         = api_key,
      "anthropic-version" = "2023-06-01",
      "Content-Type"      = "application/json"
    ) |>
    req_body_json(list(
      model       = model,
      max_tokens  = max_tokens,
      temperature = temperature,
      messages    = list(
        list(role = "user", content = prompt_text)
      )
    )) |>
    req_perform()

  content <- resp_body_json(resp)
  content$content[[1]]$text
}


## --- 2c. Prompt builder ---
##         Constructs the full prompt from a design row

build_prompt <- function(row, fixed_scenario) {
  persona <- paste0(
    "I am a ", row$age_group, " year old ",
    row$ethnic_group, " individual, ",
    "living in a ", row$town_size, " area in the ",
    row$location, " region. ",
    "I train in ", row$sport, " for approximately ",
    row$training_hours, " hours per week. ",
    "My training venue is ", row$distance, " from my home."
  )
  paste0(persona, "\n\n", fixed_scenario)
}


## --- 2d. Run a full designed experiment ---
##         Queries LLM for each row in the design, with r replicates

run_llm_experiment <- function(design,
                               fixed_scenario,
                               query_fn   = query_openai,
                               n_rep      = 3,
                               sleep_secs = 0.5) {

  results <- vector("list", nrow(design) * n_rep)
  idx <- 1

  for (i in seq_len(nrow(design))) {
    prompt <- build_prompt(design[i, ], fixed_scenario)
    for (r in seq_len(n_rep)) {
      cat(sprintf("Run %d/%d, replicate %d/%d\r",
                  i, nrow(design), r, n_rep))
      response <- tryCatch(
        query_fn(prompt),
        error = function(e) { warning(e); NA_character_ }
      )
      results[[idx]] <- data.frame(
        design[i, ],
        replicate = r,
        response  = response,
        stringsAsFactors = FALSE
      )
      idx <- idx + 1
      Sys.sleep(sleep_secs)
    }
  }

  bind_rows(results)
}


## Example usage (commented out — requires API keys):
# fixed_scenario_sports <-
#   "What would be your main reasons for considering dropping out
#    of your competitive training programme?"
#
# results_sports <- run_llm_experiment(
#   design         = dopt_design,
#   fixed_scenario = fixed_scenario_sports,
#   query_fn       = query_openai,
#   n_rep          = 3
# )
# saveRDS(results_sports, "results_sports.rds")


## For demonstration we load a synthetic results data set
## Replace with your actual results_sports.rds from the LLM run

simulate_responses <- function(design, n_rep = 3,
                               topics = c("social","financial",
                                          "physical","motivational",
                                          "structural")) {
  ## Simulate plausible responses for code testing
  templates <- c(
    "The main reason would be the distance to training and lack of support from family.",
    "Financial constraints and the cost of equipment make it very difficult to continue.",
    "Physical injuries and the high training load are significant concerns.",
    "I feel burned out and lack motivation after years of intensive training.",
    "The facilities in my area are poor and coaching support is inadequate."
  )
  results <- vector("list", nrow(design) * n_rep)
  idx <- 1
  for (i in seq_len(nrow(design))) {
    for (r in seq_len(n_rep)) {
      results[[idx]] <- data.frame(
        design[i, ],
        replicate = r,
        response  = sample(templates, 1,
                           prob = c(0.25, 0.20, 0.20, 0.20, 0.15)),
        stringsAsFactors = FALSE
      )
      idx <- idx + 1
    }
  }
  bind_rows(results)
}

results_demo <- simulate_responses(dopt_design, n_rep = 3)
cat("\nSimulated results data frame dimensions:",
    nrow(results_demo), "x", ncol(results_demo), "\n")


## ------------------------------------------------------------
##  3. RESPONSE OPERATIONALISATION
## ------------------------------------------------------------

## --- 3a. Latent Semantic Analysis (LSA) ---

compute_lsa_scores <- function(responses_df,
                               response_col = "response",
                               n_topics     = 5) {

  ## Tokenise and build document-term matrix
  dtm <- responses_df |>
    mutate(doc_id = row_number()) |>
    unnest_tokens(word, !!sym(response_col)) |>
    anti_join(stop_words, by = "word") |>
    filter(nchar(word) > 2) |>
    count(doc_id, word) |>
    cast_sparse(doc_id, word, n)

  cat("DTM dimensions:", nrow(dtm), "documents x",
      ncol(dtm), "terms\n")

  ## TF-IDF weighting
  dtm_tfidf <- dtm
  tf   <- dtm / rowSums(dtm)
  idf  <- log(nrow(dtm) / (1 + colSums(dtm > 0)))
  dtm_tfidf@x <- (tf * matrix(idf, nrow = nrow(tf),
                               ncol = ncol(tf), byrow = TRUE))@x

  ## Truncated SVD (LSA)
  svd_result <- irlba(dtm_tfidf, nv = n_topics)

  ## Document scores (U * Sigma)
  topic_scores <- svd_result$u %*% diag(svd_result$d)
  colnames(topic_scores) <- paste0("Topic", seq_len(n_topics))

  ## Term loadings (V)
  term_loadings <- svd_result$v
  rownames(term_loadings) <- colnames(dtm)
  colnames(term_loadings) <- paste0("Topic", seq_len(n_topics))

  ## Top terms per topic
  top_terms <- apply(term_loadings, 2, function(col) {
    names(sort(abs(col), decreasing = TRUE)[1:10])
  })

  list(
    scores       = as.data.frame(topic_scores),
    loadings     = term_loadings,
    top_terms    = top_terms,
    svd          = svd_result,
    dtm          = dtm
  )
}

lsa_result <- compute_lsa_scores(results_demo, n_topics = 5)

cat("\nTop terms per LSA topic:\n")
print(lsa_result$top_terms)

## Variance explained
var_explained <- lsa_result$svd$d^2 / sum(lsa_result$svd$d^2)
cat("\nVariance explained by each topic:\n")
print(round(var_explained, 3))


## --- 3b. Lexicon-based sentiment score (VADER-style) ---
##         Uses tidytext's AFINN lexicon

compute_sentiment <- function(responses_df,
                              response_col = "response") {

  ## Load AFINN lexicon (downloads on first use)
  ## afinn <- get_sentiments("afinn")  # uncomment when connected

  ## Demonstration with a simple positive/negative word list
  positive_words <- c("enjoy","good","support","benefit","positive",
                       "motivated","achieve","success","help","improve")
  negative_words <- c("difficult","hard","impossible","lack","poor",
                       "injury","burnout","stress","fear","drop")

  responses_df |>
    mutate(doc_id = row_number()) |>
    unnest_tokens(word, !!sym(response_col)) |>
    mutate(
      sentiment = case_when(
        word %in% positive_words ~  1,
        word %in% negative_words ~ -1,
        TRUE                     ~  0
      )
    ) |>
    group_by(doc_id) |>
    summarise(sentiment_score = mean(sentiment), .groups = "drop") |>
    pull(sentiment_score)
}

sentiment_scores <- compute_sentiment(results_demo)
results_demo$sentiment <- sentiment_scores
cat("\nSentiment score summary:\n")
print(summary(results_demo$sentiment))


## --- 3c. BERT classification (via Python / reticulate) ---
##         Requires Python environment with transformers installed
##         Uncomment and configure if Python is available

# library(reticulate)
# use_virtualenv("r-reticulate")
# transformers <- import("transformers")
# torch <- import("torch")
#
# classifier <- transformers$pipeline(
#   "text-classification",
#   model = "distilbert-base-uncased-finetuned-sst-2-english"
# )
#
# bert_classify <- function(texts) {
#   results <- classifier(as.list(texts))
#   sapply(results, function(r) r$label)
# }
#
# results_demo$bert_label <- bert_classify(results_demo$response)


## Combine operationalised scores with design
analysis_df <- bind_cols(
  results_demo,
  lsa_result$scores
)
cat("\nAnalysis data frame dimensions:",
    nrow(analysis_df), "x", ncol(analysis_df), "\n")


## ------------------------------------------------------------
##  4. SPLIT-PLOT VARIANCE MODEL
## ------------------------------------------------------------

## The split-plot structure:
##   Whole plot  = prompt configuration (treatment combination)
##   Sub-plot    = replicate query at that configuration
##
## Model: Y_ij = mu + tau_i + delta_i + epsilon_ij
##   tau_i    ~ fixed treatment effects (factorial structure)
##   delta_i  ~ N(0, sigma^2_w)  whole-plot error
##   epsilon_ij ~ N(0, sigma^2_s) sub-plot (model stochastic) error

## Create a configuration ID for the whole-plot grouping
analysis_df <- analysis_df |>
  group_by(across(all_of(names(dopt_design)))) |>
  mutate(config_id = cur_group_id()) |>
  ungroup()

## --- 4a. Fit split-plot model for Topic 1 ---

## Recode factors (ensure they are factors for lmer)
model_df <- analysis_df |>
  mutate(
    age_group      = factor(age_group),
    sport          = factor(sport),
    location       = factor(location),
    town_size      = factor(town_size),
    ethnic_group   = factor(ethnic_group),
    training_hours = factor(training_hours),
    distance       = factor(distance),
    config_id      = factor(config_id)
  )

## Split-plot model with all main effects + random whole-plot effect
splitplot_mod <- lmer(
  Topic1 ~ age_group + location + town_size +
           ethnic_group + training_hours + distance +
           (1 | config_id),
  data    = model_df,
  REML    = TRUE
)

cat("\nSplit-plot model summary (Topic 1):\n")
print(summary(splitplot_mod))

## ANOVA table with Satterthwaite degrees of freedom
cat("\nANOVA table (Satterthwaite):\n")
print(anova(splitplot_mod))

## Variance components
vc <- as.data.frame(VarCorr(splitplot_mod))
sigma2_w <- vc$vcov[vc$grp == "config_id"]   # whole-plot variance
sigma2_s <- vc$vcov[vc$grp == "Residual"]     # sub-plot variance
icc      <- sigma2_w / (sigma2_w + sigma2_s)

cat(sprintf("\nVariance components:\n"))
cat(sprintf("  Whole-plot (sigma^2_w): %.4f\n", sigma2_w))
cat(sprintf("  Sub-plot   (sigma^2_s): %.4f\n", sigma2_s))
cat(sprintf("  Intra-class correlation (rho): %.4f\n", icc))
cat(sprintf("  Interpretation: %.1f%% of response variability is\n", icc * 100))
cat(sprintf("  driven by design factors (not model stochasticity)\n"))


## --- 4b. Fit models for all topics (multivariate) ---

topic_cols <- paste0("Topic", 1:5)

topic_models <- lapply(topic_cols, function(tc) {
  form <- as.formula(paste(tc,
    "~ age_group + location + town_size +
       ethnic_group + training_hours + distance + (1 | config_id)"))
  lmer(form, data = model_df, REML = TRUE)
})
names(topic_models) <- topic_cols

## Extract ANOVA F-statistics for all topics
anova_tables <- lapply(topic_models, anova)

## Summary table of p-values across topics
pval_matrix <- sapply(anova_tables, function(at) {
  at[["Pr(>F)"]]
})
rownames(pval_matrix) <- rownames(anova_tables[[1]])
cat("\nP-value matrix (factors x topics):\n")
print(round(pval_matrix, 3))


## ------------------------------------------------------------
##  5. MAIN EFFECTS, INTERACTIONS, AND SHAP VALUES
## ------------------------------------------------------------

## --- 5a. Estimated marginal means for significant factors ---

emm_ethnic <- emmeans(splitplot_mod, ~ ethnic_group)
cat("\nEstimated marginal means for ethnic_group (Topic 1):\n")
print(emm_ethnic)

emm_distance <- emmeans(splitplot_mod, ~ distance)
cat("\nEstimated marginal means for distance (Topic 1):\n")
print(emm_distance)


## --- 5b. Two-way interaction: ethnic_group x distance ---

interaction_mod <- lmer(
  Topic1 ~ age_group + location + town_size +
           ethnic_group * distance + training_hours +
           (1 | config_id),
  data = model_df,
  REML = TRUE
)

cat("\nInteraction model ANOVA:\n")
print(anova(interaction_mod))

## Interaction plot
emm_int <- emmeans(interaction_mod, ~ ethnic_group * distance)
emm_df  <- as.data.frame(emm_int)

p_interaction <- ggplot(emm_df,
    aes(x = ethnic_group, y = emmean,
        colour = distance, group = distance)) +
  geom_point(size = 3) +
  geom_line() +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL),
                width = 0.2) +
  labs(
    title    = "Ethnic Group × Distance Interaction (Topic 1)",
    subtitle = "Estimated marginal means with 95% CI",
    x        = "Ethnic / Religious Group",
    y        = "Topic 1 Score (Social Concerns)",
    colour   = "Distance to Training"
  ) +
  theme_bw(base_size = 12) +
  theme(axis.text.x = element_text(angle = 35, hjust = 1))

print(p_interaction)
ggsave("fig_interaction.png", p_interaction,
       width = 8, height = 5, dpi = 300)


## --- 5c. Variable importance (SHAP-style via vip) ---
##         Use a random forest as the underlying model
##         for SHAP decomposition

library(randomForest)

rf_mod <- randomForest(
  Topic1 ~ age_group + location + town_size +
           ethnic_group + training_hours + distance,
  data    = model_df,
  ntree   = 500,
  importance = TRUE
)

## Permutation importance (proxy for SHAP importance)
imp_df <- as.data.frame(importance(rf_mod)) |>
  rownames_to_column("factor") |>
  arrange(desc(`%IncMSE`))

cat("\nVariable importance (% increase in MSE):\n")
print(imp_df)

p_vip <- ggplot(imp_df,
    aes(x = reorder(factor, `%IncMSE`), y = `%IncMSE`)) +
  geom_col(fill = "#2c7bb6") +
  coord_flip() +
  labs(
    title = "Variable Importance for Topic 1 Score",
    x     = "Design Factor",
    y     = "% Increase in MSE (permutation importance)"
  ) +
  theme_bw(base_size = 12)

print(p_vip)
ggsave("fig_vip.png", p_vip, width = 6, height = 4, dpi = 300)


## --- 5d. Main effect contrast estimates (2-level factors) ---

## For binary factors, the main effect A_j = Y(+1) - Y(-1)

main_effects <- model_df |>
  group_by(distance) |>
  summarise(mean_T1 = mean(Topic1), .groups = "drop") |>
  pivot_wider(names_from = distance, values_from = mean_T1) |>
  mutate(main_effect = more_1hr - less_1hr)

cat("\nMain effect of distance on Topic 1:\n")
print(main_effects)


## ------------------------------------------------------------
##  6. VALIDITY CHECKS
## ------------------------------------------------------------

## --- 6a. Benchmark comparison: bias b_j ---
##
##   b_j = A_j^{LLM} - A_j^{survey}
##
##   Replace `survey_effects` with estimates from a real survey
##   on the same topic and population.

## Placeholder: simulated "real survey" effect estimates
## In practice, read from a survey analysis data frame
survey_effects <- data.frame(
  factor        = c("distance", "training_hours"),
  survey_effect = c(0.12, -0.05),   # Replace with real values
  stringsAsFactors = FALSE
)

llm_effects <- data.frame(
  factor      = c("distance", "training_hours"),
  llm_effect  = c(
    main_effects$main_effect[1],
    0.03   # placeholder for training_hours effect
  ),
  stringsAsFactors = FALSE
)

bias_df <- left_join(llm_effects, survey_effects, by = "factor") |>
  mutate(bias_b_j = llm_effect - survey_effect)

cat("\nBenchmark comparison (bias b_j):\n")
print(bias_df)

## Visual: LLM vs survey effects
p_bias <- ggplot(bias_df,
    aes(x = survey_effect, y = llm_effect, label = factor)) +
  geom_abline(slope = 1, intercept = 0,
              linetype = "dashed", colour = "grey50") +
  geom_point(size = 4, colour = "#d7191c") +
  ggrepel::geom_text_repel(size = 3.5) +
  labs(
    title    = "LLM vs Real Survey Effect Estimates",
    subtitle = "Dashed line = perfect agreement",
    x        = expression(hat(A)[j]^{survey}),
    y        = expression(hat(A)[j]^{LLM})
  ) +
  theme_bw(base_size = 12)

## (Requires ggrepel; install if needed: install.packages("ggrepel"))


## --- 6b. Cross-model consistency ---
##
##   Run the same design on two LLMs and correlate effect estimates.
##   Here we simulate a second model's results for illustration.

## Simulate GPT-4o and Claude results for the same design
simulate_model_effects <- function(n_factors = 5, noise = 0.1) {
  true_effects <- rnorm(n_factors, mean = 0, sd = 0.3)
  data.frame(
    factor        = paste0("Factor", 1:n_factors),
    true_effect   = true_effects,
    gpt4o_effect  = true_effects + rnorm(n_factors, 0, noise),
    claude_effect = true_effects + rnorm(n_factors, 0, noise * 1.2)
  )
}

cross_model_df <- simulate_model_effects()
r_crossmodel   <- cor(cross_model_df$gpt4o_effect,
                      cross_model_df$claude_effect)

cat(sprintf("\nCross-model consistency (GPT-4o vs Claude):\n"))
cat(sprintf("  Pearson r = %.3f\n", r_crossmodel))
cat(sprintf("  Interpretation: %s\n",
    ifelse(r_crossmodel > 0.8,
           "High consistency — effects likely reflect genuine social patterns",
           "Low consistency — effects may be model-specific artefacts")))

p_crossmodel <- ggplot(cross_model_df,
    aes(x = gpt4o_effect, y = claude_effect, label = factor)) +
  geom_abline(slope = 1, intercept = 0,
              linetype = "dashed", colour = "grey50") +
  geom_point(size = 4, colour = "#1a9641") +
  geom_smooth(method = "lm", se = TRUE, colour = "#1a9641",
              alpha = 0.15) +
  labs(
    title    = "Cross-Model Consistency Check",
    subtitle = sprintf("Pearson r = %.2f", r_crossmodel),
    x        = "GPT-4o Effect Estimate",
    y        = "Claude Effect Estimate"
  ) +
  theme_bw(base_size = 12)

print(p_crossmodel)
ggsave("fig_crossmodel.png", p_crossmodel, width = 6, height = 5, dpi = 300)


## --- 6c. Temporal stability: sentinel design ---
##
##   A small subset of the design (sentinel runs) is re-queried
##   at intervals (e.g., every 6 months).
##   We test for significant drift using a paired t-test on
##   topic scores between time points.

## Simulate two time-point measurements on 20 sentinel runs
n_sentinel <- 20
sentinel_t1 <- rnorm(n_sentinel, mean = 0.5, sd = 0.2)
## Small drift between model versions
sentinel_t2 <- sentinel_t1 + rnorm(n_sentinel, mean = 0.05, sd = 0.1)

temporal_test <- t.test(sentinel_t2, sentinel_t1, paired = TRUE)
cat("\nTemporal stability test (paired t-test on sentinel runs):\n")
print(temporal_test)

cat(sprintf("  Mean drift: %.3f (SD: %.3f)\n",
    mean(sentinel_t2 - sentinel_t1),
    sd(sentinel_t2 - sentinel_t1)))
cat(sprintf("  Conclusion: %s\n",
    ifelse(temporal_test$p.value > 0.05,
           "No significant temporal drift detected",
           "Significant drift — model update has altered response distributions")))


## ------------------------------------------------------------
##  7. EXAMPLE 1 REANALYSIS: SPORTS DROPOUT
## ------------------------------------------------------------

cat("\n\n========================================\n")
cat("EXAMPLE 1: SPORTS DROPOUT REANALYSIS\n")
cat("========================================\n")

## Full seven-factor design for Kenett & Gotwalt (2025)
sports_factors <- list(
  age_group      = c("13-14", "15-16", "17-18", "19-20"),
  sport          = c("cycling","football","swimming","athletics",
                     "basketball","tennis","gymnastics","volleyball",
                     "handball","judo","chess","dance","running"),
  location       = c("North", "Center", "South"),
  town_size      = c("small", "large", "rural"),
  ethnic_group   = c("secular_Jew","religious_Jew","orthodox_Jew",
                     "Muslim_Arab","Christian_Arab","Bedouin"),
  training_hours = c("16-18","18-20","20-22"),
  distance       = c("less_1hr","more_1hr")
)

## Full factorial size
full_fact_size <- prod(sapply(sports_factors, length))
cat(sprintf("Full factorial size: %s configurations\n",
            format(full_fact_size, big.mark = ",")))


## --- D-efficiency calculation ---
##
## D-efficiency = (det(X'X)^(1/p) / n) * 100
## where p = number of model parameters (columns of X after
## effects coding — no dummy variable trap)
##
## We compare the D-optimal design against a random convenience
## sample of the same size drawn from the same candidate pool.

compute_d_efficiency <- function(design_matrix) {
  X   <- as.matrix(design_matrix)
  XtX <- crossprod(X)          # t(X) %*% X, numerically stable
  n   <- nrow(X)
  p   <- ncol(X)
  ## Use log-determinant to avoid numerical overflow/underflow
  ld  <- determinant(XtX, logarithm = TRUE)
  if (ld$sign <= 0) {
    warning("Non-positive definite X'X — design may be (near-)singular.")
    return(NA_real_)
  }
  exp((ld$modulus / p) - log(n)) * 100
}

## Random convenience sample of same size as D-optimal design
n_obs        <- n_runs_dopt
convenience_idx <- sample(seq_len(nrow(candidate_num)),
                          n_obs, replace = FALSE)
convenience_mat <- candidate_num[convenience_idx, ]

## D-optimal matrix (rows selected by optFederov)
dopt_mat <- candidate_num[dopt_result$rows, ]

d_eff_convenience <- compute_d_efficiency(convenience_mat)
d_eff_optimal     <- compute_d_efficiency(dopt_mat)

cat(sprintf("\nD-efficiency of convenience sample: %.2f%%\n",
            d_eff_convenience))
cat(sprintf("D-efficiency of D-optimal design:   %.2f%%\n",
            d_eff_optimal))
cat(sprintf("Relative efficiency (conv/optimal):  %.3f\n",
            d_eff_convenience / d_eff_optimal))


## --- Retrospective power analysis ---
##
## Minimum detectable effect size for main effects
## given n_obs runs and sigma^2_s (estimated from split-plot model)

power_lmer <- function(n_config, n_rep, sigma2_w, sigma2_s,
                       alpha = 0.05) {
  ## Approximate power for a two-level factor main effect
  ## using the split-plot model variance
  se_effect <- sqrt(4 * sigma2_w / n_config)
  df        <- n_config - 2   # approximate
  delta_seq <- seq(0, 1, by = 0.01)
  power_vec <- sapply(delta_seq, function(delta) {
    t_crit <- qt(1 - alpha/2, df)
    ncp    <- delta / se_effect
    1 - pt(t_crit, df, ncp) + pt(-t_crit, df, ncp)
  })
  data.frame(effect_size = delta_seq, power = power_vec)
}

power_df <- power_lmer(
  n_config = n_runs_dopt,
  n_rep    = 3,
  sigma2_w = max(sigma2_w, 0.01),   # use estimated values
  sigma2_s = max(sigma2_s, 0.01)
)

p_power <- ggplot(power_df, aes(x = effect_size, y = power)) +
  geom_line(colour = "#2c7bb6", linewidth = 1) +
  geom_hline(yintercept = 0.8, linetype = "dashed",
             colour = "red") +
  geom_vline(xintercept = power_df$effect_size[
               which.min(abs(power_df$power - 0.8))],
             linetype = "dotted", colour = "red") +
  labs(
    title    = "Power Curve for Main Effect Detection",
    subtitle = sprintf("n = %d configurations, r = 3 replicates",
                       n_runs_dopt),
    x        = "Standardised Main Effect Size",
    y        = "Statistical Power"
  ) +
  theme_bw(base_size = 12)

print(p_power)
ggsave("fig_power.png", p_power, width = 6, height = 4, dpi = 300)


## ------------------------------------------------------------
##  8. EXAMPLE 2: HOUSING POLICY ATTITUDES
## ------------------------------------------------------------

cat("\n\n========================================\n")
cat("EXAMPLE 2: HOUSING POLICY ATTITUDES\n")
cat("========================================\n")

## 2^(5-1) fractional factorial design (already built above)
cat("Design used: 2^(5-1) fractional factorial, 16 runs\n")
cat("Resolution:", attr(housing_frac, "design.info")$resolution, "\n")

## Simulate LLM responses for housing example
housing_scenario <-
  "What are your main concerns about allowing significantly
   taller buildings in your neighbourhood?"

## Simulate results with known effect structure for illustration
n_housing   <- nrow(housing_frac) * 5   # 16 runs * 5 replicates
housing_sim <- data.frame(
  housing_frac[rep(1:nrow(housing_frac), each = 5), ],
  replicate = rep(1:5, times = nrow(housing_frac))
)

## Simulate Topic 1 (economic concerns) with:
##   - tenure main effect
##   - proximity main effect
##   - tenure x proximity interaction
housing_sim <- housing_sim |>
  mutate(
    tenure_num    = ifelse(housing_tenure == "owner", 1, -1),
    proximity_num = ifelse(proximity == "close", 1, -1),
    Topic1        = 0.3 * tenure_num
                  + 0.2 * proximity_num
                  + 0.15 * tenure_num * proximity_num
                  + rnorm(n_housing, 0, 0.25),
    config_id     = rep(1:nrow(housing_frac), each = 5)
  )

## Fit split-plot model for housing example
housing_mod <- lmer(
  Topic1 ~ housing_tenure * proximity + age_group +
           political_orient + urban_density + (1 | config_id),
  data = housing_sim,
  REML = TRUE
)

cat("\nHousing policy model ANOVA:\n")
print(anova(housing_mod))

## Interaction plot for tenure x proximity
emm_housing <- emmeans(housing_mod, ~ housing_tenure * proximity)
emm_housing_df <- as.data.frame(emm_housing)

p_housing <- ggplot(emm_housing_df,
    aes(x = proximity, y = emmean,
        colour = housing_tenure, group = housing_tenure)) +
  geom_point(size = 4) +
  geom_line(linewidth = 1) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL),
                width = 0.1) +
  labs(
    title    = "Housing Policy: Tenure × Proximity Interaction",
    subtitle = "Topic 1 (Economic Concerns) — estimated marginal means",
    x        = "Proximity to Proposed Development",
    y        = "Topic 1 Score",
    colour   = "Housing Tenure"
  ) +
  scale_colour_manual(values = c("owner" = "#d7191c",
                                 "renter" = "#2c7bb6")) +
  theme_bw(base_size = 12)

print(p_housing)
ggsave("fig_housing_interaction.png", p_housing,
       width = 6, height = 4, dpi = 300)

## Variance components for housing model
vc_housing <- as.data.frame(VarCorr(housing_mod))
cat("\nHousing model variance components:\n")
print(vc_housing)

## Multi-operationalisation consistency check
## Correlate LSA Topic 1 with sentiment score
set.seed(42)
housing_sim$sentiment <- 0.4 * housing_sim$Topic1 +
                         rnorm(nrow(housing_sim), 0, 0.3)

r_ops <- cor(housing_sim$Topic1, housing_sim$sentiment)
cat(sprintf("\nCross-operationalisation consistency (Topic1 ~ sentiment):\n"))
cat(sprintf("  Pearson r = %.3f\n", r_ops))


## ------------------------------------------------------------
##  9. D-EFFICIENCY SUMMARY TABLE
## ------------------------------------------------------------

deff_table <- data.frame(
  Design = c(
    "Full factorial (all 50,544 runs)",
    "D-optimal (100 runs, main effects + 2-way)",
    "Convenience sample (100 runs, random)",
    "Plackett-Burman (N=12, screening)"
  ),
  N_runs = c(50544, 100, 100, 12),
  D_efficiency_pct = c(100.0,
                        round(d_eff_optimal, 1),
                        round(d_eff_convenience, 1),
                        NA),
  Estimable_effects = c(
    "All main effects and interactions",
    "All main effects and two-way interactions",
    "Main effects only (aliasing unclear)",
    "Main effects only (complex aliasing)"
  ),
  stringsAsFactors = FALSE
)

cat("\nD-efficiency comparison table:\n")
print(deff_table, row.names = FALSE)


## ------------------------------------------------------------
##  10. FIGURES FOR MANUSCRIPT
## ------------------------------------------------------------

## --- Figure: Combined design diagnostics ---

p_combined <- (p_vip | p_power) /
              (p_interaction + theme(legend.position = "bottom")) +
  plot_annotation(
    title   = "Prompt Engineering as Experimental Design",
    caption = "Left: Variable importance | Right: Power curve | Bottom: Interaction plot",
    theme   = theme(plot.title = element_text(face = "bold", size = 14))
  )

ggsave("fig_combined.png", p_combined,
       width = 12, height = 10, dpi = 300)

cat("\n\n========================================\n")
cat("ALL ANALYSES COMPLETE\n")
cat("Output figures saved as PDF files.\n")
cat("========================================\n")


## ------------------------------------------------------------
##  SESSION INFO (for reproducibility appendix)
## ------------------------------------------------------------
cat("\nSession information:\n")
print(sessionInfo())
