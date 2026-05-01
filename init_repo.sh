#!/bin/bash
## init_repo.sh
## Run this script once from the repo root directory to initialise
## and push to GitHub.
##
## Prerequisites:
##   1. Create an empty repository at:
##      https://github.com/dapr12/prompt-doe-survey
##   2. Have git installed and authenticated with GitHub
##
## Usage:
##   chmod +x init_repo.sh
##   ./init_repo.sh

set -e  # exit on any error

REPO_URL="https://github.com/dapr12/prompt-doe-survey.git"

echo "=== Initialising git repository ==="
git init
git add .
git commit -m "Initial commit: manuscript, R code, and supplementary materials

- LaTeX manuscript (prompt_engineering_ISR.tex)
- BibTeX bibliography (42 entries)
- Full R analysis script with 10 sections
- Package setup script
- Response letter to reviewers
- README, LICENSE, CITATION.cff
- GitHub Actions workflow for LaTeX compilation"

echo ""
echo "=== Setting remote origin ==="
git remote add origin "$REPO_URL"
git branch -M main

echo ""
echo "=== Pushing to GitHub ==="
git push -u origin main

echo ""
echo "Done. Repository available at:"
echo "  https://github.com/dapr12/prompt-doe-survey"
