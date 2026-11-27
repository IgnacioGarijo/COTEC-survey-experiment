# Complementary academic-conflict analysis

Exploratory run dated 2026-11-27. Official manuscripts, data and outputs are read-only. All results and the standalone HTML report are under `3. Output/paper_A_academic_conflict_2026_11_27/`.

Run from the repository root using the existing R 4.4.0 project library. No installation or environment restore is required:

```powershell
& 'C:/Program Files/R/R-4.4.0/bin/Rscript.exe' --vanilla '2. Code/paper_A_academic_conflict/analysis.R'
& 'C:/Program Files/R/R-4.4.0/bin/Rscript.exe' --vanilla '2. Code/paper_A_academic_conflict/prediction.R' point
& 'C:/Program Files/R/R-4.4.0/bin/Rscript.exe' --vanilla '2. Code/paper_A_academic_conflict/prediction.R' bootstrap
& 'C:/Program Files/R/R-4.4.0/bin/Rscript.exe' --vanilla '2. Code/paper_A_academic_conflict/audit.R'
$env:PYTHONPATH=(Join-Path (Get-Location) 'tmp/python_deps')
& 'C:/Users/ignac/.cache/codex-runtimes/codex-primary-runtime/dependencies/python/python.exe' '2. Code/paper_A_academic_conflict/report.py'
```

Inputs are the existing reconstruction-B objects and assignment export used by Paper A. RDS objects, microdata, respondent-level predictions and bootstrap checkpoints stay in ignored `local/`. Versioned tables contain aggregates only. Bootstrap resumes its own checkpoint after checking the code fingerprint; after intentional changes to prediction.R, use a new run/checkpoint rather than combining different estimators.

The frozen plan records comparisons and distinguishes two ancillary additions after initial estimates. `review_design.md` and `review_final.md` contain the independent review. `verification.json` records sample checks, exact reproduction of existing prediction losses, all-partition diagnostics and the reserved-outcome leakage check. The latter flips 2,016 outcomes from one external fold and verifies identical focal predictions.

The 399 predictive bootstrap fits reconstruct references and re-fit both predictors, conditional on the original five folds and history partition. All-target losses give equal teacher weight; academic-conflict losses pool target cards in the discordant categories. Coefficients and primary moderation contrasts use teacher-clustered inference; the six-test family receives Holm adjustment.
