# CLAUDE.md

AFL Brownlow Medal vote prediction R package (XGBoost + GAM ensemble, Betfair Brownlow Datathon).
See `ARCHITECTURE.md` (functions & patterns), `POSTMORTEM-2026.md` (2026 results & 2027 queue), and `RUNBOOK.md` (count-night handover & rollover).

## Commands & Pipeline

- Load package via `devtools::load_all()` (never `source()` or `library()` local `R/` files).
- Run numbered scripts in order: `01_data_exploration.R` -> `02_base_feature_engineering.R` -> `03_gam_model.R` -> `04_enhanced_feature_engineering.R` -> `05_xgboost_model.R` (~1-2h) -> `06_ensemble_predictions.R` -> `07_season_predictions.R` -> `08_brownlow_simulation.R` -> `09_submission_predictions.R` -> `10_submission_analysis.R`.

## Modeling Objective (Settled 2026-09-02)

- **The datathon scores average RMSE per prediction** (regression objective, NOT classification; `POSTMORTEM-2025.md` Sec 5k, `POSTMORTEM-2026.md` Sec 3d). Report and compare on **RMSE after IPF** via `evaluate_seeds()`.
- Keep `multi:softprob` structure so IPF enforces 0/1/2/3 votes (6 per match), then take expected votes; calibration is diagnostic only.
- **Do not reopen XGB round count or RMSE hyperparameter re-tuning:** both were measured inside the 0.00055 decidability bar (`1000` rounds adopted via `analysis/adopt_rmse_rounds.R`, re-tune chose identical params).

## Data, Validation & Leakage Rules

- Always start from `enhance_datathon_data()`; all columns snake_case (`janitor::clean_names()`).
- **Time-aware splits only:** train up to cutoff, validate on next season, test on last 2. Never randomly shuffle; AUC = 1.0 signals leakage.
- **No current-game target leakage:** every rolling/cumulative feature MUST wrap `brownlow_votes` in `dplyr::lag(default = 0)` to exclude the current match.

## Code & Script Conventions

- Analysis scripts `01`-`08`: ~50-100 lines each, call functions in `R/` (no inline function defs or >10-line logic blocks), and keep `library()` calls here (in `R/` always use `pkg::fn()`).
- Keep code minimal and fail loudly: no defensive `tryCatch` fallbacks or thin wrappers around library calls (e.g., call `mixedup::extract_ranef()` directly).
- Related AFL ecosystem: `C:\dev\torpverse\` and `C:\dev\ECOSYSTEM.md`.
