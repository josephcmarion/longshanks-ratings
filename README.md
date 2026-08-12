# longshanks-ratings

R scripts for computing Warmachine player ratings from a local Longshanks scraper SQLite database.

The main model uses `TrueSkillThroughTime` and reads event/game data produced by the `longshanks-scraper` project.

## Repository Layout

```text
longshanks_ratings/
  player_ratings_tstt.R
  player_ratings_tstt_evaluate.R
  player_ratings_tstt_grid_search.R
  player_ratings_tstt_holdout_compare.R
  R/
    ratings_config.R
    ratings_extract.R
    ratings_normalize.R
    ratings_model.R
    ratings_checks.R
    ratings_evaluate.R
    ratings_tune.R
    ratings_output.R
  docs/
    trueskill_project_spec.md
```

## Database

The scripts expect the scraper database at:

```text
../data/longshanks.db
```

That path works when this repo sits next to the local `data/` directory:

```text
longshanksScraper/
  data/
    longshanks.db
  longshanks_ratings/
```

The database is local-only and should not be committed to Git.

## Scripts

Run the main rating pipeline:

```powershell
Rscript player_ratings_tstt.R
```

Evaluate predictions on a train/test split:

```powershell
Rscript player_ratings_tstt_evaluate.R
```

Run a parameter grid search:

```powershell
Rscript player_ratings_tstt_grid_search.R
```

Compare against a holdout period:

```powershell
Rscript player_ratings_tstt_holdout_compare.R
```

## Outputs

The main pipeline writes the latest rating snapshot back into the SQLite database through `R/ratings_output.R`.

Evaluation and tuning scripts may write plots under:

```text
artifacts/
```

Generated artifacts are ignored by Git by default.

## Configuration

Common model settings live in:

```text
R/ratings_config.R
```

The top-level scripts also define their own date windows, such as `START_DATE`, `STOP_DATE`, `TRAIN_STOP_DATE`, and `TEST_STOP_DATE`.

## R Dependencies

The scripts use:

- `DBI`
- `RSQLite`
- `dplyr`
- `tidyr`
- `TrueSkillThroughTime`
- `hash`

Install any missing packages before running the scripts.
