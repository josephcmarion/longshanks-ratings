# TrueSkillThroughTime Ratings Spec

## Goal

Build a new R script that computes player skill ratings from the scraper's SQLite database using `TrueSkillThroughTime`.

Version 1 priorities:

- Get the model running end to end.
- Restrict input games using `START_DATE` and `STOP_DATE`.
- Include games from team events.
- Use `player_id` as the player identity key.
- Persist only a current snapshot table, `player_ratings_current`.
- Store both estimated skill and uncertainty.
- Defer hyperparameter optimization until after sanity checks pass.

## Source Tables

The rating pipeline will read from:

- `games`
- `event_scan`

Relevant columns in `games`:

- `event_id`
- `round_id`
- `match_id`
- `player_id`
- `player_name`
- `result`

Relevant columns in `event_scan`:

- `event_id`
- `event_name`
- `event_date`

## Identity Rules

- Player identity is `player_id`.
- `player_name` is metadata only and should not be used as the key.
- For output display, keep the most recent observed `player_name` for each `player_id` within the selected date window.
- Missing `player_id` is expected for BYE rows and should not be treated as a valid player identity.

## Date Window Rules

- `START_DATE` and `STOP_DATE` are input parameters to the R script.
- Both bounds are inclusive.
- Filter on `event_scan.event_date`.
- Games with missing or unparsable `event_date` are excluded in v1.
- If either bound is `NULL`, treat it as open-ended.

Examples:

- `START_DATE = "2024-01-01", STOP_DATE = "2024-12-31"` includes only events dated in calendar year 2024.
- `START_DATE = NULL, STOP_DATE = "2025-06-30"` includes all dated events through June 30, 2025.

## Match Extraction Contract

### Observed scraper shape

The current scraper writes one row per player per game. Each game is represented by exactly two rows in `games`:

- one row with `result = 'win'`
- one row with `result = 'loss'`

This is true for both standard and team-event pages as currently scraped. Team-event games are therefore included in v1 as ordinary head-to-head player games.

### Exclusions

Exclude any game where:

- either side is missing `player_id` because the row represents a BYE
- the game does not produce exactly one winner row and one loser row
- both rows do not share the same `event_id`, `round_id`, and `match_id`
- `event_date` is missing

This intentionally filters out BYEs and malformed records.

### Normalized match record

The normalization layer should convert `games` into one row per match with:

- `event_id`
- `event_name`
- `event_date`
- `round_id`
- `match_id`
- `player_a_id`
- `player_a_name`
- `player_b_id`
- `player_b_name`
- `winner_id`
- `loser_id`
- `player_a_won`

Canonicalization rule:

- Sort the two player rows by `player_id`.
- The lower `player_id` becomes `player_a_id`.
- `player_a_won` is `1` if `player_a_id == winner_id`, else `0`.

This gives a stable representation for deduplication, inspection, and model evaluation.

### Reference SQL shape

The exact SQL can be adjusted in R, but the extraction logic should be equivalent to:

```sql
WITH dated_games AS (
    SELECT
        g.event_id,
        e.event_name,
        e.event_date,
        g.round_id,
        g.match_id,
        g.player_id,
        g.player_name,
        g.result
    FROM games g
    JOIN event_scan e
      ON e.event_id = g.event_id
    WHERE e.event_date IS NOT NULL
),
match_pairs AS (
    SELECT
        event_id,
        event_name,
        event_date,
        round_id,
        match_id,
        COUNT(*) AS row_count,
        SUM(CASE WHEN result = 'win' THEN 1 ELSE 0 END) AS win_rows,
        SUM(CASE WHEN result = 'loss' THEN 1 ELSE 0 END) AS loss_rows
    FROM dated_games
    GROUP BY event_id, event_name, event_date, round_id, match_id
)
SELECT *
FROM match_pairs
WHERE row_count = 2
  AND win_rows = 1
  AND loss_rows = 1;
```

The R script will need a second step to join the two player rows back onto each valid match record.

## Modeling Contract

Version 1 model behavior:

- Input unit is an individual head-to-head game.
- All valid games in the selected date window are processed in ascending `event_date`, then `event_id`, then `round_id`, then `match_id`.
- `beta` is fixed, exposed as a parameter, and not tuned initially.
- No optimization work is required for the first implementation beyond getting the model to run.
- After the first successful run, add sanity checks before any hyperparameter search.

Current default parameter setting after holdout validation:

- `(beta = 3.0, gamma = 0.1)`

Holdout note:

- Predictive accuracy was similar across the shortlisted candidates on the holdout set.
- `(beta = 3.0, gamma = 0.1)` was selected as the default because it had stronger overall probability quality and stronger seen-player performance.

## Sanity Checks For First Pass

After the initial model run, check:

- Number of source rows in `games` inside the date window.
- Number of valid normalized matches after exclusions.
- Number of unique players rated.
- Earliest and latest match dates used.
- Top players by `mu`.
- Top players by conservative rating.
- Players with the largest `sigma`.

These checks are intended to catch extraction or ordering errors before tuning.

## Output Table

Create or replace `player_ratings_current`.

Recommended schema:

```sql
CREATE TABLE IF NOT EXISTS player_ratings_current (
    player_id INTEGER PRIMARY KEY,
    player_name_latest TEXT,
    mu REAL NOT NULL,
    sigma REAL NOT NULL,
    conservative_rating REAL NOT NULL,
    games_played INTEGER NOT NULL,
    first_game_date TEXT NOT NULL,
    last_game_date TEXT NOT NULL,
    last_event_id INTEGER,
    last_event_name TEXT,
    start_date TEXT,
    stop_date TEXT,
    beta REAL NOT NULL,
    gamma REAL NOT NULL,
    model_name TEXT NOT NULL,
    model_version TEXT NOT NULL,
    model_run_at TEXT NOT NULL
);
```

Column meanings:

- `mu`: posterior skill estimate
- `sigma`: posterior uncertainty
- `conservative_rating`: ranking score such as `mu - 3 * sigma`
- `games_played`: number of normalized matches involving the player inside the date window
- `last_event_id` and `last_event_name`: latest event seen for the player inside the date window

## Open Follow-Up Items

Not blockers for v1:

- Confirm the exact `TrueSkillThroughTime.R` API for passing chronological games and reading posterior ratings.
- Decide on the default values for `beta` and `gamma`.
- Add a separate evaluation script for future-match prediction and hyperparameter search.
- Revisit whether team events should later be modeled as true roster-vs-roster contests if the scraper is extended to capture roster structure.
