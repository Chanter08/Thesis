# Implementation

    cd 0-Implementation
    Rscript R/01_download.R      # raw match, odds and rating files -> Data/Raw
    Rscript R/02_build_data.R    # model files                      -> Data/Models
    Rscript R/tests.R            # checks for the 2019 mistakes
    Rscript R/03_run_models.R    # all experiments                  -> Results/results.csv
    Rscript R/04_report.R        # tables and figures               -> Results

Needs R 4.x with the packages `C50` and `nnet`. `03_run_models.R` uses every CPU
core (not on Windows, where it runs on one). Rerun all five to bring the current
season up to date.

| Folder | Contents |
|---|---|
| `R/` | The pipeline. One set of functions replaces the 432 scripts of 2019. |
| `Data/Raw/` | Files as downloaded: `E0_1617.csv` is England 2016/17. |
| `Data/Models/` | Model files with the 2019 folder names, file names and columns. |
| `Data/coverage.csv` | Matches, missing ratings and bookmakers per league season. |
| `Results/` | Every score, plus summaries and figures. |
| `Applications/` | Corrected C# loaders for the SQL Server route (optional). |
| `DatabaseScript.sql` | Corrected database, with the export query that was missing. |
| `Archive-2019/` | The original scripts, archive and database script, unchanged. **Contains the known errors.** |

## Data notes

- Matches and odds: [football-data.co.uk](https://www.football-data.co.uk/).
- Elo: [ClubElo](http://clubelo.com/), through the twice-monthly snapshots in
  [xgabora/Club-Football-Match-Data-2000-2025](https://github.com/xgabora/Club-Football-Match-Data-2000-2025).
  The 2019 study used ClubElo directly, so its ratings were up to two weeks fresher.
  From 15 June 2025 the figures are that publisher's own continuation, and they
  stop on 1 September 2026; ratings older than 31 days are left blank.
- A bookmaker appears in a file if it priced at least 90% of the matches. The ten
  bookmakers of 2019 are kept; most have since left the source, and newer ones
  that joined after 2018 are not included.
- Ligue 1 2019/20 has 279 matches because the season was abandoned.
