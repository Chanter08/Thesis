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
| `Website/` | Prediction site; see below. |
| `Applications/` | Corrected C# loaders for the SQL Server route (optional). |
| `DatabaseScript.sql` | Corrected database, with the export query that was missing. |
| `Archive-2019/` | The original scripts, archive and database script, unchanged. **Contains the known errors.** |

## Website

Shows the model's chances for upcoming matches, with a track record. Needs only
Docker, on any server:

    git clone -b claude/charming-babbage-oyas1e https://github.com/Chanter08/Thesis.git
    cd Thesis/0-Implementation
    echo "PORT=8090" > .env          # any free port; 8090 is also the default
    docker compose up -d --build

Open `http://<server>:8090`, or whichever port you chose. To change it later, edit
`.env` and run `docker compose up -d` again; the data is kept. The first start builds the database, which takes about
a minute; the page fills in by itself. After that it refreshes every six hours
(`UPDATE_HOURS` in `docker-compose.yml`). The server needs access to football-data.co.uk.

    docker compose logs -f                                  # what it is doing
    docker compose exec football Rscript Website/update.R /state   # refresh now
    docker compose cp football:/state/football.db backup.db        # back up

- **Database:** SQLite, in the `state` volume. `docker compose down -v` deletes it,
  **including the live record, which cannot be rebuilt.** Plain `down` keeps it.
- **Model:** per league, a neural network trained on the previous five seasons'
  average odds, as in the `forward` design of the study. No Elo.
- **Live and backtest:** a live prediction is stored the first time a match appears
  with odds, before kick-off, and the database refuses to change it. Backtests are
  computed afterwards by models that saw only earlier seasons.
- **Fixtures** appear at the source a few days before each round, so the list is
  empty in between. If the server is down for that whole time, the round is missed.
- **Shirts** are generic drawings in club colours, set in `Website/public/kits.js`.
  Unlisted clubs get a white one. The font is Barlow (SIL Open Font License).
- **Public use:** the page has no HTTPS or login. Put it behind a reverse proxy such
  as Caddy, and check the source's terms and your local gambling rules first.

Tests: `Rscript Website/tests.R` (needs `nnet`, `RSQLite` and `jsonlite`).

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
