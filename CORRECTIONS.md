# Corrections to the 2019 thesis

Written December 2026. The original chapters are unchanged; where they disagree
with this page, this page is right.

## What the results are now

All accuracies are for matches played after every match used in training.

**Original design**, corrected: 60% of one season in one league trains, the
remaining 40% tests, all bookmakers' odds plus team names. 130 league seasons,
2000/01 to 2025/26, 18,239 test matches.

| | On training matches | On unseen matches |
|---|---|---|
| Bookmakers' favourite | | **53.3%** |
| Always a home win | | 46.1% |
| Boosted tree | 90% | 45.2% |
| Neural network | 92% | 44.3% |
| Single tree | 77% | 44.3% |

**More training data**: train on the previous five seasons of a league, test on
the whole next season, using the average market odds only. 105 league seasons,
2005/06 to 2025/26, 37,766 test matches. (The charts also show 2026/27 so far.)

| | Accuracy | RPS (lower is better) |
|---|---|---|
| Bookmakers' favourite | **53.2%** | **0.1963** |
| Neural network | 53.2% | 0.1965 |
| Single tree | 52.5% | 0.2062 |
| Boosted tree | 52.5% | 0.2328 |
| Always a home win | 45.2% | 0.2271 |

Standard errors are about 0.4 points in the first table and 0.3 in the second.
For the favourite, RPS scores the bookmakers' probabilities themselves.

![Accuracy by season](0-Implementation/Results/accuracy_by_season.png)
![Accuracy by league](0-Implementation/Results/accuracy_by_league.png)

## What this does to the conclusions

| 2019 claim | Now |
|---|---|
| Odds have low predictive quality | **Withdrawn.** The odds do better than every model built on them. The models were weak, not the odds. |
| Neural networks are far better than trees (87% against 45%) | **Withdrawn.** On one season's data both do worse than always picking the home team. With five seasons the network matches the favourite and slightly beats the trees. |
| Odds have not become more accurate over the years | **Broadly stands.** The favourite's accuracy rose about 0.1 points a season (p = 0.04), but the probability score shows no clear trend (p = 0.26). |
| Premier League most predictable | **Stands, jointly with Serie A** (54.6% and 54.5% for the favourite). |
| Bundesliga worst (Conclusion) or Ligue 1 worst (Final Report) | **Ligue 1**, 51.0% against 51.8%, though that gap is within the margin of error. |
| Bookmakers are very similar to one another | **Stands.** On shared matches every bookmaker is within 0.2 points of Bet365. |
| Some bookmakers are clearly better (Final Report, Fig. 4) | **Withdrawn**; it rested on the invalid network scores. |
| Adding Elo ratings improves the results | **Not supported.** Elo made almost every model slightly worse, or no better. |
| Draws can be predicted (Final Report) | **Withdrawn**; it rested on the invalid network scores. |

## What was wrong

**Evaluation**
1. 1,661 of 1,759 network test sets, in 206 of 216 scripts, were the training set:
   `NNM[NNM.sample, ]` instead of `NNM[-NNM.sample, ]`.
2. There was no baseline such as the favourite or the home team.
3. Random splits let models train on matches later than those they predicted.
4. `C5.0(trails = 100)` should have been `trials`; the boosting described in the
   Methodology never ran.
5. Network inputs were not scaled, and settings differed from script to script.

**Data**

6. The C# parser stored BW's draw odds as its away odds, and SB's home odds as its
   away odds. Both errors are present in the data saved in 2019.
7. Three La Liga scripts loaded Bundesliga files.
8. Some scripts selected odds by column number and kept the wrong columns.
9. The Elo loader was fixed to one club, and the query that built the model files
   was not in the repository.

**Scripts**

10. 179 tree scripts load a package that does not exist (`plDTr`), and the La Liga
    2017/18 tree script has no data loading.

**Text**

11. The Premier League title decided on goal difference was 2011/12, not 2012/13.
    The nine-point win was 2010/11, not 2011/12.
12. La Liga 2010/11 finished 96-92, not with the same points as 2009/10 (99-96).
13. The study covers 18 seasons; some passages say 19.
14. Final Report Fig. 7 appears to have its Actual and Predicted labels swapped.
15. The Methodology has no section on the neural network.

## What was changed

- One R pipeline replaces the 432 scripts. It selects columns by name, splits by
  date, scores both baselines on the same matches, and has tests for these errors.
- All seasons were downloaded again from the original source, extended to 21
  December 2026.
- Networks now use `nnet` (softmax, scaled inputs, one fixed setting) in place of
  `neuralnet`. The setting was not tuned.
- The C# loaders and SQL script were fixed. For six league seasons the C#/SQL route
  and the R route gave identical results and odds.

The new figures are therefore not a rerun of the 2019 scripts with one character
changed: data, split and network library differ too. Limits on the Elo data and
the current season are listed in the [implementation notes](0-Implementation/README.md).
