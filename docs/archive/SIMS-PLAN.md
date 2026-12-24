# Simulation and betting workstream

Separate from the datathon. The datathon scores RMSE over 9,522 player-matches,
8,901 of which polled nothing. Betting cares about who wins and by how much —
which lives almost entirely in rows the competition metric barely weighs. A
change can be right for one and irrelevant to the other, and this session has
already produced two such cases.

Status as of 2026-09-01, with a post-count update below.

---

## Update, 2026-09-22 — what the count settled

The 2026 count has run. Two items in this document are now closed:

- **§1 in-count momentum updating: BUILT, MEASURED, AND DELIBERATELY OFF.**
  The persistence signal is real (`analysis/overperformance_persistence.R`,
  pooled t = 4.78) but applying it made weighted top-20 log-loss **worse in 6 of
  9 seasons, mean −0.023** (`analysis/harness/in_count_update_value.csv`). The
  live tracker uses raw model probabilities for unread matches and the tilt is
  not applied. Do not re-open it without a different mechanism; the idea is
  sound and the weight is simply too small to pay for its variance.
- **Live in-count simulation now exists**, which §1 assumed would need building:
  `analysis/live_count.R` treats read-out matches as facts and re-simulates only
  the unread ones, driven by `analysis/live_refresh.ps1`. The AFL feed and its
  traps are in the memory note `afl-live-awards-feed`.

For the modelling workstream the successor document is **POSTMORTEM-2026.md**,
whose §5 carries the 2027 queue. The short version: the gap to the best entrant
is discrimination, not calibration, and the single large lever is that our two
ensemble members have an error correlation of 0.975.

---

## Where the sims currently stand

They are better than expected. On the September 2025 artefacts — which contained
the scrambled XGBoost matrix, the 90%-GAM ensemble and the wrong training window
— the sim still had the eventual winner as third favourite:

| | simulated | actual |
|---|---|---|
| Nick Daicos | 51.3%, 30.9 votes | 2nd, 32 |
| Noah Anderson | 12.7% | — |
| **Matt Rowell** | **11.2%, 25.9 votes** | **WON, 39** |
| Bailey Smith | 10.6%, 26.0 votes | 3rd, 29 |
| Jordan Dawson | 9.8%, 25.9 votes | 4th, 27 |

11.2% is about $8.90 and perfectly usable. Note where the error sits: Daicos,
Smith and Dawson were all within 3 votes; Rowell was 13 low. And 39 fell outside
the 90th percentile of our simulated distribution (q90 = 31), so the spread was
too tight as well as the centre too low.

That single-season anecdote is superseded by a real nine-season evaluation — see §3b.

---

## 1. In-count momentum updating — Pete's idea, 2026-09-01

**The idea.** During the count, rounds are read out in order. After round *r* you
observe every player's actual votes for rounds 1..*r*. Compare that to what the
model predicted for those same rounds. A player running hot — Rowell in 2025 —
is revealing something the pre-count model did not know. Use that overperformance
to update the forecast for rounds *r+1*..*R*, and re-simulate.

**Why it is different from the season-to-date features already tested.** Those
use *predicted* votes over prior rounds, known before the count, and were
rejected on RMSE (−0.00039 against a 0.00081 noise floor). This uses *observed*
votes revealed during the count. It cannot help the submission at all — the
submission is locked before a single vote is read — but it is exactly what you
want when betting in-play.

**The crux, and the first thing to measure.** Does overperformance persist? If a
player over-polls relative to the model in rounds 1-8, is he more likely to
over-poll in rounds 9-23? If it is pure noise the correct update weight is zero
and the idea dies cheaply. Testable on 2015-2025 across every (season, cutoff)
pair, which gives hundreds of evaluation points rather than eleven.

Shape of the test:

```
for each season, for each cutoff round r:
    obs_r  = actual votes, rounds 1..r
    pred_r = model expected votes, rounds 1..r
    over_r = obs_r - pred_r                      (per player)
    then: does over_r predict (obs_rest - pred_rest)?
```

Regress the back-half residual on the front-half overperformance. The slope IS
the update weight, estimated rather than assumed, and if it is indistinguishable
from zero we stop.

**If it persists**, the update is a shrunk adjustment to remaining-round expected
votes, with the shrinkage falling as *r* grows and more evidence accumulates.
Same empirical-Bayes shape as the `player_bias` work: `weight = r / (r + k)`.

### VERDICT (2026-09-02): it persists — build it

`analysis/overperformance_persistence.R`, walk-forward 2017-2025, `player_coef`
excluded, 43 season-cutoff pairs:

```
 cutoff  n_seasons  mean_slope  se     t
     10          7       0.314  0.213  1.48
     12          9       0.282  0.116  2.44
     14          9       0.193  0.080  2.42
     16          9       0.181  0.065  2.77
     18          9       0.183  0.065  2.80

pooled: mean slope +0.227, se 0.047, t = +4.78
```

Comfortably past the `|t| < 2` kill threshold set before running it. Slope
decays with more evidence (0.31 at cutoff 10 to 0.18 by cutoff 18) — the
sensible direction, matching the `r/(r+k)` shrinkage shape planned above.
R-sq is 0.019: a real, exploitable tilt on the margin, not a mechanism that
will make the sim dramatically sharper.

**Confound check, run before trusting it**: does the slope survive removing
each player's own static career bias (the model always underrating ruckmen,
say — knowable before the count, not something revealed during it)? Subtracted
each player's leave-one-season-out mean per-game residual from both halves and
repeated the regression:

```
pooled, unadjusted    : t +4.78
pooled, bias-adjusted : t +6.20
```

The slope did not collapse — it strengthened. Static per-player bias is ruled
out. What persists is genuinely revealed during a specific season's count,
which is the mechanism proposed.

**Next build step**: wire `weight = r / (r + k)` shrinkage into a live update
of remaining-round expected votes, re-simulate with the shrunk forecast, and
score against the §3b baseline. Fit `k` from the observed slope-vs-cutoff decay
rather than guessing it.

---

## 2. Optimising the sim — metrics to lock before tuning

Deciding this up front, because choosing a metric after seeing results is how
noise gets adopted.

- **Season-total RMSE across contenders.** Many data points per season, directly
  what the sim gets wrong on Rowell.
- **Log-loss on the actual winner.** The betting objective, but only 11 data
  points across 2015-2025 — too thin to tune on alone, useful as a check.
- **Calibration of top-N probabilities.** Of the players we give ~10%, do about
  10% of them win? Load the `calibration-check` skill before interpreting.
- **Distribution width.** Rowell's 39 sat outside our q90. Under-dispersion makes
  every longshot look worse than it is, which is a systematic betting bias.

---

## 3. Known defects

**Eligibility is not handled at all — highest priority.** A player suspended for
a week or more during the season is ineligible regardless of votes; Dangerfield
polled 33 in 2017 and Martin won on 36. In 2018 there were **34 ineligible
players**. The sim currently assigns win probability to players who cannot win.
Backing one loses every time; and when a contender is ineligible everyone else's
true probability rises, which markets can be slow to price.

Mechanism built (`R/eligibility.R`, `data/brownlow_ineligible.csv`): a register
keyed by season, `apply_eligibility()` zeroing and renormalising after
simulation, and `assert_eligibility_checked()` which refuses to run on a season
with no entries — an empty register and an unmaintained one look identical, so
recording "none-checked" has to be a deliberate act.

**Populated 2026-09-01** from published sources, contenders only:

| season | ineligible | votes | finished |
|---|---|---:|---|
| 2023 | Caleb Serong (Fremantle) | 24 | equal 7th |
| 2024 | Isaac Heeney (Sydney) | 28 | **equal 4th** |
| 2025 | none among vote-getters | — | reviewed |

Heeney is the live betting trap — polled equal fourth and could not win.

**A correction worth keeping.** Izak Rankine's four-match ban in 2025 did NOT
make him ineligible: it was a MISCONDUCT charge, not a reportable offence with an
on-field complaint. He polled 15. Adelaide's own statement on the day called him
ineligible and was wrong, and so did the first search result I found. The rule is
narrower than it looks — *suspended for a reportable on-field offence* is
ineligible, a misconduct ban is not.

**Scope limit.** These are contenders only. Published leaderboards flag ineligible
players who polled enough to appear on them; the full annual list runs to ~30
(34 in 2018), mostly players who poll nothing. A player suspended AND polling
15-20 would not show up here.

**The 3-2-1 sampler: TESTED, keep the existing one.** Steps 2 and 3 of
`simulate_match_votes()` use `P(2)+P(3)` rather than a conditional, which looked
like a heuristic bodge worth replacing. It is a bodge, and it is also the best of
the three options tested. Mean absolute error against the input marginals across
all 46 players in a real match, 20,000 draws each:

| sampler | P(3) | P(2) | P(1) | total | top-5 E[votes] | field |
|---|---:|---:|---:|---:|---:|---:|
| **legacy `P(2)+P(3)`** | 0.00015 | 0.00151 | 0.00402 | **0.00568** | −0.1% | +0.6% |
| each placing's own marginal | 0.00021 | 0.00422 | 0.00582 | 0.01025 | −2.9% | +22.4% |
| Plackett-Luce from P(3) worth | 0.00018 | 0.00984 | 0.00859 | 0.01860 | **+7.5%** | **−58.2%** |

Plackett-Luce is 3.3x worse and badly distorts the top-5-versus-field split. The
reason is the one that sank it as a predictor: a single worth vector forces
P(2nd) proportional to P(1st), discarding the multinomial's separately fitted
heads. Karl Amon has P(3 votes) = 0.124 and P(2 votes) = 0.314 — far likelier to
be second than his best-on-ground worth implies — and PL gives him 0.494.

Why sampling from each placing's own marginal also loses: after the best player
is removed, the remaining field's chance of taking the 2 votes is NOT their
unconditional P(2). It is inflated for exactly the players who were competing for
the 3. `P(2)+P(3)` is a crude correction for that, and empirically a good one.

Residual defect, small: the favourite's P(2) comes out about 14% low (Will Day
0.1140 against an input 0.1325). Not worth trading a 3x increase in overall
marginal error to fix.

**This entry previously said the opposite** — that Plackett-Luce was "precisely
correct as a generative model" and the fix was already written. That was reasoning
from the structure of the sport rather than from the model's actual outputs, and
it was asserted twice before being tested.

**Ties.** `win_credit <- 1 / length(winners)` splits credit among tied leaders.
Right for a "wins outright" market, wrong for "wins or shares". Depends which
market is being bet.

**Inputs.** The sim calls the old `normalize_probability_matrix()`, which is 11x
slower than `normalize_votes_ipf()` and lands within ±0.006 rather than exactly.

---

## 3a. Backtest methodology, and a leak that nearly got through

The saved 2023/2024 simulations cannot be evaluated: the production model trains
on 2015-2024, so those seasons are in-sample. Only 2025 was genuinely held out,
which left ONE honest evaluation point. `analysis/simulation_backtest.R` rebuilds
them walk-forward — train on seasons < S, predict S — giving nine.

**`player_coef` had to be dropped from the backtest.** It is a GAM random effect
fitted once over 2015-2024, so it takes exactly one value for a player's entire
career. Handing that to a fold nominally trained on 2015-2016 tells it how
players polled through 2024, including the season being predicted.

The tell was not a check, it was implausibility: models trained on **two seasons**
were calling the winner at 55.5% and 87.0%, while the full-data 2025 sim managed
11.2%. Less data producing more confidence is backwards.

The diagnostic that confirmed it generalises:

| feature | constant across a player's whole career |
|---|---:|
| `player_coef` | **100.0%** |
| `career_avg_brownlow_votes_prior_seasons` | 30.2% |
| `career_avg_coaches_votes` | 5.8% |
| `career_avg_disposals` | 0.0% |
| `recent_avg_impact` | 0.0% |

**A feature that never changes across a career cannot be prior-only** — anything
genuinely accumulated has to move as games accumulate. `n_distinct()` per player
over a long career separates "fitted once over everything" from "built from the
past" in one line.

Correlating with future outcomes did NOT discriminate: `player_coef` correlated
+0.183 with later-season votes while the entirely legitimate `coaches_votes`
correlated +0.456. Good predictors correlate with the future; that is their job.
Constancy is the tell, not correlation.

The shipped pipeline is unaffected — there the GAM fits on 2015-2024 and the
coefficient is applied to 2025 rows it never saw, which is ordinary
fit-on-train-apply-to-test. Only reusing one fitted coefficient across
walk-forward folds is illegitimate. Cost: the backtest is mildly pessimistic
against the shipped model, which legitimately gains ~0.001 RMSE from the feature.

### Scoring

Winner-only log-loss gives 9 points across 9 seasons and is dominated by whether
one longshot came in. The backtest instead scores the actual top 20 — roughly the
best player at each of the 18 clubs — weighted `1/position`, so the winner still
dominates at 1.0 while twentieth contributes 0.05. That is 180 evaluation points
and it measures whether the model has the right *shape* over contenders, which is
what decides whether a book of bets is profitable rather than a single bet on the
favourite.

Reference: spreading probability evenly over ~20 real contenders scores about
`-log(1/20) = 3.00`. Lower is better.

5,000 simulations rather than 2,000, because at 2,000 the smallest resolvable
probability is 1/2000 and a genuine 20th-place finisher would read as an
impossible zero.

## 3b. Measured baseline (2026-09-02) — nine honest seasons, XGBoost only

`analysis/simulation_backtest.R` walked forward 2017-2025, training only on prior
seasons each time, `player_coef` excluded. XGBoost alone, not the shipped
ensemble — a GAM fit is ~1 hour and nine of them was not worth it here; the
current ensemble is 82% XGBoost, so this is a close proxy but not the exact
shipped configuration.

**Favourite calibration is good.** Favourite won 4 of 9 seasons (44%) against a
mean stated probability of 49.8%. At n=9 the binomial standard error is about
±17 points, so these agree — the sims are not systematically over- or
under-confident about their top pick.

```
 season         winner  prob rank           favourite  fav_prob  won?
   2017  Dustin Martin  52.9    1       Dustin Martin     52.9   YES
   2018   Tom Mitchell  77.2    1        Tom Mitchell     77.2   YES
   2019       Nat Fyfe  17.6    2 Patrick Dangerfield     34.4    no
   2020   Lachie Neale  86.7    1        Lachie Neale     86.7   YES
   2021    Ollie Wines  39.1    1         Ollie Wines     39.1   YES
   2022 Patrick Cripps   8.1    4        Lachie Neale     36.6    no
   2023   Lachie Neale   5.9    5  Christian Petracca     28.2    no
   2024 Patrick Cripps  24.2    2         Nick Daicos     45.4    no
   2025    Matt Rowell   6.6    4         Nick Daicos     48.3    no
```

**Winner in the model's top 3: 6 of 9.** The 2022-2025 stretch is noticeably
harder than 2017-2021 (winner ranked 1st four times out of five early, then 4th,
5th, 2nd, 4th) — nine seasons cannot say whether the Brownlow has become less
predictable or something in the modern game shifted away from what these
features capture, but the split is stark enough to flag.

**Position-level log-loss**, computed from the saved raw output
(`analysis/backtest_metrics.R`, §3a for methodology):

| | log-loss | vs baseline |
|---|---:|---|
| uniform over the whole field (~663 players) | 6.497 | — |
| uniform over a known shortlist of 20 | 2.996 | reference |
| model, unconditional (must find the 20 itself) | 3.139 | worse than shortlist baseline |
| model, conditional (renormalised within the true top 20) | 2.762 | better |
| model, conditional + weighted 1/position | 2.269 | better |

The unconditional number looking bad is not a defect — it is scoring a harder
task than the shortlist baseline gets credit for (finding the contenders in 663
players, not just ordering a known 20). The conditional number is the fair
comparison and the model beats it throughout.

**Where the model's knowledge runs out**, from the mass-in-top-20 by position:

```
position 1  : 110.8% of probability on genuine top-20 finishers
position 10 :  74.2%
position 20 :  37.5%
```

Conditional log-loss stays under the 2.996 shortlist baseline through roughly
position 10, then degrades. **Practical read: winner, podium and top-5/top-10
markets are supported by this model. A market on exact finish position past
~10th is not — the model is spending most of its probability on players who did
not finish there.**

This is now the baseline every further sim change gets measured against.

## 5. In-season model — tested, worse than the pre-season baseline

Pete's proposal, 2026-09-02: rather than a hand-tuned linear slope (§1, tested
and rejected), train a real model on rolling in-season features (actual votes
so far this season, per-game rate raw and shrunk, overperformance vs a
walk-forward base model, last-3-games) and let it learn context-dependent
trust rather than applying one number everywhere.

Built (`R/in_season_features.R`, hand-verified against a synthetic 5-game
season, every value exact) and evaluated against the exact same baseline,
cutoff (round 14) and weighted top-20 log-loss metric as the tilt test, for a
fair rematch — `analysis/in_season_model_value.R`:

```
seasons scored              : 7 (2019-2025; 2017-2018 lack enough prior
                                  in-season-feature history for stage 2's own
                                  walk-forward round tuning)
mean weighted LL, baseline  : 1.6227
mean weighted LL, stage2    : 1.6631
mean improvement            : -0.0405
improved in                 : 0 of 7 seasons
paired t-test               : t = -4.02, p = 0.007
```

**Significantly worse, not just no better** — a stronger negative than the
tilt (-0.0229, t=-1.16, p=0.28), and this is the direct comparison to what a
pre-season "datathon-style" model achieves with zero in-season information
versus what the same architecture achieves with real in-play votes as inputs.

Investigated why with `analysis/diagnose_freeze_artifact.R`, since the
back-half evaluation design freezes each player's in-season features at their
round-14 state for every remaining match — a covariate combination (late-round
opponent/venue features paired with round-14 in-season state) the model never
saw in training, which could look like noise to a tree model independent of
whether the underlying signal is usable. Tested by comparing the SAME trained
model against frozen features vs an oracle "natural" version (each row's own
true cumulative in-season state — not usable live, since it would require
already knowing later rounds' votes, but isolates whether freezing itself is
the cause):

```
season 2023, 4,002 back-half rows, pointwise RMSE on expected votes
  baseline (no in-season info)      0.3733
  stage-2, FROZEN at round 14       0.3747
  stage-2, NATURAL per-row (oracle) 0.3746
```

**Freezing is ruled out** — frozen and oracle are essentially identical, and
error does not rise with distance from the freeze point. Both are slightly
worse than baseline even in the oracle case.

**Open, not fully explained**: the pointwise RMSE gap here (~0.0013) is far too
small to account for the season's simulation-based weighted-log-loss gap
(-0.0789). A model whose mean predictions are barely different from baseline
produced a meaningfully worse ranking outcome once run through the simulator.
Plausible mechanism — log-loss punishes confident wrong ordering of contenders
in a way RMSE-on-the-mean cannot see, so a small shift in probability *shape*
(not just the mean) could matter far more to the sim than to a point-estimate
check — but this is a hypothesis, not a confirmed diagnosis, and is recorded as
such rather than papered over.

**Verdict: do not pursue further for now.** Four attempts at explicitly
modelling the in-count momentum signal — Plackett-Luce as predictor, Plackett-
Luce as sampler, the linear tilt, and this trained model — have all failed or
made things worse, despite the underlying signal being real and confound-
checked (§1). The regression-level finding stands; every attempt to turn it
into a working sim adjustment has not.

## 5a. Weekly, honestly-tuned rematch, per Pete's methodology

Two shortcuts in §5's first attempt were fair criticism: (1) it reused
hyperparameters tuned for the 259-feature pre-season model, and
`colsample_bytree = 0.6` competing for column-sampling slots with 9 new
columns could genuinely hurt independent of whether the signal is real — "the
worst case should be ignoring useless features" only holds with hyperparameters
tuned for THAT feature count; (2) it tested one fixed cutoff (round 14) rather
than Pete's actual proposal, usable "every round after the first one comes
in".

Both fixed. `R/honest_tuning.R` adds a leak-free hyperparameter search reusing
`create_time_aware_cv()` — already correct (expanding-window folds); the bug
was that the existing tuner never called it (§3a/POSTMORTEM §5g).
`analysis/weekly_in_season_model.R` sweeps cutoffs 10/12/14/16/18 rather than
one, training the stage-2 model once per season and evaluating it at every
cutoff rather than refitting per cutoff.

```
by cutoff:
 cutoff n  mean_improvement    se       t
     10 7          -0.0227  0.0143  -1.59
     12 7          -0.0323  0.0247  -1.30
     14 7          -0.0166  0.0209  -0.79
     16 6          -0.0090  0.0269  -0.33
     18 6          -0.0242  0.0111  -2.18

pooled: 33 season-cutoff pairs, mean -0.0212, se 0.0087, t = -2.44, p = 0.021
(reference — stale hyperparameters, one cutoff: -0.0405, t=-4.02, p=0.007)
```

**Proper tuning roughly halved the damage** (the hyperparameter-starvation
hypothesis was real) but did not flip the sign: still significantly worse than
the pre-season baseline (p = 0.021), not merely "no better".

**Not uniform, though** — this is the part worth attention over the pooled
number:

```
2019, 2020, 2021, 2023, 2024 — consistently worse, sometimes badly
2022                          — consistently BETTER at every cutoff (+0.036 to +0.105)
2025                          — better at 4 of 5 cutoffs, worse only at cutoff 18
```

Two of seven seasons show real gains; five show real losses. Not explained.
2025 being one of the winners is suggestive given §3b already found 2022-2025
harder to predict than 2017-2021 for the pre-season model — if the underlying
relationship has genuinely shifted in recent seasons, a model trained mostly on
older data would show exactly this signature (net negative pooled across
history, positive on the most representative recent data). Speculative, not
measured; a recency-weighted or shorter-training-window variant would test it
cheaply if pursued.

**Five attempts at explicitly modelling the in-count momentum signal now**:
Plackett-Luce as predictor, Plackett-Luce as sampler, the linear tilt, the
stale-hyperparameter trained model, and this honestly-tuned weekly version.
Four net negative, one (this one) negative-but-improving-and-heterogeneous. Not
pursued further this session; the 2022/2025 pattern is the one thread worth
returning to if this is picked back up.

## 5b. Why it doesn't help: Matt Rowell, round by round

Direct check per Pete's request: for Rowell specifically (39 votes, WON 2025),
does the live model's expected total move toward the truth as real results
come in? `analysis/rowell_live_vs_datathon.R`.

```
             actual  datathon  live
Matt Rowell     39     26.13   26.44
```

Barely moved — 0.3 votes, nowhere near the ~30 the intuition "it has real
in-play information, it should be much closer" predicts. Top-15 aggregate is a
small, mixed positive (MAE 3.844 -> 3.667, 7 of 15 players improved) — not the
clean win either hypothesis expected.

The round-by-round trajectory (`analysis/harness/rowell_round_by_round.csv`)
rules out the first guess (his hauls came late, diluting a season-long sum):
his `inseason_overperformance` — cumulative actual votes minus the model's own
cumulative expectation — was already 4.8 by round 4 and 12.2 by round 9,
staying elevated at 10-14 for the rest of the season. The signal was present,
large, and persistent almost the whole year. The model's round-by-round
predictions barely differ from the pre-season ones in any single round despite
that signal sitting right there as an input feature.

**Why: this ties directly back to the original persistence regression (§1).**
That found the relationship real (pooled t=4.78) but R-sq = 0.019 — it explains
under 2% of back-half variance. A signal that weak is exactly what a properly
regularised model, trained on 2017-2024, should learn to mostly ignore:
historically, a player far ahead of expectation usually regresses rather than
keeps accumulating proportionally. Rowell's case is spectacular in hindsight —
the momentum did keep paying off for him — but one dramatic case does not mean
the general historical relationship was strong enough to justify a model
leaning on it. The model is not broken; it is making the statistically
defensible call given weak historical evidence, and that call happens to be
wrong for this one player. This closes the in-count workstream for now with an
actual mechanism, not just a null result.

## 5c. Hierarchical Season Random Effect (`season_re_sd`) & Weekly AFLCA Feed (8 Dec 2026)

- **Season-level player random effect (`R/fast_simulation.R`)**: `simulate_counts_vectorised()` now
  supports an optional `season_re_sd` parameter (default `0` for backward compatibility; calibrated
  empirically around `0.41` on 2023–2025 holdouts) that draws a shared player-level log-rate shift
  `z_i ~ N(0, season_re_sd^2)` once per simulated season and applies it to that player's per-round
  expected vote rates before sampling. This widens under-dispersed player season totals while
  strictly preserving match-level vote conservation (`17/17` tests pass in `test-fast-simulation.R`).
- **Weekly AFLCA Coaches' Votes pipeline (`R/aflca_votes.R`)**: Added `parse_aflca_round_html()`,
  `fetch_aflca_round_votes()`, `load_aflca_votes_cache()`, and `join_aflca_votes()` ahead of the
  2027 AFL season, matching the exact integer `0..10` (zero-NA) `coaches_votes` schema consumed by
  `03_gam_model.R` and `R/historical_features.R` (`20/20` offline unit tests pass in
  `test-aflca-votes.R`).

## 6. Order of work

1. Populate the eligibility register from an authoritative source, and wire
   `apply_eligibility()` into `08_brownlow_simulation.R`.
2. Backtest win probabilities across 2023, 2024, 2025 — all three winners are
   known. Establishes whether the sims are usable before improving them.
3. Test whether overperformance persists (§1). Cheap, decisive, kills or
   justifies the whole in-count idea.
4. Replace the 3-2-1 sampler with the Plackett-Luce draw.
5. Feed IPF-normalised probabilities in.

Items 1 and 2 gate everything: an uncalibrated sim with ineligible players in it
is not worth optimising.
