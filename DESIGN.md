# Design
## Overview
When searching for the best model and predictors for a dataset,
you may be inclined to use the single best model with its
predictors. However, it's perfectly reasonable that there are
other, just as good models with different predictors that lost
to the best one but are still valuable. SPIDER builds models up
one predictor at a time and keeps the better models at each
size. It outputs models of different sizes along with their AIC
values, and at each size it keeps the ones with the lowest AIC.
## Algorithm

1. It starts by fitting every model with one predictor and finding
   each model's AIC.
2. It keeps the predictors whose AIC is in the best fraction q.
   These form the screening pool, and they are the only predictors
   that can ever be added in later steps.                          
3. Each model kept at the previous size is grown by adding one
   screened predictor it doesn't already have, creating new models
   that are one predictor larger.
4. It sorts each new model's predictors and removes duplicates, so
   the same set of predictors is only stored once.
5. If there are more than m new models, it randomly samples m of
   them using the seed.                                            
6. It fits the new models and keeps the best fraction q at that
   size.
7. It repeats this process until it reaches p_max or until it
   can't make any more new models.
## Data structures
Each model is represented as a row of predictors sorted numerically.
For example, {x7, x2, x5} is represented as `2 5 7`.

`group[[d]]` is a matrix with d columns, where each row represents
one model of size d that was evaluated.

`criteria[[d]]` contains the AIC value for each model in `group[[d]]`,
in the same row order. For example, `criteria[[d]][3]` is the AIC of
the model in row 3 of `group[[d]]`.

`selected_group[[d]]` stores the row numbers of the models that were
retained.

`meta` stores the settings (q, m, seed), the reason the search
stopped, and any warnings, so the run can be repeated.

We sort so that models that have the same predictors count as the
same model, which lets us find and remove duplicates.
## Invariants
These come from Section 6 of the SPIDER specification. Every one is
checked for each completed dimension by `expect_spider_invariants()`
in `tests/testthat/test-spider.R`.

1. `group[[d]]` has exactly d columns.
2. `criteria[[d]]` has one value per row of `group[[d]]`.
3. Every row of `group[[d]]` is strictly increasing.
4. No two rows in a dimension are the same model.
5. Every index in `selected_group[[d]]` is a valid row number.
6. Every retained model's AIC is at or below that dimension's threshold.
7. Every model at dimension d has a retained parent at d - 1 (the same
   model with one predictor removed).
8. Running again with the same inputs and seed gives identical results.
## Tie, failure, and missing-value policies

Missing values: `spider()` stops with an error if `X` or `y` contains
an NA or an infinite value. If rows were dropped separately for each model, models would
be fit on different data and their AIC values could not be compared.

Quantile type: we use `quantile_type = 1`, so the threshold is always
an AIC value that actually occurred.

Ties: every model with AIC at or below the threshold is kept, so more
than a fraction q can be retained. We keep all tied models because
they are equally good, and each one is equally valuable for growing
models in later iterations.

Failed fits: if a model fails to fit, has exactly collinear predictors
(such as a duplicated column), or gives a non-finite AIC, its row is
kept with an NA so the rows and AIC values stay lined up. It is left
out of the threshold calculation and is never retained, and `spider()`
gives a warning saying how many fits failed.

Randomness: the seed is set once and only used when sampling m
candidates. The user's random-number state is restored afterward,
and plotting does not use randomness at all.

## Stopping behavior

The search stops for one of three reasons, saved in
`meta$stop_reason`.

"reached p_max": every dimension up to p_max was completed.

"no eligible children": no new models could be made, for example
when only one predictor passed screening.

"no retained models": every candidate at a dimension failed, so
nothing could be grown further.

When the search stops early, all earlier dimensions are kept, and
`meta$completed_depth` records how far it got.
