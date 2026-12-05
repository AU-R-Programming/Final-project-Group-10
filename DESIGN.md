# SPIDER design notes

spider() (in R/spider.R) searches for good linear models by growing them one predictor at a time. It scores every single-predictor model, keeps the best fraction, and from then on only lets the surviving predictors into bigger models. At each size it keeps the best fraction again and uses those as parents for the next size. These notes explain how that works in the code, what comes back, and what you can rely on.

## Arguments and the checks on them

The arguments are y and X, the largest model size p_max, the retention quantile q, an optional cap m on how many models are fitted per size, the family, the criterion eval_func (AIC() from stats unless you pass something else), a seed, quantile_type, and gamma, which controls weighted sampling and defaults to 0.

We validate everything up front so that a bad argument fails immediately and not twenty minutes into a search. y has to be a plain numeric vector, and X a numeric matrix with at least one row and column and as many rows as y has elements. Neither may be complex. Missing and infinite values are rejected outright. We considered dropping incomplete rows, but lm() already does that silently, and models of different sizes would end up being compared on different data. p_max must be a whole number between 1 and ncol(X); q a finite number in (0, 1]; m either NULL (treated as Inf, so no cap) or a positive whole number; quantile_type 1 to 9 as in quantile(); gamma a finite number no smaller than 0; and seed a whole number up to .Machine$integer.max. "gaussian" is the only family implemented so far. Unnamed columns of X get the names X1, X2 and so on.

## How the search runs

Dimension 1 fits every predictor alone, with no cap. The internal score_model() handles each fit, and the q quantile of the finite scores (from quantile() with type = quantile_type) becomes thresholds[1]. Predictors at or under it form id_screening, and only they are allowed into later models.

q is the main tuning knob. Because the cutoff is a quantile of the current dimension's scores, it does not care what scale the criterion is on. A small q gives a narrow search, and q = 1 keeps every model that scored at all.

At dimension d, generate_candidates() extends each retained model from d - 1 by every screened predictor it does not already contain. Different parents often produce the same child ({1, 2} and {1, 3} both give {1, 2, 3}), so each child's predictors are sorted and duplicate rows are dropped with unique(). Skip that and the same model gets fitted twice and counted twice in the quantile.

If more than m distinct candidates remain, sample_candidates() draws m of them uniformly with sample.int(). With gamma > 0 the draw goes through sample_candidates_ranked(), which weights a candidate by 1 / rank^gamma, ranking it by the best score among its retained parents. The default gamma = 0 uses the uniform sampler, so existing results do not change.

Everything runs inside with_seed() from withr. That gives the same draws for the same seed and leaves the caller's RNG state exactly as it was (AI_USAGE.md, Example 2, explains why we wrapped the whole search and not just the sampling step). An uncapped search never draws a random number, so the seed has no effect on it.

Each candidate is fitted with lm(y ~ ., data) on its columns, after make.names() has made the column names safe and distinct from y. eval_func has to return one finite real number, and lower is better. The same quantile rule then picks the retained set, selected_group[[d]]. Since the comparison is <=, every model tied at the threshold is kept, which can mean keeping a little more than a q share.

### When a fit warns or fails

A warning (usually rank deficiency) is muffled and logged in meta$warnings with its dimension and row, and the score stands. An error gets an Inf score, is logged the same way, and its row stays put. Only finite scores feed the quantile, so a failed model can never be retained or move the cutoff, and because the row is kept, group[[d]] and criteria[[d]] never fall out of step.

## What comes back

A list with class spider. The class is what lets print(), summary() and plot() methods work, and lets helpers like extract_models() and rashomon_set() recognise their input. It is still an ordinary list underneath.

| Component | Structure | Holds |
|---|---|---|
| group | List of length p_max. Element d is an integer matrix with d columns, one row per candidate. | Every model fitted at each size, as sorted column numbers. |
| criteria | List of length p_max. Element d is a numeric vector, one value per row of group[[d]]. | Criterion values, with Inf for failed fits. |
| selected_group | List of length p_max. Element d is an integer vector. | Row numbers of the retained models in group[[d]]. |
| id_screening | Integer vector. | Columns of X that passed screening. |
| thresholds | Numeric vector of length p_max. | The cutoff at each size, or NA where none was computed. |
| meta | Named list. | Settings (n, p, p_max, q, m, family, criterion, quantile_type, seed, rng_kind), predictor_names, completed_depth, stopping_reason, warnings, variant details, and R and package versions. |

Models are stored as column numbers, not names. Integers fit in a matrix, sort without fuss, and let unique() and anyDuplicated() compare rows directly. They also sidestep column names that are odd or collide with y. meta$predictor_names maps them back for display.

## When the search stops

Normally after dimension p_max, with stopping_reason set to "Maximum model dimension reached.". It can stop earlier. When it does, it does not throw an error; it records why, breaks out of the loop and returns everything computed so far.

| Situation | stopping_reason |
|---|---|
| Every singleton fit failed. | "No finite singleton criterion values." |
| The previous size kept no models. | "No retained parent models." |
| Every parent already contains every screened predictor. | "No eligible child models." |
| Every candidate at dimension d failed. | "No finite criterion values at dimension d." |
| Nothing met the threshold. | "No models retained." |

The last one should be unreachable, since a quantile of finite numbers cannot be smaller than all of them, but it costs nothing to check.

An early stop never touches results already computed. A dimension where every fit failed still returns its rows and Inf scores, with an empty selected_group[[d]] and an NA threshold. Dimensions the search never reached hold empty placeholders (a 0 by d matrix, numeric(0), integer(0) and NA), so every list still has length p_max and loops over dimensions need no special cases. meta$completed_depth is the last dimension whose candidates were scored.

## Guarantees

These hold for every returned object, early stop or not.

- group[[d]] is a matrix with d columns even when it has zero or one row (drop = FALSE is used throughout).
- criteria[[d]] has one entry per row of group[[d]].
- Each row is strictly increasing, uses valid columns of X, and appears only once in its dimension.
- selected_group[[d]] equals which(is.finite(criteria[[d]]) & criteria[[d]] <= thresholds[d]).
- For d >= 2 every candidate contains a retained parent and uses only screened predictors.
- The same inputs and seed give identical results. Different seeds can only diverge from the first capped dimension on.
- .Random.seed is unchanged by the call.

## Tests

Most of the guarantees above are checked in test-spider-invariants.R. Argument checks are in test-spider-edge-cases.R ("invalid search parameters" and "invalid data inputs"), and seed behaviour is in test-spider-reproducibility.R. Specific edge cases have their own tests, named "all models tied at the threshold are retained", "single candidate rows retain matrix dimensions", "partially failed evaluations preserve candidate alignment", "higher-dimensional failures preserve earlier results" and "early stopping preserves empty unvisited dimensions".
