# Forecasts with dated observations and product changes

## Trace the time grid

`forecast_baseline` accepts integer `observation_periods` and a positive `period_step`. For a two-day grid, labels 4, 6 and 8 yield target periods 10 and 12. A gap or duplicate returns `ERR_IRREGULAR_GRID`. Keep a missing observation in its calendar slot when using `skip_missing`. Each entry in `used_periods` lists the source buckets for the corresponding point estimate. A seasonal estimate only takes observations from the matching seasonal phase.

## Separate one-off project demand

A history record with `qty` and `project_id` assigns that entire observation to a project. With history 0, 2, 10 for a refit, 0 and unit value 5, total demand value is 60. The refit accounts for 50. Recurring demand averages 0.5 units per observed period. Missing and stockout-censored rows contribute to quality counts and remain outside these calculations. Criticality is supplied independently.

Pass `variability_policy` with `x_max` and `y_max` to classify population CV across observed periods. X and Y include their upper cutoffs. For a supplied `intermittency_policy`, `adi_cutoff` applies to observed periods per positive observation and `cv2_cutoff` to squared population CV **among positive quantities**. At or above a cutoff the respective dimension is high. Low/low yields smooth, high ADI alone intermittent, high CV² alone erratic, and both high lumpy. An undefined metric gives a missing class. These metrics use total observed demand, including project issues.

## Fit a damped trend

In fixed additive Holt, set `alpha`, `initial_level`, `trend="add"`, `beta` and `initial_trend`. The innovation coefficient on slope satisfies 0 ≤ beta ≤ alpha. With damping enabled, the next prediction equals the closing level plus phi times the closing slope. After observing the innovation, increase this prediction by alpha times the innovation to update the level. The new slope equals phi times its previous value plus beta times the innovation. Each further forecast step damps the projected slope again. Phi zero erases the previous trend. Phi one retains the undamped slope. The fitted level and slope are returned beside the forecasts. Native estimated fits that exhaust the iteration budget report `NOT_CONVERGED`, the iteration limit and a convergence flag.

## Freeze categories at the training cutoff

Add a `categorical_features` mapping to the numeric design. Each factor lists a `reference` label, one `training` label per supplied row and a `future` label per forecast. Treatment coding adds one indicator for each nonreference level seen in positive-weight training rows, in sorted order. The caller supplies any intercept as a numeric design column. A holdout or zero-weight example cannot establish a level for future predictions. An unseen future or reference level returns `ERR_UNKNOWN_CATEGORY`. Residuals are missing for ignored training rows whose level could not be encoded. The `design` output records factor levels and resulting column names. A supplied design contract dates the full feature row, including its factor values.

## Stop new demand at a known discontinuation

The optional `discontinuation` record describes the last sales forecast's information set using `effective_period` and `known_at`. An effective period of 6 means the first zero forecast is at index 6. A notice published after the last observed bucket has no effect on that origin. The underlying Croston, SBA or TSB demand states continue to describe the history. Service demand after end of sales can be modelled as a separate demand series.

## Score overlapping forecasts and reserved capacity

Set `percentage_metrics` to true to return MAPE in percent over nonzero actuals at each horizon. The output shows the contributing count and the number of excluded zero actuals. All-zero or immature groups have a missing MAPE. Forecasts from different origins can target the same calendar period. The `overlap` summary counts mature forecasts, distinct target periods and distinct target periods appearing more than once. Each origin's forecast contributes to its own horizon score. The counts also show how many distinct realized outcomes underlie those scores.

Before valuing a marginal capacity option, pass any binding `existing_reservations` with unique IDs and quantities in the same optional pool. An option pool of 10 with 4 already reserved leaves 6 for potential exercise in each scenario. Existing bookings above the pool return `ERR_CAPACITY_OVERBOOKED`.

## Score a frozen seasonal ETS forecast

Set `score_holdout` to true to score the first `horizon` outcomes following `training_cutoff`. The training prefix alone sets states, parameter estimates and forecasts. A complete holdout is required. `holdout.errors` uses forecast minus actual. `mae` and `rmse` give the mean absolute error and the square root of the mean squared error in demand units. Later observations beyond the scored horizon are ignored. The criterion estimates the specified model and scores that single frozen forecast, without refitting at each holdout date.

For ETS(A,N,A) with two seasons, fix the initial level at 10 and phase effects at 0 and 2. In the native parameter names `initial_seasonal.0` is 2 and `initial_seasonal.1` is 0, in reverse order of initial phase. Set `smoothing_level` bounds to `[0.5, 0.5]`, `initial_level` to `[10,10]` and the respective seasonal state bounds to `[2,2]` and `[0,0]`. Estimate `smoothing_seasonal` in `[0.05, 0.48]`. For the four training values 12, 12, 12 and 13, the one-step innovations are 2, −1, 1.5−2γ and −0.25+2γ. Minimizing their squared sum gives γ=7/16 and training SSE=5.78125. Forecasts are 12.2734375 and 12.9609375. If actual values are 12 and 14, the holdout MAE is 0.65625. Lowering the permitted upper bound to 0.30 moves the estimate to 0.30. Additive innovations follow the state-space equations of [Hyndman, Koehler, Snyder and Grose](https://doi.org/10.1016/S0169-2070(01)00110-8).

## Inspect the ARIMA training sample

Set `training_artifact` to true to return `training`. `levels` and `design` hold the first `training_cutoff` response observations and corresponding regressor rows. The deterministic column (`constant` or `linear`) precedes the external columns `x1`, `x2`, and so on. With no regressors, each row is an empty array. `differenced_target` and `differenced_design` apply the operator (1−B)^d (1−B^m)^D to every column. `effective_indices` lists the original zero-based times of the resulting rows; the first is d + mD. These are transformed observed data for checking the declared model and regressor rank. State-space estimation still uses the original levels and the model's declared integration orders. Later realized targets or later historical regressor rows have no influence on the artifact. `future_xreg` supplies explicitly known predictors for the forecast horizon. [Hyndman and Athanasopoulos, regression with ARIMA errors](https://otexts.com/fpp3/regarima.html)

## Published forecast errors and covered sales opportunities

For hierarchical reconciliation, supply `node_ids` in the same order as the summing matrix. The result gives each node's reconciled forecast, its change from the base forecast, and the error covariance used by GLS. Bottom-up uses the identified bottom rows. In MinT shrinkage mode, `training={known_at, horizon, records}` accepts records with unique IDs, integer `origin`, `target`, `known_at`, and `errors` keyed by node. The latest published error vector for each origin and target at the chosen horizon enters the sample. The returned IDs identify exactly which vintages were used.

An opportunity can name its `population_id` in the supplied `forecast_population` (rows with id, material and qty). Firm orders can name their earlier `opportunity_id`; the converted offer then contributes zero additional units in all scenarios. If the order has no explicit population, it inherits the quote's population. A competing variant from the same project is incompatible with the known order. A population forecast of 10 with 4 booked units leaves 6 units of residual forecast. Winning another 7 units of covered demand gives a combined 11. Uncovered orders or opportunities do not consume the population. Scenario output shows the known orders, remaining forecast and combined demand.

## Reserve before demand is known

In `reservation_value`, `terms` defines decision days (reservation, cancellation and exercise), the last cancellable day, the exercise expiry, the refundable fee fraction and an optional cancellation charge. The upfront fee is common to all scenarios. `existing_reservations` subtract from the available option volume. Each scenario supplies a demand day, an exercise qualification and two information labels named `cancel_info` and `exercise_info`. Worlds that still look alike at a decision must have the same label. The exercise groups must refine the cancellation groups.

The model chooses one exercise quantity per information group. Every unit exercised incurs the strike and the stated displacement cost. An exercised unit earns its contribution margin only when additional demand can use it in time. Expected profit is piecewise linear in the exercise quantity, so zero and the feasible demand breakpoints suffice to find an optimum. At cancellation the group compares the value of retaining the option to its contractual refund less the cancellation charge. The break-even fee reoptimizes that decision as the fee varies. A fully refundable option with free cancellation can have an unbounded nonnegative break-even fee under this model. Financing costs on the returned deposit would change that result.

For example, four additional units may each earn 6, with a strike of 2. A four-unit order and a zero-demand outcome each have probability one half. Exercising before the demand becomes observable costs 8 in both worlds and earns an expected contribution of 12. The option is worth 4 before the fee. Being able to wait for the demand signal raises this value to 8. At a fee of 6, the two offers have expected net benefits of −2 and +2 respectively.

## Consume forecasts by item and stocking location

Set `population_fields` to an ordered list such as `["item", "location"]` and supply forecast rows carrying those fields, `period` and `qty`. Orders carry the same fields plus a unique `id`. Two forecast rows for the same tuple and period add together. A firm order only consumes a forecast within its tuple. An order for a location without a forecast increases that location's requirement in full. Supply a common ordered calendar for backward or forward consumption. Each population includes order-to-period links and a balance by period. The overall period balance sums these quantities across populations, so inputs must use a common unit for this aggregation.

For a single prefiltered population, a mapping from period to forecast quantity is sufficient. Set `trace` to true to return allocation links even when consumption stays within the due period.

## Fit diagnostics

Set `fit_diagnostics` to true for a regression fit to return the singular values and spectral condition number of the weighted design after encoding and scaling. Leverage is the diagonal of the projection matrix for the positive-weight training rows. The reported one-based training row numbers locate those observations in the input. Large condition numbers can make individual coefficients sensitive to perturbations even when a design has full numerical rank.

For ARIMA, the same option returns standardized one-step innovations after the ordinary and seasonal differencing startup, one-based row numbers, the Gaussian log likelihood, the estimated parameter count and AIC. The driftless random walk uses the observed first differences and their mean square. For a constant random-walk path the fitted variance is zero, so standardized innovations, likelihood and AIC are undefined.

Use `state_history` in an ETS fit to see the one-step fitted value, innovation and updated states for every training observation. Multiplicative errors use relative innovations. To compare a finite, predeclared list of ETS specifications, set `selection` to a record with `fit_cutoff`, `metric` (mae or mse) and `candidates`. Each candidate supplies its id and model arguments. Every model sees only the first fit_cutoff rows; forecasts for the remaining rows through training_cutoff are compared on the same validation window. Ties use ascending candidate ID. The winner is refit on the full training prefix before forecasting. A failed candidate is recorded in the comparison. The observations after training_cutoff stay outside selection and fitting.

In a rolling backtest, set `pipeline` to a model name and optional arguments and target transform. Available models are baseline, ets, arima and linear_trend. At every origin the backtest reconstructs the vintage then available, fits the transform and model on that prefix, and scores mature future observations on the original scale. The standardize transform uses the prefix mean and population standard deviation. The log_median transform exponentiates log-scale forecasts to give conditional medians. Each origin reports its training size, center and scale. The separate inventory replay profiles use their documented ordering policies.

Use `evaluation.target_segments` to label each target period for reporting. `evaluation.outcome_status` distinguishes observed, censored (for example sales during a stockout) and missing realizations. Only observed targets enter bias, MAE, RMSE and MASE. The audit retains excluded forecasts, and lists origins where the visible training history was incomplete. Under the default demand basis, a censored sales observation cannot supply the training demand. Supply origin-known demand vintages or explicitly select training_basis sales to fit recorded sales. For a retrospective fit with replacements or revisions, supply dated observation vintages.

For a baseline forecast, request `configuration` to obtain the method arguments, target periods and the observations used. With implicit period labels the first observation is period zero.

Pass training_window = 3 to fit on the three periods ending at each origin. With observations 40, 2, 4, 6, 8 and origin 3, a linear trend predicts 8 from 2, 4, 6. Only those three periods determine the transformation and the MASE denominator of 2. A missing earlier observation has no effect.
