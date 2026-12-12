\name{demand_forecast_baseline}
\alias{demand_forecast_baseline}
\alias{demand_segment}
\alias{demand_fit_ets}
\alias{demand_fit_arima}
\alias{demand_fit_regression}
\alias{demand_intermittent}
\alias{demand_reconcile}
\alias{demand_backtest}
\alias{demand_offer_scenarios}
\alias{demand_reservation_value}
\title{Forecast demand, reconcile totals and value capacity options}
\description{Estimate or replay explicit statistical models on a training prefix;
plan firm and contingent demand under a declared finite set of scenarios.}
\usage{
demand_segment(history, unit_values, abc_thresholds, criticality,
               variability_policy = NULL, intermittency_policy = NULL,
               value_breakdown = FALSE)
demand_forecast_baseline(series, horizon, method = "last", window = 1L,
                         seasonal_period = 1L, missing_policy = "error",
                         confidence = NULL, innovation_sd = NULL,
                         observation_periods = NULL, period_step = 1L,
                         configuration = FALSE)
demand_fit_ets(series, training_cutoff, horizon, alpha = NULL, initial_level = NULL,
               error = "add", trend = NULL, seasonal = NULL,
    seasonal_periods = NULL,
               damped_trend = FALSE, bounds = NULL, maxiter = 1000L,
    confidence = NULL, initial_trend = NULL, beta = NULL, damping_parameter = NULL,
    score_holdout = FALSE, state_history = FALSE, selection = NULL)
demand_fit_arima(series, training_cutoff, horizon, order = c(0L, 1L, 0L),
                 seasonal_order = c(0L, 0L, 0L, 0L), confidence = 0.95,
                 xreg = NULL, future_xreg = NULL, deterministic = "none",
                  training_artifact = FALSE, fit_diagnostics = FALSE)
demand_fit_regression(design_matrix, target, future_design, weights = NULL,
                      confidence = 0.95, training_cutoff = NULL,
    design_contract = NULL,
                      standardize = NULL, target_transform = "identity",
    backtransform = NULL, categorical_features = NULL, fit_diagnostics = FALSE)
demand_intermittent(series, horizon, method, alpha, beta, initial_size,
                    initial_interval, initial_probability, discontinuation = NULL)
demand_reconcile(base_forecasts, summing_matrix, method = "ols",
                 covariance = NULL, bottom_indices = NULL, nonnegative = FALSE,
                 error_samples = NULL, shrinkage = NULL, node_ids = NULL, training = NULL)
demand_backtest(series, origins, horizons, method = "last", window = 1L,
                seasonal_period = 1L, observation_vintages = NULL,
                predictive_quantiles = NULL, interval = NULL,
    forecast_confidence = NULL,
                inventory_policy = NULL, inventory_replay = NULL,
    percentage_metrics = FALSE, pipeline = NULL, evaluation = NULL,
    training_window = NULL)
demand_offer_scenarios(opportunities, scenarios, firm_orders, forecast_population = NULL)
demand_reservation_value(scenarios, baseline_capacity, option_capacity,
                         reservation_fee, exercise_cost,
    existing_reservations = NULL, terms = NULL)
}
\arguments{
 \item{terms}{Optional reservation_day, cancellation_day, last_cancel_day, exercise_day, expiry_day, refund_fraction and cancellation_charge. Scenarios identify the information available at cancellation and exercise, the demand day and qualification.}
 \item{forecast_population}{Optional rows with id, material and qty. Firm orders and selected opportunities can consume their identified population. A firm order naming its converted opportunity supersedes that opportunity in every scenario.}
 \item{node_ids}{Unique hierarchy row labels. Includes reconciled levels and changes by node and the error covariance used by GLS.}
 \item{training}{Optional MinT error history with known_at, horizon and dated records. Each record identifies origin, target, known_at and errors keyed by node. The most recent available vintage per origin and target enters training.}
 \item{variability_policy, intermittency_policy}{Optional classification thresholds. Population CV across observed periods uses x_max and y_max as inclusive X and Y upper bounds. ADI and squared population CV of positive sizes use adi_cutoff and cv2_cutoff as inclusive high thresholds to classify smooth, intermittent, erratic or lumpy demand.}
 \item{configuration}{Return a reusable baseline specification and observation-to-target mappings. Explicit observation periods also enable this output.}
\item{observation_periods, period_step}{Integer bucket labels with one fixed positive step. A supplied grid returns target periods and the observations used for each point forecast.}
 \item{state_history}{Return each training period's one-step fitted value, innovation and updated ETS level, trend and seasonal state where applicable.}
\item{selection}{Optional finite validation comparison. Supply fit_cutoff, metric (mae or mse), and candidates with unique id and model arguments. The selected candidate is refit on the full training prefix.}
\item{score_holdout}{If true, score the next horizon observations after the ETS forecast has been issued. The holdout result contains actual, forecast minus actual errors, MAE and RMSE. The full requested horizon must have finite observations.}
 \item{training_artifact}{If true, return the original ARIMA training levels and ordered design columns, their ordinary and seasonal differences, and retained zero-based observation indices. Future regressors affect forecasts through the separately supplied future design.}
 \item{initial_trend, damping_parameter}{For fixed additive Holt, initial slope and optional damping in [0,1]. Set trend to add and supply alpha, initial_level and beta. Beta is the slope innovation coefficient between zero and alpha.}
 \item{fit_diagnostics}{For ARIMA return standardized innovations after initial differencing, one-based row numbers, fitted log likelihood, parameter count and AIC. For regression return singular values and spectral condition number of the weighted training design, weighted residual sum of squares, one-based row numbers and diagonal leverages for positive-weight training observations.}
\item{categorical_features}{Named list of factors, each with reference, training and future character labels. Treatment coding learns available levels only from positive-weight rows within the training cutoff.}
 \item{discontinuation}{Optional effective_period and known_at (zero-based). A known end of sales sets new demand to zero in forecasts on or after that period.}
 \item{training_window}{Positive number of periods ending at each origin, used for vintage selection, transformation, fitting and MASE scaling. Each origin must span the full window. The default uses all prior periods including the origin.}
 \item{evaluation}{Optional target_segments and outcome_status vectors aligned with the series. Observed outcomes are scored by segment and horizon. Missing and censored targets are recorded separately.}
\item{pipeline}{Optional origin-specific forecast specification with model (baseline, ets, arima or linear_trend), transform (identity, standardize or log_median) and model arguments. Each fit uses only the history visible at its origin.}
\item{percentage_metrics}{If true, return MAPE in percent excluding zero realized outcomes, counts and target-period overlap at mature horizons.}
 \item{existing_reservations}{Optional list of binding reservations with id and qty previously booked against option_capacity.}
 \item{history, unit_values, abc_thresholds, criticality}{Per-item history, unit
 values, two ascending cumulative value shares and optional criticality by item.
 Each historical value is a quantity, missing value, or a list with qty and stockout. Rows with project_id contribute separately to one-off project value and recurring demand.}
 \item{value_breakdown}{Return observed portfolio value, each item's value share and its cumulative share in descending value order. Ties use item ID. A zero portfolio value gives undefined shares.}
 \item{series, training_cutoff, horizon}{Ordered series, number of training
 observations used by estimation, and number of forecast periods.}
 \item{method}{Baseline method (last, seasonal_naive, moving_average), intermittent
 method (croston, sba, tsb), or reconciliation (ols, wls, mint, bottom_up).}
 \item{innovation_sd, forecast_confidence}{For last or seasonal-naive forecasts,
 request central prediction intervals with confidence. Known innovation standard
 deviation gives Gaussian bounds; otherwise lagged differences in the training
 series estimate variance and a Student pivot uses the number of differences
 as residual degrees of freedom. Backtesting with forecast_confidence reports
 empirical coverage and mean interval score at each horizon.}
 \item{window, seasonal_period, missing_policy}{Historical mean window length,
 seasonal lag and either error or skip_missing. Intermittent methods skip missing observations.}
 \item{alpha, beta, initial_size, initial_interval, initial_probability, initial_level}{
 Supplied smoothing coefficients and pre-sample size, interarrival interval,
 event probability or level. Fixed SES uses alpha and initial_level.}
 \item{error, trend, seasonal, seasonal_periods, damped_trend, bounds, maxiter}{
 ETS component types (add or mul), seasonal cycle length, optional damping,
 named parameter bound pairs and positive optimisation iteration limit.
 Omit alpha and initial_level to estimate smoothing parameters and initial states
 by profiled Gaussian innovation likelihood with native L-BFGS-B. Multiplicative
 components require positive training data. The first seasonal phase is anchored.
 A failed optimisation returns NOT_CONVERGED. For additive-error models with additive or absent trend and season, confidence requests innovation-based intervals. Fixed SES uses a Student pivot. Estimated models condition on fitted parameters and use a Gaussian pivot.}
 \item{order, seasonal_order, confidence}{Nonseasonal ARIMA orders and seasonal
 orders with the cycle length last. Confidence is the central Gaussian or
 Student interval probability.}
 \item{xreg, future_xreg, deterministic}{Optional known external regressors and
 horizon-matched future rows. The deterministic specification adds no term
 (none), a constant column, or a time column starting at one (linear). The design
 must have full rank after differencing.}
 \item{design_contract, standardize, target_transform, backtransform}{Optional dated
 feature names and knowledge dates for each row, distinguishing known future
 covariates from a named scenario. Named columns are standardized using the
 weighted training prefix. For a log target choose median or lognormal_mean.
 The latter uses a conditional variance correction and plugs the fitted
 variance into the mean confidence limits. Individual prediction endpoints
 are transformed directly.}
 \item{design_matrix, target, future_design, weights}{Full-rank numeric regressor
 matrices, response and optional inverse-variance observation weights. Supply the
 intercept column explicitly. Zero weights omit observations from fitting.}
 \item{base_forecasts, summing_matrix, covariance, bottom_indices, nonnegative}{
 Base forecasts for one horizon; full-rank matrix mapping bottom series to all
 levels; positive-definite forecast-error covariance; zero-based bottom row
 indices for bottom_up; and optional nonnegative GLS fit. WLS uses diagonal covariance.}
 \item{error_samples, shrinkage}{For mint_shrink, a training residual matrix
 with time rows and node columns. Supply a shrinkage factor between zero and one,
 or estimate the weight from standardized residual covariance. The target is the
 diagonal of the sample covariance matrix.}
 \item{origins, horizons}{Zero-based indices of the last available observation and
 positive lead times. Mature outcomes are scored using error = forecast minus outcome.
 MASE scales by mean one-period absolute training change at each origin.}
 \item{inventory_policy}{Optional single-decision service trial with opening_stock,
 underage_cost, overage_cost, lot_multiple and minimum_order. At each origin,
 cumulative seasonal random-walk demand over the horizon determines the order
 target at the critical fractile. Realised excess and shortage costs are reported
 independently for each origin and horizon.}
 \item{inventory_replay}{Optional continuous replay for one stocking point and one
 common series of realised, uncensored demand. Supply opening_stock, opening_orders,
 lead_time, protection_periods, lot_multiple, minimum_order, safety_stock,
 control_target, unit_cost, holding_cost, finance_rate, shortage_cost, order_cost
 and shortage_mode (lost_sales or backorder). Optional opening_backlog starts
 an unfilled queue. Optional end_period selects the final period, inclusive.
 The opening snapshot is the close of the first origin. Each opening order
 has id, arrival_day, received_qty and a plan of known_at, due_day and qty
 revisions. Leave both actual receipt fields NULL for orders still unresolved
 at the cutoff. The order needs an initial plan visible at the first origin.
 New orders arrive after the fixed lead time. Receipts precede demand, earlier
 backlog has priority, and review follows fulfilment. Positive gaps are rounded
 up after imposing the minimum order. The forecast target sums the origin-known
 baseline over protection_periods and adds safety_stock. The counterfactual
 uses the fixed control_target. Expected orders count toward position only
 when due after the review and within its protection window. Each period
 charges closing stock at holding_cost plus unit_cost times finance_rate.
 Lost sales incur shortage_cost once; a backlog incurs the charge each period
 it remains outstanding. The final row closes demand without a new order.
 Outputs contain both journals, open commitments, service and cost totals,
 and forecast minus control cost. The decision_inputs ledger records the visible
 observation period, publication period and weight behind each review. Acquisition, in-transit financing and
 terminal salvage are outside this comparison.}
 \item{observation_vintages, predictive_quantiles, interval}{Optional historical
 versions of observations with period, known_at and value. The latest known version
 at each origin determines training. Optional origin, horizon, known_at and quantiles
 records provide forecasts issued at or before each origin, evaluated using pinball
 loss and inclusive coverage for the requested interval probability pair.}
 \item{opportunities, scenarios, firm_orders}{Opportunity rows with id, material, qty,
 group; joint scenario rows with id, weight and selected IDs; firm orders with id,
 material and qty. For reservation valuation each scenario instead has demand,
 unit_margin and displacement_per_unit. Weights must sum to one. Capacity, fee
 and existing bookings are fixed before the scenario is observed.}
 \item{baseline_capacity, option_capacity, reservation_fee, exercise_cost}{Preexisting
 capacity, extra capacity, unconditional reservation fee and exercise cost per unit.}
}
\value{A calculation result. Value records the point forecasts and fitted quantities,
error metrics or scenario-specific quantities and benefit amounts. Regression
returns confidence and prediction intervals; ARIMA reports forecast intervals
and the estimated innovation variance. Forecast intervals are conditional on fitted parameters.}
\examples{
demand_forecast_baseline(c(3, 5, 4), 2L)$value
demand_fit_ets(c(2, 4, 8), 3L, 1L, 0.5, 2)$value
# The last supplied training row was released after the historical decision.
contract <- list(feature_names=c("intercept","load"), as_of=3L,
                 training_known_at=c(0L,1L,2L,5L), future_known_at=3L,
                 future_source="scenario", scenario_id="high-load")
reg <- demand_fit_regression(cbind(1,0:3),c(2,5,8,90),matrix(c(1,4),nrow=1),
         training_cutoff=3L, design_contract=contract, standardize="load")
reg$value$forecast
}
