# Supply chain method guide

The examples use local synthetic records. Each topic shows the public call, the supported calculation and a working input record. The example loader returns a fresh object. Inspect the result status and its diagnostics before using its value.

Commercial inputs use decimal strings. Time-indexed profiles use whole working days. Historical and regulatory profiles that specify ISO dates use half-open effective and knowledge intervals. The JSON files preserve missing values, identifiers and units.

## Contents

- [Data quality, units and material ledgers](#data)
- [Service performance and working capital](#metrics)
- [Demand and uncertainty](#demand)
- [Bills of material and configuration](#bom)
- [Material and distribution planning](#planning)
- [Inventory policy and service](#inventory)
- [Multi-echelon stock](#multiechelon)
- [Order promising](#promise)
- [Scarcity and allocation](#allocation)
- [Finite capacity and scheduling](#schedule)
- [Project timing](#project)
- [Network flows and locations](#network)
- [Sourcing and supplier decisions](#sourcing)
- [Commercial procurement](#procurement)
- [Contribution, cash and recovery](#economics)
- [Disruption and recovery](#resilience)
- [Decision analysis under uncertainty](#scenarios)
- [After-sales service](#service)
- [Emissions accounting](#emissions)
- [Dated trade and evidence profiles](#trade)

<a id="data"></a>

## Data quality, units and material ledgers

### data.validate

Validate local records using schema fields, primary keys and foreign-key tuples.

A field spec has type (string, decimal, integer, boolean or date) and optional
nullable, nonnegative or integral flags. Each contract has key and fields.
Use ordered fields and target_fields plus target_table for a composite reference.
An entirely absent nullable reference is allowed. A partly missing tuple is incomplete.

```r
case <- scmopencore::example_input("data.validate")
result <- do.call(scmopencore::data_validate, case)
print(result[c("status", "value")])
```

Input fields: `tables`, `contracts`.

Example status: `VIOLATION`.

### data.unit_convert

Convert mass or volume with an optional positive cross-dimensional density.

A conversion_context selects the exact material and lot at as_of and known_at.
Its records use the data.asof intervals and carry a value with kg_per_piece
and/or density_kg_per_l. EA denotes pieces. A null lot selects material-level
records only. The output identifies the version used.

Internal ratios are exact. Recurring outputs use 40 significant digits.
Optional decimal_places (0–12) rounds half away from zero and records
the signed remainder in the target unit, equal to exact minus rounded.

```r
case <- scmopencore::example_input("data.unit_convert")
result <- do.call(scmopencore::data_unit_convert, case)
print(result[c("status", "value")])
```

Input fields: `qty`, `from_uom`, `to_uom`, `density_kg_per_l`.

Example status: `OK`. Quantities: qty = 1.25, uom = KG.

### data.asof

Select the single version effective and known on the supplied ISO calendar dates.

```r
case <- scmopencore::example_input("data.asof")
result <- do.call(scmopencore::data_asof, case)
print(result[c("status", "value")])
```

Input fields: `records`, `as_of`, `known_at`.

Example status: `OK`. Quantities: record_id = R1, value = 100.

### data.replay_inventory

Replay dated movements, linked commitments and transfers without double deduction.

Opening maps locations to on-hand quantities or to on_hand, blocked and
named commitments. Each ordinary event has
id, day, known_day, sequence, location, kind and qty. Use commitment_id
for reservations or releases and transfer_id for dispatch and receipt.
A reverse event names one visible prior event in reverses and restores its
exact original movement, entitlement and transit quantities once.
For mixed ownership, declare pools per location with owner, withdrawable,
on_hand and optional blocked and commitments. Every movement then identifies
its pool. Physical totals include consignment stock. Available quantities
use only pools with withdrawal rights. A return_to_owner event releases
restricted stock to its owner. A physical transfer preserves ownership
and rights and requires custody_transfer_authorized when restricted.

```r
case <- scmopencore::example_input("data.replay_inventory")
result <- do.call(scmopencore::data_replay_inventory, case)
print(result[c("status", "value")])
```

Input fields: `opening`, `cutoff`, `known_at`, `events`.

Example status: `OK`.


<a id="metrics"></a>

## Service performance and working capital

### metrics.service

Count complete orders and lines at their due dates. Exclude right-censored orders.

Each line has id, order_id, qty and a date field selected by date_basis.
Deliveries have unique id, line_id, qty and day. Overdeliveries do not
compensate for late or short deliveries on another line. A visible
cancel_delivery invalidates one original delivery; a physical return
reduces fulfillment on its own day. A line cancelled by its due date is
removed from the OTIF denominator; a late cancellation closes backlog
without erasing the missed due date. quantity_tolerance is absolute.

```r
case <- scmopencore::example_input("metrics.service")
result <- do.call(scmopencore::metrics_service, case)
print(result[c("status", "value")])
```

Input fields: `lines`, `deliveries`, `observation_day`.

Example status: `OK`. Quantities: observed_lines = 2, observed_orders = 1, line_otif = 0.5, order_otif = 0.

### metrics.working_capital

Integrate piecewise-constant balances on [start,end); use purchases as the DPO basis.

Balance snapshots have day, inventory, receivables and payables; a snapshot
on or before start is required. Flow totals refer to the same period. In
qualified mode each active snapshot and flow {amount, valuation_basis}
must share the stated valuation basis. Inventory turnover is the period
COGS divided by average inventory. Use cogs_proxy only by explicit choice.

```r
case <- scmopencore::example_input("metrics.working_capital")
result <- do.call(scmopencore::metrics_working_capital, case)
print(result[c("status", "value")])
```

Input fields: `start_day`, `end_day`, `balances`, `sales`, `cogs`, `purchases`.

Example status: `OK`. Quantities: dio = 4, dso = 2, dpo = 3, ccc = 3.


<a id="demand"></a>

## Demand and uncertainty

[Worked examples and input contracts](DEMAND_LIFECYCLE.md)

### demand.segment

Rank observed demand value, retaining zero demand, censorship and criticality separately.

ABC uses two cumulative-share cutoffs and the share before the next item.
Equal values sort by item ID. CV is population SD / mean; ADI uses observed
periods / positive periods. Missing and stockout-censored rows are excluded.
A row with project_id assigns its entire observed quantity to a one-off
project. ABC retains that value. project_demand separates the recurring
quantity per observed period and the project contribution.

```r
case <- scmopencore::example_input("demand.segment")
result <- do.call(scmopencore::demand_segment, case)
print(result[c("status", "value")])
```

Input fields: `history`, `unit_values`, `abc_thresholds`, `criticality`.

Example status: `OK`.

### demand.forecast_baseline

Extend last, seasonal-naive or fixed historical-window mean observations.

None means missing. With skip_missing each seasonal phase searches only
the same observed phase; a phase with no usable history is an error.
observation_periods optionally labels every bucket with an integer period.
The grid must advance by period_step between adjacent buckets. The response
then traces the samples used by each point forecast.
Optional intervals for a complete (seasonal) random walk assume independent
zero-mean Gaussian increments with one common variance. Known innovation_sd
uses a normal quantile. Otherwise estimate mean squared lagged differences
and use a Student t predictive pivot with n minus seasonal period degrees
of freedom, conditional on the initial observation in every phase.

```r
case <- scmopencore::example_input("demand.forecast_baseline")
result <- do.call(scmopencore::demand_forecast_baseline, case)
print(result[c("status", "value")])
```

Input fields: `series`, `horizon`, `method`, `seasonal_period`, `missing_policy`.

Example status: `OK`.

### demand.fit_ets

Fit an explicit ETS specification on the first training_cutoff observations.

Supplying alpha and a known initial level selects exact fixed-parameter SES.
For fixed additive Holt supply initial_trend and the innovation coefficient
beta (0 <= beta <= alpha). damped_trend=True uses damping_parameter in
[0,1], including immediate trend extinction and an undamped boundary.
Otherwise estimate the specified components by native statsmodels likelihood
with estimated initial states. Optional marginal intervals for additive
level, trend and seasonal components propagate future innovation variance
from the training residuals. Fitted-model limits condition on smoothing
parameters and initial states. Fixed SES uses a finite-sample t pivot.

```r
case <- scmopencore::example_input("demand.fit_ets")
result <- do.call(scmopencore::demand_fit_ets, case)
print(result[c("status", "value")])
```

Input fields: `series`, `training_cutoff`, `horizon`, `alpha`, `initial_level`.

Example status: `OK`. Quantities: level = 4, sse = 16.

### demand.fit_arima

Fit an explicit ARIMA/SARIMA order to a training prefix and return Gaussian forecast intervals.

For a driftless random walk variance is mean squared first difference.
Other orders use Gaussian state-space maximum likelihood with stationarity
and invertibility enforced. Optional deterministic regression columns are
ones ("constant") or elapsed periods starting at one ("linear"). The
latter continues across the forecast horizon without an implicit intercept.
External regressors must include their known future rows. The design must
retain full column rank after ordinary and seasonal differencing.
No search over orders is performed.

```r
case <- scmopencore::example_input("demand.fit_arima")
result <- do.call(scmopencore::demand_fit_arima, case)
print(result[c("status", "value")])
```

Input fields: `series`, `training_cutoff`, `horizon`, `order`.

Example status: `OK`. Quantities: innovation_variance = 4.

### demand.fit_regression

Fit OLS or inverse-variance weighted least squares on an explicit full-rank design.

Include the intercept as a separate design column if needed. Weight zero
omits the training observation. Future individual-observation intervals use
unit future weight. Intervals assume independent Gaussian residual errors.
An optional design contract supplies feature names, decision-time provenance,
and known or scenario sources for future features. Training_cutoff counts
prefix rows. Named features are standardized from positive-weight training
rows only. A log response requires median or lognormal_mean retransformation.
Conditional lognormal mean intervals plug in the fitted innovation variance;
individual prediction limits transform the fitted log-scale endpoints.
Coefficients and residuals refer to the fitted response and design scales.
categorical_features appends treatment indicators for each named factor
(reference, training, future). Positive-weight training rows determine
the allowed levels. Unknown future categories return ERR_UNKNOWN_CATEGORY.

```r
case <- scmopencore::example_input("demand.fit_regression")
result <- do.call(scmopencore::demand_fit_regression, case)
print(result[c("status", "value")])
```

Input fields: `design_matrix`, `target`, `future_design`.

Example status: `OK`. Quantities: rank = 2, df_residual = 2.

### demand.intermittent

Update Croston, SBA or TSB demand states over observed periods only.

Initial states refer to the end of the preceding period; the elapsed
interval resets to zero at that boundary. Beta smooths interarrival periods
or event probabilities. A discontinuation with effective_period and known_at
caps future new demand at zero from its effective period when known at the
last observation. Both fields use zero-based series periods.

```r
case <- scmopencore::example_input("demand.intermittent")
result <- do.call(scmopencore::demand_intermittent, case)
print(result[c("status", "value")])
```

Input fields: `series`, `horizon`, `method`, `alpha`, `beta`, `initial_size`, `initial_interval`, `initial_probability`.

Example status: `OK`.

### demand.reconcile

Reconcile a single forecast horizon with explicit summing and error matrices.

'mint' uses a supplied positive definite covariance. 'wls' uses a supplied
diagonal variance matrix. 'mint_shrink' estimates covariance using centered
historical one-step forecast errors, shrinking sample correlations toward
zero and retaining the variances. Optional shrinkage fixes the weight on
the diagonal target. 'bottom_up' selects explicitly indexed unit rows.
Optional nonnegativity in GLS is enforced by constrained least squares.

```r
case <- scmopencore::example_input("demand.reconcile")
result <- do.call(scmopencore::demand_reconcile, case)
print(result[c("status", "value")])
```

Input fields: `base_forecasts`, `summing_matrix`, `method`.

Example status: `OK`.

### demand.backtest

Replay origins (zero-based last-known indices) on an equally spaced complete series.

Positive error means overforecast. MASE scales each error against that
origin's mean absolute one-period training difference and is undefined for
a horizon if any constituent scale is zero. Only mature horizons are scored.
Optional observation vintages replace each training prefix with the latest
observations known at its own origin. The supplied final series defines
realized outcomes. Optional origin-known predictive quantiles add pinball
loss per probability and coverage for a declared inclusive interval.
Alternatively forecast_confidence generates (seasonal) random-walk intervals
within every historical origin and scores coverage and mean interval score.
An inventory_policy scores independent one-order protection periods under
the same stock, cost and legal lot rule at every origin. The order rounds
the seasonal cumulative-demand quantile up to a feasible lot. Realized
overage/shortage costs are normalized per trial for each horizon.
inventory_replay instead carries a single stocking point forward from the
closing snapshot at the first origin. Forecast and fixed-target rules see
the same receipts and revisions. Each subsequent period receives stock,
clears prior backorders, meets demand, charges closing stock and shortage
and then orders on a review origin. Financing uses unit cost and the
supplied per-period rate. The final cutoff reports open commitments.
The two inventory evaluations can also be requested together. percentage_metrics
scores MAPE in percent over nonzero realized outcomes for each horizon and
reports zero counts plus overlap in the mature target periods.

```r
case <- scmopencore::example_input("demand.backtest")
result <- do.call(scmopencore::demand_backtest, case)
print(result[c("status", "value")])
```

Input fields: `series`, `origins`, `horizons`.

Example status: `OK`.

### demand.offer_scenarios

Validate joint scenario weights and mutually exclusive whole-order variants.

```r
case <- scmopencore::example_input("demand.offer_scenarios")
result <- do.call(scmopencore::demand_offer_scenarios, case)
print(result[c("status", "value")])
```

Input fields: `firm_orders`, `opportunities`, `scenarios`.

Example status: `OK`.

### demand.consume_forecast

Combine firm orders and remaining forecast within one explicitly matched population.

By default a firm order consumes its own bucket. For cross-period windows
supply the complete ordered list of periods. Match same period, then nearest
eligible prior/future buckets in the chosen direction. Earlier due orders
precede later orders; ID resolves equal dates. Optional cancelled=True
excludes a cancelled order. Repeated IDs are rejected.

```r
case <- scmopencore::example_input("demand.consume_forecast")
result <- do.call(scmopencore::demand_consume_forecast, case)
print(result[c("status", "value")])
```

Input fields: `forecasts`, `orders`.

Example status: `OK`. Quantities: total_requirement = 190.

### demand.reservation_value

Value a single capacity option on excess demand with exogenous joint scenarios.

The common fee is paid before demand is known. Exercise is optional in
each scenario. Contribution and displacement cost are both per unit.
Existing reservations with id and qty consume the same option capacity.

```r
case <- scmopencore::example_input("demand.reservation_value")
result <- do.call(scmopencore::demand_reservation_value, case)
print(result[c("status", "value")])
```

Input fields: `scenarios`, `baseline_capacity`, `option_capacity`, `reservation_fee`, `exercise_cost`.

Example status: `OK`. Quantities: break_even_fee = 3, expected_net_benefit = -1.


<a id="bom"></a>

## Bills of material and configuration

### bom.validate_dag

Check all active directed edges including disconnected parts; optionally return a stable cycle witness.

Supply bare parent/child pairs or named edges with optional half-open
valid_from/valid_to and known_from/known_to model-day intervals. An explicitly
marked external_return relation is excluded from the component graph.

```r
case <- scmopencore::example_input("bom.validate_dag")
result <- do.call(scmopencore::bom_validate_dag, case)
print(result[c("status", "value")])
```

Input fields: `edges`.

Example status: `OK`. Quantities: acyclic = True.

### bom.explode

Propagate demand through active levels, accumulating shared leaves in exact rational units.

Effective and known intervals are half-open. Each edge has a positive
coefficient and explicit loss (0 <= s < 1) or additive (s >= 0) scrap.
Optional trace records each contributing root-to-leaf path. Rounding is
deferred to decimal rendering at the output boundary.

```r
case <- scmopencore::example_input("bom.explode")
result <- do.call(scmopencore::bom_explode, case)
print(result[c("status", "value")])
```

Input fields: `root`, `qty`, `edges`.

Example status: `OK`.

### bom.select_configuration

Filter complete configurations by effective dates and three-valued joint requirements.

```r
case <- scmopencore::example_input("bom.select_configuration")
result <- do.call(scmopencore::bom_select_configuration, case)
print(result[c("status", "value")])
```

Input fields: `candidates`, `facts`, `as_of`.

Example status: `OK`. Quantities: best = C.

### bom.change_impact

Reconcile a revised bill against usable existing items and ordered qualified conversions.

Each factor expresses target units delivered by one source unit. Conversion
is divisible. Identity reuse precedes directed conversions; the listed rule
order is an explicit disposition policy. With execution, compare the original
and revised project on the same installed stock, open purchase orders and
commercial rights. Price residual procurement, approved work, incurred
costs and future cash separately. See the installed ENGINEERING_CHANGES.md.

```r
case <- scmopencore::example_input("bom.change_impact")
result <- do.call(scmopencore::bom_change_impact, case)
print(result[c("status", "value")])
```

Input fields: `old_requirements`, `new_requirements`, `available`, `reuse_rules`.

Example status: `OK`.

### bom.pegging

Trace compatible divisible supply to dated demands and their parent causes.

Reserve all fixed_links (id, demand_id, supply_id, qty) before discretionary
FIFO. Validate aggregate frozen quantities, timing, revision, owner, location
and qualification. An unresolved qualification makes the binding conditional.
When present, parent_id on a demand establishes its root-to-leaf cause path.

```r
case <- scmopencore::example_input("bom.pegging")
result <- do.call(scmopencore::bom_pegging, case)
print(result[c("status", "value")])
```

Input fields: `demands`, `supplies`.

Example status: `OK`.


<a id="planning"></a>

## Material and distribution planning

### planning.mrp

Net single-item requirements by working bucket and offset rounded receipts into releases.

Working days are ordered model-day indices. Lead time is measured in listed
buckets. Past-due releases remain exceptions and receipts are conditional
on resolving them. Pass material-indexed inputs and active BOM edges for
multilevel MRP. Each parent release creates child gross requirements.
Overdue releases are traced and enter child netting at the first period.
Dated bills apply at release using information visible at known_at. Firm
orders retain both dates and may pin a known revision. An inclusive
freeze defers new releases. List materials in require_bom_coverage to
report a missing active bill when a positive release needs that bill.

```r
case <- scmopencore::example_input("planning.mrp")
result <- do.call(scmopencore::planning_mrp, case)
print(result[c("status", "value")])
```

Input fields: `demand`, `scheduled_receipts`, `initial_stock`, `lead_time`, `minimum_lot`, `lot_multiple`, `safety_stock`, `working_days`.

Example status: `OK`.

### planning.wagner_whitin

Exact uncapacitated lot-sizing DP with nonnegative period costs and no backlogging.

Setup is due each period with a positive order. Holding cost applies to
end-of-period on-hand stock, including unused opening stock in the last
period. Equal costs prefer the earliest last replenishment.

```r
case <- scmopencore::example_input("planning.wagner_whitin")
result <- do.call(scmopencore::planning_wagner_whitin, case)
print(result[c("status", "value")])
```

Input fields: `demand`, `setup_cost`, `holding_cost`.

Example status: `OK`. Quantities: total_cost = 11, setup_cost = 5, holding_cost = 6.

### planning.capacitated_lot

Plan integer production under period capacities and fixed terminal inventory.

Optional search accepts node_limit and/or time_limit_seconds. One shared
budget covers an ordered finite integer search over all scenario decisions.
Inspect search.termination, nodes, objective_lower_bound, incumbent_cost,
absolute_gap and optimal. FEASIBLE retains a replayed complete plan on a
limit. NOT_SOLVED means no feasible incumbent was found before the limit.
The elapsed-time check is cooperative at tree-node boundaries.

Request bound_details to trace each activation limit to physical capacity,
available units and horizon balance, with downward lot-grid rounding.
Minimizes setup plus quantity-dependent production plus end-stock holding
costs. A single item uses dynamic programming. With demands keyed by item,
a shared-resource MILP enforces whole production multiples, minimum runs,
unit and setup capacity loads, a shared family activation cost/load once per
active family and period, optional externally available production
quantities and frozen item-period production. Integer component coefficients
relate each parent run to its required inputs. A component can be issued
from beginning inventory and current external receipts. An internal run
replenishes component stock for subsequent periods. Ties minimize the production
vector ordered by item and then period. Optional weighted scenarios and
refining information sets impose identical production decisions before a
reveal. The resulting integer policy minimizes expected total cost and is
feasible in every scenario. These are aggregate-period plans.

```r
case <- scmopencore::example_input("planning.capacitated_lot")
result <- do.call(scmopencore::planning_capacitated_lot, case)
print(result[c("status", "value")])
```

Input fields: `demand`, `capacity`, `setup_cost`, `unit_cost`, `holding_cost`.

Example status: `OK`. Quantities: total_cost = 10.

### planning.drp

Plan finite, single-source distribution trees and replay shipments against source stock.

Receipts precede local demand, then outward transfers sorted by lane ID.
Unmet external demand is lost. No external supply is inferred for roots.
Requests reserve the latest admissible shipment dates subject to daily lane
capacities, permitting early shipment. All lead times are whole periods.
Optional stock_lots split opening quantities by local-use and outbound
lane permissions. A permitted transfer conveys disposal rights on arrival.

```r
case <- scmopencore::example_input("planning.drp")
result <- do.call(scmopencore::planning_drp, case)
print(result[c("status", "value")])
```

Input fields: `demand`, `opening`, `lanes`.

Example status: `OK`.


<a id="inventory"></a>

## Inventory policy and service

### inventory.eoq

Minimise ordering plus cycle-stock cost. Supply an annual rate for EPQ.

```r
case <- scmopencore::example_input("inventory.eoq")
result <- do.call(scmopencore::inventory_eoq, case)
print(result[c("status", "value")])
```

Input fields: `annual_demand`, `order_cost`, `annual_holding_cost`.

Example status: `OK`. Quantities: qty = 100, annual_relevant_cost = 600.

### inventory.feasible_lot

Minimise annual ordering and cycle-stock costs on legal EOQ or finite-rate EPQ lots.

```r
case <- scmopencore::example_input("inventory.feasible_lot")
result <- do.call(scmopencore::inventory_feasible_lot, case)
print(result[c("status", "value")])
```

Input fields: `annual_demand`, `order_cost`, `annual_holding_cost`, `moq`, `multiple`, `max_qty`.

Example status: `OK`. Quantities: qty = 30, annual_relevant_cost = 195.

### inventory.safety_stock

Independent random-sum moments or the exact quantile of a finite protection-period distribution.

In the discrete profile supply protection_distribution and service_probability
only. Order up to the smallest quantity whose cumulative probability reaches
the target. For correlated demand and replenishment time, supply weighted
protection_paths with id, prob, lead_days and daily_demand. Each path covers
lead_days plus the common review_days. Choose a cycle service probability
or a target share of units met from initial stock in this single period.
A fill rate target requires an explicit grid of feasible stock levels.
Safety stock is measured relative to mean demand during protection.
For independent stationary increments, time_profile="continuous_increments"
admits fractional working periods. calendar_hours converts lead and review
durations using the supplied number of working hours per demand period.

```r
case <- scmopencore::example_input("inventory.safety_stock")
result <- do.call(scmopencore::inventory_safety_stock, case)
print(result[c("status", "value")])
```

Input fields: `mean_daily_demand`, `sd_daily_demand`, `mean_lead_days`, `sd_lead_days`, `z`, `iid_demand`, `independent_lead`.

Example status: `OK`. Quantities: variance = 100, safety_stock = 30, reorder_point = 46.

### inventory.newsvendor

Minimise one-period shortage and excess cost for discrete or specified continuous demand.

Marginal costs are nonnegative and at least one must be positive. With free
continuous nonnegative stock the smallest minimiser is zero when shortage
has no cost. With zero overage cost it is the largest positive-mass demand.
A supplied quantity grid selects the smallest feasible cost minimiser.
Request detail to report expected shortage and excess separately in units.
A demand mapping with family uniform, piecewise_uniform or exponential
selects a continuous nonnegative law. Continuous detail additionally
reports expected demand, both cost components and achieved service.

```r
case <- scmopencore::example_input("inventory.newsvendor")
result <- do.call(scmopencore::inventory_newsvendor, case)
print(result[c("status", "value")])
```

Input fields: `demand`, `underage_cost`, `overage_cost`.

Example status: `OK`. Quantities: qty = 20, critical_fractile = 0.8, expected_cost = 24.

### inventory.policy

Simulate one material using sQ, sS or periodic RS with explicit ownership and expiry.

At each period start: receive, expire, clear backorders, then serve current
demand. End-of-day reviews use on-hand plus entitled pipeline less backlog.
sQ orders one fixed batch per eligible review; sS and RS order up to S.
A lot is usable strictly before expiry_day. Order lead is at least one day.
Open balances are passed by value; no transaction is recorded externally.

```r
case <- scmopencore::example_input("inventory.policy")
result <- do.call(scmopencore::inventory_policy, case)
print(result[c("status", "value")])
```

Input fields: `demand`, `opening_lots`, `receipts`, `policy`, `parameters`, `lead_times`, `shortage_mode`, `issuing`, `review_days`.

Example status: `OK`.

### inventory.service_metrics

Measure immediate unit fill rate and the fraction of complete shortage-free review cycles.

Supply inclusive cycle-ending trace days explicitly. A trailing unfinished
cycle contributes to total fill, and is omitted from the cycle numerator
and denominator. Zero demand or zero complete cycles yield null ratios.

```r
case <- scmopencore::example_input("inventory.service_metrics")
result <- do.call(scmopencore::inventory_service_metrics, case)
print(result[c("status", "value")])
```

Input fields: `trace`, `cycle_ends`.

Example status: `OK`. Quantities: fill_rate = 0.75, cycle_service = 0.5, complete_cycles = 2, total_demand = 4.

### inventory.discount_lot

Evaluate integer lot multiples under all-units or incremental piecewise purchase pricing.

The first tier starts at unit 1. In incremental pricing each numbered unit
receives its own tier price. Capital holding uses mean acquisition cost
per unit times the annual rate, on average cycle stock Q/2. Each tier
needs one exact adjacent-cost comparison at its constrained optimum;
the algorithm does not enumerate every quantity through the maximum.

```r
case <- scmopencore::example_input("inventory.discount_lot")
result <- do.call(scmopencore::inventory_discount_lot, case)
print(result[c("status", "value")])
```

Input fields: `annual_demand`, `order_cost`, `holding_rate`, `price_tiers`, `model`, `moq`, `multiple`, `max_qty`.

Example status: `OK`. Quantities: qty = 4, total_cost = 84, unit_cost = 7.


<a id="multiechelon"></a>

## Multi-echelon stock

### multiechelon.echelon_stock

Sum entitled downstream stock and internal in-transit lots once, less external backorders.

Edges point from supplying to receiving nodes. A transit lot belongs to the
echelon when both endpoints are members. Stock and transit records contain
unique physical IDs and an explicit boolean disposal_right.

```r
case <- scmopencore::example_input("multiechelon.echelon_stock")
result <- do.call(scmopencore::multiechelon_echelon_stock, case)
print(result[c("status", "value")])
```

Input fields: `root`, `edges`, `inventory`, `transit`, `external_backorders`.

Example status: `OK`. Quantities: echelon_stock = 8, on_hand = 7, in_transit = 3.

### multiechelon.risk_pooling

Compare pooled and separate protection stocks on a common service basis.

Supply means and covariance for a common-factor moment comparison. For
discrete service probabilities, each scenario contains demand at every
location. Optional pooled_demand on every scenario accounts for changed
exposure duration. The shared holding charge applies to full target stock.
Access costs are stated for the same evaluation period as that charge.
Optional customer_delivery compares each separate and pooled delivery
time to that customer's inclusive promise before declaring eligibility.

```r
case <- scmopencore::example_input("multiechelon.risk_pooling")
result <- do.call(scmopencore::multiechelon_risk_pooling, case)
print(result[c("status", "value")])
```

Input fields: `means`, `covariance`, `weights`, `service_factor`.

Example status: `OK`. Quantities: pooled_mean = 30, pooled_variance = 0, pooled_safety_stock = 0, separate_safety_stock = 4.

### multiechelon.guaranteed_service

Optimize integer promised service times on a supply tree with bounded demand curves.

With parents edges, solve an assembly DAG by frontier dynamic programming.
demand_basis='external' propagates local external bounds using BOM coefficients.
In the tree profile each stage has at most one parent, fixed processing_time, feasible outbound
service_times, mean_demand per period, holding_cost and demand_bound indexed
by exposure length. Roots have an exogenous inbound_service. The safety
stock is max(0, bound[exposure] - mean * exposure). Stock is costed once per stage.

```r
case <- scmopencore::example_input("multiechelon.guaranteed_service")
result <- do.call(scmopencore::multiechelon_guaranteed_service, case)
print(result[c("status", "value")])
```

Input fields: `stages`.

Example status: `OK`. Quantities: holding_cost = 3.

### multiechelon.rebalance

Optimize one-wave stock transfers against explicitly protected positions at each node.

Supply dated={} for multi-hop whole-lot transfers and terminal constraints;
see guide/MULTIECHELON_NETWORKS.md. In the one-wave profile
all demand shares a common due date; only lanes with an explicit timely
and eligible flag can serve deficits. No intermediate transshipment or
stock recycling is allowed. Unused surplus and residual shortfall are priced
separately in a balanced integer transportation formulation.

```r
case <- scmopencore::example_input("multiechelon.rebalance")
result <- do.call(scmopencore::multiechelon_rebalance, case)
print(result[c("status", "value")])
```

Input fields: `opening`, `demand`, `protected`, `lanes`, `shortage_cost`.

Example status: `OK`. Quantities: total_cost = 24, without_transfer_cost = 40.


<a id="promise"></a>

## Order promising

### promise.atp

Find the largest additional promise preserving every existing dated commitment.

Opening stock is already free of prior reservations. Mark a commitment
included_in_opening=True only if its complete quantity was deducted from
that opening balance. Net-day and receipts-first dispatch after receipts.
Commitments-first dispatches before same-day receipts. With basket, opening
and protection map labeled material-location pools to quantities. Each
movement names a pool, and each complete basket consumes its declared
coefficients simultaneously. Detail reports existing protection shortfalls at
every dispatch cutoff, including days before the proposed promise.

```r
case <- scmopencore::example_input("promise.atp")
result <- do.call(scmopencore::promise_atp, case)
print(result[c("status", "value")])
```

Input fields: `initial_free_qty`, `protected_qty`, `promise_day`, `horizon_day`, `receipts`, `commitments`.

Example status: `OK`. Quantities: max_additional_qty = 2.

### promise.ctp

Schedule a whole request under finite material, execution and operation clearances.

Materials are issued at operation start, after same-day receipts. A dated
gate must be known by known_at and cover the full processing interval.
With alternatives, common operations are protected existing work. Fixed
starts/modes and latest_finish keep promised execution commitments. Each
qualified alternative adds a complete route and optional multilevel kits
charged at named operation starts. Earliest completion precedes route cost
and ID. A still-undetermined route leaves overall comparison conditional.

```r
case <- scmopencore::example_input("promise.ctp")
result <- do.call(scmopencore::promise_ctp, case)
print(result[c("status", "value")])
```

Input fields: `operations`, `capacities`, `material_demand`, `opening`, `receipts`, `gates`.

Example status: `OK`. Quantities: finish_day = 4, optimal = True.

### promise.prerequisites

Evaluate dated AND/OR evidence for every part of an intended execution interval.

Evidence IDs identify individual records. Optional fact_id groups multiple
assertions for one requirement. A current approval and refusal covering
the same instant require REVIEW. A continuous run of adjacent approvals
can cover an operation. The end day is exclusive. A missing proof remains
undetermined, while an expired known approval fails the requested window.
Optional detail shows relevant missing actions, evidence IDs and owners.

```r
case <- scmopencore::example_input("promise.prerequisites")
result <- do.call(scmopencore::promise_prerequisites, case)
print(result[c("status", "value")])
```

Input fields: `requirements`, `evidence`, `as_of`, `known_at`.

Example status: `UNDETERMINED`.

### promise.compare_variants

Rank qualified, equivalent complete variants and identify the nondominated alternatives.

```r
case <- scmopencore::example_input("promise.compare_variants")
result <- do.call(scmopencore::promise_compare_variants, case)
print(result[c("status", "value")])
```

Input fields: `variants`.

Example status: `OK`. Quantities: best = A.


<a id="allocation"></a>

## Scarcity and allocation

### allocation.optimize

Select whole orders lexicographically by counts per tier, margin, then IDs.

In default exact mode at most 18 orders are enumerated. Larger portfolios use the HiGHS binary
optimizer with a separate solve and exact integer lock for each objective.
Request model_instance=True to obtain the canonical model (nonempty portfolios).
Mandatory orders are
required even when their margin is negative. An absent supply key has
zero available quantity. The margin and requirements refer to an entire order.
Supplying horizon_day selects dated net stock pools, complete alternative
bills, frozen delivery dates and day-dependent late penalties. Every tier
count precedes net margin, stable order IDs, and then earliest delivery and
lexical configuration. Unresolved qualification produces a conditional plan.
For single-period orders, node_limit bounds deterministic include-first tree
search. A node is a partial assignment including the root and complete leaves.
FEASIBLE gives an executable incumbent plus a lexicographic upper bound.
NOT_SOLVED means the search ended before finding a feasible incumbent.

```r
case <- scmopencore::example_input("allocation.optimize")
result <- do.call(scmopencore::allocation_optimize, case)
print(result[c("status", "value")])
```

Input fields: `supply`, `orders`.

Example status: `OK`. Quantities: margin = 22.

### allocation.ration

Ration integer units among capped claims after satisfying protected minimum quantities.

Proportional sharing rounds down, then uses largest remainders with ID ties.
Max-min uses integer water filling and ID ties. Lexicographic service fills
claims by sorted ID. Protected units always count toward each claim.

```r
case <- scmopencore::example_input("allocation.ration")
result <- do.call(scmopencore::allocation_ration, case)
print(result[c("status", "value")])
```

Input fields: `available`, `claims`, `protected`.

Example status: `OK`. Quantities: unallocated = 0.

### allocation.repromise

Reallocate one delivery bucket while retaining hard promises and journaling changes.

Minimize withdrawals within each priority tier, then maximize new complete
awards by original tier and margin. In dated mode originally_promised maps
IDs to immutable original days. Retention precedes preservation of exact
dates and minimum absolute displacement by tier. The remaining allocation
maximizes whole-order awards and net margin. Frozen orders retain the
exact date. Every award, withdrawal or date change is journaled.

```r
case <- scmopencore::example_input("allocation.repromise")
result <- do.call(scmopencore::allocation_repromise, case)
print(result[c("status", "value")])
```

Input fields: `supply`, `orders`, `originally_promised`, `frozen`.

Example status: `OK`. Quantities: margin = -2.

### allocation.capacity_value

Reoptimize indivisible orders for each discrete, independently priced capacity increment.

Margin deltas and changes to tier counts are separate. A higher-priority
improvement is not converted into a monetary shadow price. Each change can
provide cost_breakdown with avoidable, opportunity and sunk amounts in the
margin currency. Incremental cost equals avoidable plus opportunity cost.
An explicit cost alongside the breakdown must reconcile to that sum.
node_limit applies independently to the baseline and each expansion. Incomplete
searches return conservative bounds on the optimal net-margin change. Priority
changes are never priced as margin. An uncertified comparison is UNDETERMINED.

```r
case <- scmopencore::example_input("allocation.capacity_value")
result <- do.call(scmopencore::allocation_capacity_value, case)
print(result[c("status", "value")])
```

Input fields: `supply`, `orders`, `changes`.

Example status: `OK`.


<a id="schedule"></a>

## Finite capacity and scheduling

### schedule.capacity_check

Audit supplied schedules using half-open intervals.

For scalar capacity, jobs carry integer start/duration and one load and
the output shows each day. For multiple resources supply a capacity map
of constants or disjoint start/finish/capacity windows and jobs with loads,
optional predecessors and fixed_start. Fractional endpoints are compared
exactly; uncovered windows have zero available capacity.

```r
case <- scmopencore::example_input("schedule.capacity_check")
result <- do.call(scmopencore::schedule_capacity_check, case)
print(result[c("status", "value")])
```

Input fields: `capacity`, `jobs`.

Example status: `OK`. Quantities: code = CAPACITY_FEASIBLE.

### schedule.aggregate_plan

Plan a divisible product family with bounded regular, overtime and subcontract production.

Holding/backlog costs apply to each period end. The terminal balance is
fixed. Capacity profiles are supplied for a fixed workforce; this profile
does not select staff levels. Supply basis to convert declared resource
units to qualified output capacity. All reported schedules are checked for balance.

```r
case <- scmopencore::example_input("schedule.aggregate_plan")
result <- do.call(scmopencore::schedule_aggregate_plan, case)
print(result[c("status", "value")])
```

Input fields: `demand`, `capacities`, `unit_costs`, `holding_cost`, `backlog_cost`.

Example status: `OK`. Quantities: total_cost = 4.

### schedule.job_shop

Minimize makespan over alternative non-preemptive modes and daily renewable capacities.

Each operation gives id, ready_day, predecessors and modes. Each mode
specifies id, positive duration and loads by resource. Optional fixed_start
and fixed_mode preserve work already bound to a slot. Capacity vectors have
equal length. Supply setups to enforce directional machine-family changes,
including optional ancillary resources during setup. A search node or time limit
returns the verified incumbent and makespan lower bound if available.
See guide/FINITE_PRODUCTION.md.

```r
case <- scmopencore::example_input("schedule.job_shop")
result <- do.call(scmopencore::schedule_job_shop, case)
print(result[c("status", "value")])
```

Input fields: `operations`, `capacities`.

Example status: `OK`. Quantities: finish_day = 3, optimal = True.

### schedule.dispatch

Dispatch a single non-preemptive machine using FIFO, EDD, SPT or critical ratio.

At each available day only released jobs with a feasible contiguous window
compete. Ties use IDs. Critical ratio is (due_day - now) / duration.
Optional state adds post-consumption opening inventory, receipts, material
withdrawals and protected execution intervals.

```r
case <- scmopencore::example_input("schedule.dispatch")
result <- do.call(scmopencore::schedule_dispatch, case)
print(result[c("status", "value")])
```

Input fields: `jobs`, `available_days`, `rule`.

Example status: `OK`. Quantities: complete = True.

### schedule.execution_bindings

Separate completed, frozen active and freely reschedulable work at a model day.

Each record declares planned_work, completed_work, consumed_material,
actual_start (or null), resource and preemptible. A running non-preemptible
operation holds its resource for each remaining unit-time period. Dated
revisions, started journeys, authorized cancellations and firm future
slots can be projected using the extended execution snapshot.

```r
case <- scmopencore::example_input("schedule.execution_bindings")
result <- do.call(scmopencore::schedule_execution_bindings, case)
print(result[c("status", "value")])
```

Input fields: `operations`, `as_of`.

Example status: `OK`.


<a id="project"></a>

## Project timing

### project.critical_path

Compute precedence-only dates, with optional technical and external-deadline backward passes.

The canonical path is the smallest ID sequence among longest root-to-sink
paths. With detail=True, return every critical edge/path and total slack.
An external deadline produces separate deadline slack values. Each job may
supply lags keyed by predecessor, measured in nonnegative work periods
after that predecessor finishes. Optional working_dates lists ordered ISO
workday boundaries including project start and the exclusive completion
boundary. Omitted dates consume no work. All jobs use the same calendar.

```r
case <- scmopencore::example_input("project.critical_path")
result <- do.call(scmopencore::project_critical_path, case)
print(result[c("status", "value")])
```

Input fields: `jobs`.

Example status: `OK`. Quantities: finish_day = 6.

### project.resource_schedule

Minimize project makespan with renewable calendars and nonrenewable budgets.

Each chosen mode consumes its budget_use amounts once for the whole project.
budgets maps each nonrenewable resource to its total available quantity.

```r
case <- scmopencore::example_input("project.resource_schedule")
result <- do.call(scmopencore::project_resource_schedule, case)
print(result[c("status", "value")])
```

Input fields: `activities`, `capacities`.

Example status: `OK`. Quantities: finish_day = 3, optimal = True.

### project.kit_ready

Compute dated complete-kit capability at a single site for identical indivisible kits.

Receipts are qualified, available-to-use units in one ownership pool.
Prerequisite dates and site windows [start,end) constrain readiness.

```r
case <- scmopencore::example_input("project.kit_ready")
result <- do.call(scmopencore::project_kit_ready, case)
print(result[c("status", "value")])
```

Input fields: `requirements`, `opening`, `receipts`, `prerequisites`, `site_windows`, `horizon_day`.

Example status: `OK`. Quantities: earliest_ready = 2.

### project.change_milestones

Recompute precedence-only milestones and dated payments after a duration change.

A milestone requires full completion of all named tasks. Payments are
dated from that completion and their supplied lag, without percentage
estimates. This profile has no resource constraints or partial acceptances.

```r
case <- scmopencore::example_input("project.change_milestones")
result <- do.call(scmopencore::project_change_milestones, case)
print(result[c("status", "value")])
```

Input fields: `jobs`, `changed_durations`, `milestones`.

Example status: `OK`.


<a id="network"></a>

## Network flows and locations

[Worked examples and input contracts](PHYSICAL_FREIGHT.md)

### network.min_cost_flow

Minimise cost, then the flow vector in increasing arc-ID order. Nodes may transship.

Each arc can specify an integer lower bound (lower, default zero). A compulsory
shipment consumes capacity and incurs its ordinary cost, including on cycles.

```r
case <- scmopencore::example_input("network.min_cost_flow")
result <- do.call(scmopencore::network_min_cost_flow, case)
print(result[c("status", "value")])
```

Input fields: `supply`, `demand`, `arcs`.

Example status: `OK`. Quantities: cost = 9.

### network.facility_location

Select capacitated facilities and integer shipments in a single period.

Enumerate small site-opening portfolios. Each portfolio solves a certified
minimum-cost flow over explicitly eligible arcs. Site fixed costs accrue
once and optional mandatory_open enforces installed facilities. A lane with
eligible=False carries no flow. Omitting eligible enables the lane.
A site can buy named capacity_modules (integer capacity and lump-sum cost)
and flexible_capacity units at flexible_unit_cost per unit actually used.

```r
case <- scmopencore::example_input("network.facility_location")
result <- do.call(scmopencore::network_facility_location, case)
print(result[c("status", "value")])
```

Input fields: `sites`, `demand`, `lanes`.

Example status: `OK`. Quantities: total_cost = 5.

### network.transport_plan

Build and solve a time-expanded single-commodity flow with fixed departure slots.

Supply and demand rows contain id, node, day, qty (integer). All supplied
units must reach demand by the specified period, including any explicitly
modeled terminal stock target. Waiting uses an inventory arc each period.
An in_transit record fixes id, destination, arrival_day and qty. Its stock
enters only that destination, after unloading and any clearance_day.
Supply rows may also declare clearance_day; null denotes missing release
evidence. Handling days by node limit loading and unloading of transport.
Holding cost applies from physical arrival through release and later storage.
Sunk freight on fixed movements is excluded.

```r
case <- scmopencore::example_input("network.transport_plan")
result <- do.call(scmopencore::network_transport_plan, case)
print(result[c("status", "value")])
```

Input fields: `nodes`, `supply`, `demand`, `departures`, `horizon_day`, `holding_cost`.

Example status: `OK`. Quantities: total_cost = 8.

### network.vehicle_routes

Find minimum-distance routes for small, indivisible pickup/delivery stop sets.

Each vehicle specifies a common start/end depot, integer shift bounds,
capacity and starting load. Each stop supplies a location, time window
for service start, duration and signed load change. Paired stops must use
the same vehicle with pickup first. Every stop is mandatory. The exact
enumerator supports up to nine stops. Supplying cargo_conflicts makes pairs
physical consignments with positive pickup and equal negative delivery.
Each conflict lists two pickup IDs whose cargo cannot be onboard together. For larger sets, explicitly choose
method="insertion" to construct a feasible route without an optimality
guarantee; failure to construct a complete route returns NOT_SOLVED.

```r
case <- scmopencore::example_input("network.vehicle_routes")
result <- do.call(scmopencore::network_vehicle_routes, case)
print(result[c("status", "value")])
```

Input fields: `stops`, `vehicles`, `travel_time`, `distance`.

Example status: `OK`. Quantities: distance = 7.

### network.load_consolidation

Minimize bin fixed and shipment waiting costs for indivisible compatible shipments.

A load departs at its latest release and must respect every latest departure.
Mass/volume alone establish aggregate packing feasibility. Incompatible
shipment IDs are honored in either direction. With pallet_positions each
shipment occupies one standard pallet. A named stack_class permits stacking
up to stack_limits[class] pallets of that class per position. Unclassified
pallets need a separate floor position. No arbitrary 3D packing is inferred.

```r
case <- scmopencore::example_input("network.load_consolidation")
result <- do.call(scmopencore::network_load_consolidation, case)
print(result[c("status", "value")])
```

Input fields: `shipments`, `weight_capacity`, `volume_capacity`, `fixed_cost`, `wait_cost_per_day`.

Example status: `OK`. Quantities: total_cost = 11.


<a id="sourcing"></a>

## Sourcing and supplier decisions

### sourcing.concentration

Report supplier concentration and optional common-owner and upstream exposures.

With volume_uom, identify each supplier measurement unit and the target_uom.
Mass units convert to mass and volume units to volume. Distinct currencies
require external FX valuation on a common date. Owners map each
supplier to a controlling entity. Upstream maps each supplier to exposure
fractions by node that sum to one. A zero total has undefined concentration.

```r
case <- scmopencore::example_input("sourcing.concentration")
result <- do.call(scmopencore::sourcing_concentration, case)
print(result[c("status", "value")])
```

Input fields: `volumes`.

Example status: `OK`. Quantities: hhi = 0.375.

### sourcing.qualify_lanes

Assess item-specific lanes and remaining capacity using explicit decision-time facts.

Validity uses [valid_from,valid_to). Knowledge, approval, trade and title
are separate three-valued gates. Named end-user scope must match supplied
licence evidence. Optional upstream_capacity gives the net quantity still
available per upstream pool as known on the supplied known_day. Joint
availability bounds simultaneous sourcing across qualified lanes.

```r
case <- scmopencore::example_input("sourcing.qualify_lanes")
result <- do.call(scmopencore::sourcing_qualify_lanes, case)
print(result[c("status", "value")])
```

Input fields: `lanes`, `material`, `revision`, `required_day`, `known_at`.

Example status: `OK`.

### sourcing.allocate

Optimize one purchase decision over joint supplier-yield scenarios and integer buying lots.

Minimize all-in purchasing cost plus scenario-weighted shortage penalties.
Unused excess has no residual value. Every lane declares a lot multiple,
minimum order, maximum capacity, unconditional qualification, fixed and unit
cost. Optional contract_minimum is an outstanding mandatory purchase in
units, rounded up to the lot multiple even at zero demand. Scenario delivery fractions can represent correlated outages. Small
buying portfolios are enumerated. Large portfolios use a bounded integer
program with exact yield and objective scales. Ties minimize the purchase
vector ordered by lane ID.

```r
case <- scmopencore::example_input("sourcing.allocate")
result <- do.call(scmopencore::sourcing_allocate, case)
print(result[c("status", "value")])
```

Input fields: `demand`, `lanes`, `scenarios`, `shortage_cost`.

Example status: `OK`. Quantities: purchase_cost = 4, expected_shortage = 1, total_cost = 10.

### sourcing.make_or_buy

Compare equivalent make, buy and mixed plans for one or multiple periods.

The positional profile evaluates one period of avoidable cost. With model
alone, optimise shared internal capacity, incremental investment and timed
supplier commitments, then reconcile economic value to discounted cash.
See guide/MAKE_OR_BUY.md for the model and cash timing conventions.

```r
case <- scmopencore::example_input("sourcing.make_or_buy")
result <- do.call(scmopencore::sourcing_make_or_buy, case)
print(result[c("status", "value")])
```

Input fields: `demand`, `make_capacity`, `buy_capacity`, `make_fixed`, `make_unit`, `buy_fixed`, `buy_unit`, `opportunity_per_unit`.

Example status: `OK`. Quantities: make = 2, buy = 2, total_cost = 16.


<a id="procurement"></a>

## Commercial procurement

### procurement.match_documents

Match one contract line against net receipts and its prior invoiced quantity.

Quantity tolerance uses the larger of absolute units and the fractional
allowance. A referenced credit has an invoice_id, kind (quantity or price),
remaining_qty, remaining_amount and original_unit_price. Inputs are positive
magnitudes. Only a quantity credit reverses invoiced units.

```r
case <- scmopencore::example_input("procurement.match_documents")
result <- do.call(scmopencore::procurement_match_documents, case)
print(result[c("status", "value")])
```

Input fields: `contract_unit_price`, `price_tolerance`, `qty_tolerance`, `received_qty`, `previously_invoiced_qty`, `invoice_qty`, `invoice_unit_price`.

Example status: `APPROVE`. Quantities: code = MATCHED, invoice_amount = 8, cumulative_invoiced_qty = 10.

### procurement.indexed_price

Apply the contract index formula and reconcile per-unit freight and duty.

A scalar is payable separately. A charge record supplies amount and
included_in_base. Positive charges with unknown inclusion need review.

```r
case <- scmopencore::example_input("procurement.indexed_price")
result <- do.call(scmopencore::procurement_indexed_price, case)
print(result[c("status", "value")])
```

Input fields: `base_price`, `fixed_weight`, `indices`, `freight`, `duty`.

Example status: `OK`. Quantities: indexed_base = 102, landed_price = 110.

### procurement.should_cost

Build unit should-cost from gross material inputs, processing and setup costs.

Materials specify good_qty, yield and unit_cost. Process times and rates
are per finished unit. Optional energy records specify kwh_per_hour,
price_per_kwh and whether energy is included_in_rate. Hours must match the
time basis of the machine rate. Overhead applies to direct cost; markup uses cost
as denominator, whereas target margin uses final price as denominator.
Supply a quote in the same currency per finished unit to report its signed
deviation from the modeled price. A below-model price flags a review.

```r
case <- scmopencore::example_input("procurement.should_cost")
result <- do.call(scmopencore::procurement_should_cost, case)
print(result[c("status", "value")])
```

Input fields: `materials`, `processes`, `lot_size`, `setup_cost`, `overhead_rate`, `profit_rate`, `profit_basis`.

Example status: `OK`. Quantities: material = 8, cost = 11, price = 13.75.

### procurement.negotiate

Evaluate one buyer negotiation round without changing state or transmitting an offer.

Each concession fraction specifies how far the buyer may move from target
to walk-away in that round. Unknown or invalid terms require escalation.
An optional processed-event ledger records id, offer, eligible_terms and
known_day for this negotiation. A visible identical event leaves the current
round unchanged. A reused ID with amended terms is an input conflict.
Round indices start at zero. After deadline or the last failed round stop.

```r
case <- scmopencore::example_input("procurement.negotiate")
result <- do.call(scmopencore::procurement_negotiate, case)
print(result[c("status", "value")])
```

Input fields: `round_number`, `offer`, `eligible_terms`, `target`, `walk_away`, `approval_limit`, `concession_curve`, `deadline`, `known_at`.

Example status: `OK`. Quantities: action = ESCALATE, reason = approval_limit, proposal = 10.


<a id="economics"></a>

## Contribution, cash and recovery

### economics.landed_cost

Reconcile buyer cash and irrecoverable cost, excluding charges already included in price.

Charges have id, amount, fx_to_currency, buyer_pays, included_in_price and recoverable.
A discount specifies method (all_units or incremental), basis_uom, basis_per_purchase_unit,
eligible_unit_price and tiers with from_qty and rate. Optional prior_basis_qty qualifies
the current order. An embedded recoverable tax is already paid in the purchase price.
Optional delivery_terms identify the Incoterm, named_place and edition agreed in the quote.

```r
case <- scmopencore::example_input("economics.landed_cost")
result <- do.call(scmopencore::economics_landed_cost, case)
print(result[c("status", "value")])
```

Input fields: `qty`, `unit_price`, `currency`, `charges`.

Example status: `OK`. Quantities: cash_out = 26, landed_cost = 22, unit_cost = 11, recoverable = 4.

### economics.contribution

Compare recognised revenues and expenses on the same currency and event basis.

Each identified event has a kind and a nonnegative amount. An inventory write_down
reduces contribution. Explicit sunk_cost and inventory_release are reported separately
with zero incremental contribution. Fixed_cost represents a recognised charge.
For a penalty with cap, the amount is the gross obligation before applying its contractual
cap per event. An optional inclusive [first_day,last_day] horizon uses dated events.

```r
case <- scmopencore::example_input("economics.contribution")
result <- do.call(scmopencore::economics_contribution, case)
print(result[c("status", "value")])
```

Input fields: `baseline`, `candidate`, `currency`.

Example status: `OK`. Quantities: delta = 1.

### economics.cashflow

Post signed cash events by day, subject to explicit milestone completion.

A payment specifies id, day, amount, and optionally milestone. An unconfirmed
milestone defers the payment. Cash is observed after netting same-day flows.

```r
case <- scmopencore::example_input("economics.cashflow")
result <- do.call(scmopencore::economics_cashflow, case)
print(result[c("status", "value")])
```

Input fields: `initial_cash`, `currency`, `payments`, `milestones`.

Example status: `OK`. Quantities: closing = 1, peak_funding = 5.

### economics.lifecycle_tco

Discount signed cost events over a common service horizon, including explicit replacements.

For a finite service_life_years, repeat the complete cycle only if
repeatable is true. Year zero is the acquisition date. At a replacement
boundary both disposal of the expired unit and purchase of its successor
count. A new unit is never purchased on the horizon itself. A caller may
supply terminal_residual for the remaining unit at the end of a partial
final cycle. Stream amounts and the discount rate must have the same price basis.

```r
case <- scmopencore::example_input("economics.lifecycle_tco")
result <- do.call(scmopencore::economics_lifecycle_tco, case)
print(result[c("status", "value")])
```

Input fields: `alternatives`, `functional_unit`, `horizon_years`, `currency`, `discount_rate`.

Example status: `OK`. Quantities: lowest_cost = A.

### economics.recovery_compare

Rank recovery options by added cost plus remaining capped late penalties.

The baseline NONE has no additional cost. Option lists are sorted by ID.
Saved days may exceed delay. The optional qualified flag excludes ineligible
or unconfirmed options from ranking. Omitted flags denote prequalified inputs.

```r
case <- scmopencore::example_input("economics.recovery_compare")
result <- do.call(scmopencore::economics_recovery_compare, case)
print(result[c("status", "value")])
```

Input fields: `delay_days`, `daily_penalty`, `penalty_cap`, `options`.

Example status: `OK`. Quantities: best = SECOND, baseline_penalty = 48000.


<a id="resilience"></a>

## Disruption and recovery

### resilience.disruption_impact

For a kit portfolio set `impact_detail` in the world to true. Compare `baseline_schedule` with `disrupted_schedule`. The first deficit against cumulative baseline assembly starts appears in `first_shortage`, with day, material shortages and projects starting that day. A null result means no deficit at scheduled starts. Unscheduled work is outside this comparison.

Replay the same finite-kit dispatch policy before and after a dated receipt disruption.

Performance is assessed at completion of installation, including nonmaterial
prerequisites. The disruption, when known, replaces only its referenced
receipt portion. Reports comparison details for every complete or blocked
project, separating the baseline from the unmitigated scenario. The lane_network
profile replays common upstream capacity shocks and partial recovery at dispatch.

```r
case <- scmopencore::example_input("resilience.disruption_impact")
result <- do.call(scmopencore::resilience_disruption_impact, case)
print(result[c("status", "value")])
```

Input fields: `world`, `disruption`.

Example status: `OK`. Quantities: on_time_kits = 3, on_time_project_margin = 190, penalty_increase = 200.

### resilience.time_survival

Locate the first service failure and sustained observed return to service.

Threshold is the fraction of that day's demand immediately supplied.
In backorder mode, serve outstanding units before new demand. Meeting service
requires clearing all earlier arrears and immediately filling the threshold
share of current demand. In lost_sales mode unfilled quantities expire.
Recovery must hold to the end of the given
observation path and last at least sustain_periods, including its start.

```r
case <- scmopencore::example_input("resilience.time_survival")
result <- do.call(scmopencore::resilience_time_survival, case)
print(result[c("status", "value")])
```

Input fields: `demand`, `receipts`, `opening`, `threshold`, `sustain_periods`.

Example status: `OK`. Quantities: first_failure = 0, sustained_recovery = 3, right_censored = False.

### resilience.recovery_plan

Compare every qualified mutually exclusive receipt recovery against unmitigated dispatch.

This profile prices incremental recovery costs and late penalties once,
checks the portfolio's stage calendars and exposes remaining shortages.
Both replacement and supplementary supply modes are supported. The lane_network
profile compares combinations of qualified capacity and customer-authorized splits.

```r
case <- scmopencore::example_input("resilience.recovery_plan")
result <- do.call(scmopencore::resilience_recovery_plan, case)
print(result[c("status", "value")])
```

Input fields: `world`.

Example status: `OK`. Quantities: best = SECOND, improvement = 50.

### resilience.criticality

Perturb common-cause component capacities and resolve the complete-order portfolio.

Multiple resources can be lost together in one failure case. The loss of a
project requires a change in its actual award. No failure probability or
cross-scenario independence is inferred from the number of cases.

```r
case <- scmopencore::example_input("resilience.criticality")
result <- do.call(scmopencore::resilience_criticality, case)
print(result[c("status", "value")])
```

Input fields: `supply`, `orders`, `failures`.

Example status: `OK`.


<a id="scenarios"></a>

## Decision analysis under uncertainty

### scenarios.evaluate

Compare fixed costs, or evaluate an executable decision rule against perfect information.

Supply observable information_sets, an objective sense or state feasibility to
evaluate a policy sharing one action across each set. The statewise hindsight
selection is a benchmark. See guide/SCENARIO_POLICIES.md.

```r
case <- scmopencore::example_input("scenarios.evaluate")
result <- do.call(scmopencore::scenarios_evaluate, case)
print(result[c("status", "value")])
```

Input fields: `plans`, `probabilities`, `baseline`.

Example status: `OK`. Quantities: lowest_expected_cost = A.

### scenarios.robust_budget

Assess one fixed capacity row or optimise a bounded robust LP/MILP.

The four-argument profile evaluates nonnegative adverse contributions for an
existing plan. Supply model alone to optimise decisions under row-specific
Gamma budgets, asymmetric coefficient intervals and signed decision bounds.
See guide/ROBUST_BUDGET.md for the model and the worst-case witnesses.

```r
case <- scmopencore::example_input("scenarios.robust_budget")
result <- do.call(scmopencore::scenarios_robust_budget, case)
print(result[c("status", "value")])
```

Input fields: `nominal`, `deviations`, `gamma`, `capacity`.

Example status: `VIOLATION`. Quantities: worst_activity = 11, slack = -1, robust_increment = 6.

### scenarios.stochastic_plan

Exact finite two-stage cost minimisation on enumerated decisions.

Each first-stage row has id, cost and recourse[state][action] cost. An
action is eligible at an information set only when offered in every member.

```r
case <- scmopencore::example_input("scenarios.stochastic_plan")
result <- do.call(scmopencore::scenarios_stochastic_plan, case)
print(result[c("status", "value")])
```

Input fields: `first_stage`, `probabilities`, `information_sets`.

Example status: `OK`. Quantities: first_stage = P, expected_cost = 5.

### scenarios.cvar

Upper-tail expected loss on the positive-probability support. Detail includes the total tail probability and the fractional probability used at VaR.

```r
case <- scmopencore::example_input("scenarios.cvar")
result <- do.call(scmopencore::scenarios_cvar, case)
print(result[c("status", "value")])
```

Input fields: `alpha`, `losses`.

Example status: `OK`. Quantities: var = 100, cvar = 200.

### scenarios.pareto

Compare feasible choices on observed objectives. A hard threshold is an inclusive upper limit for a minimised objective or a lower limit for a maximised objective. Positive per-objective resolution groups oriented values into half-open grid cells anchored at zero. Dominance across cells is transitive. Missing objectives yield a provisional front and an explicit review list. Optional priority ranks the front lexicographically on the original measurements.

```r
case <- scmopencore::example_input("scenarios.pareto")
result <- do.call(scmopencore::scenarios_pareto, case)
print(result[c("status", "value")])
```

Input fields: `candidates`, `directions`.

Example status: `OK`.

### scenarios.information_value

Value a signal for one irrevocable decision. Conditional signal probabilities sum to one per state. A signal received on the commitment day is available when choosing. A later signal incurs its fee and leaves the prior decision in force.

```r
case <- scmopencore::example_input("scenarios.information_value")
result <- do.call(scmopencore::scenarios_information_value, case)
print(result[c("status", "value")])
```

Input fields: `plans`, `probabilities`, `likelihoods`, `information_cost`.

Example status: `OK`. Quantities: without_signal = 5, with_signal = 2, gross_value = 3, net_value = 2.5.


<a id="service"></a>

## After-sales service

### service.repair_availability

Estimate time fractions from mean operating and total restoration times.

```r
case <- scmopencore::example_input("service.repair_availability")
result <- do.call(scmopencore::service_repair_availability, case)
print(result[c("status", "value")])
```

Input fields: `mtbf_hours`, `mttr_hours`, `model`.

Example status: `OK`. Quantities: availability = 0.9, unavailability = 0.1.

### service.spares

Simulate compatible repairable spares, outstanding failures and repair pipeline.

At each period start completed repairs become serviceable. Swap inventory
first against prior failures, then today's. Each swap sends one broken core
to the repair queue. The per-period repair start capacity and fixed duration
control when it returns. Unfilled failures have not yet produced a removed core.
Supply cycle to model separate deliveries, collection, repair yield, release
transport and restoration deadlines. See guide/SERVICE_LIFECYCLE.md.

```r
case <- scmopencore::example_input("service.spares")
result <- do.call(scmopencore::service_spares, case)
print(result[c("status", "value")])
```

Input fields: `failures`, `initial_spares`, `repair_capacity`, `repair_days`.

Example status: `OK`. Quantities: ending_backlog = 1, ending_serviceable = 0.

### service.dispatch

Route qualified field teams with finite on-board spare parts and hard service windows.

All jobs must finish by their SLA. Skills, fixed team assignments, initial
spare inventories, return travel and team shifts constrain each route.
The original single-team profile is exact for up to nine mandatory jobs.
Crew size, role rows, fixed technicians, a fixed start or a shutdown window
activate the synchronized named-person routing model for all jobs. See
guide/CREW_DISPATCH.md for the model, skill matching and carried inventory.

```r
case <- scmopencore::example_input("service.dispatch")
result <- do.call(scmopencore::service_dispatch, case)
print(result[c("status", "value")])
```

Input fields: `jobs`, `teams`, `travel_time`, `distance`.

Example status: `OK`. Quantities: distance = 2.

### service.return_disposition

Choose one qualified recovery route for each identified returned lot.

Compare expected usable output times unit value minus per-input-unit cost.
Each route's capacity is specific to its returned item. An unknown title or
unverified condition is held for review. Monetary values are expected gains,
not an actual refund or settlement. Supply as_of to assess safety holds,
contractual warranty and documented released quantities separately.

```r
case <- scmopencore::example_input("service.return_disposition")
result <- do.call(scmopencore::service_return_disposition, case)
print(result[c("status", "value")])
```

Input fields: `items`, `options`.

Example status: `OK`.

### service.last_time_buy

To compare purchases, repair and retrofit on one failure history, call this method with only `portfolio` as described in `RETROFIT_FLEET.md`. Add `combined` to the purchases map to evaluate the joint policy. A null `cheapest_full_service` means that none of the declared plans covers all obligations. The scenario mode below instead evaluates an explicit grid of purchase quantities.

Compare one-off purchase quantities against fixed service demand and repair-return paths.

Opening stock and repaired returns have no modeled expiry. Purchased stock
is issued first and remaining purchased units expire at the beginning of
expiry_day. Short demand is lost. Salvage applies only to purchased units
still usable at the horizon. Explicit quantities define the decision set.
The optional shelf profile adds dated order windows, receipt lead, per-lot
expiry, FEFO issuance, disposal costs and terminal usable-stock valuation.
Retrofit replays evidenced, generation-specific revision changes before
evaluating the same purchase quantities against each demand scenario.

```r
case <- scmopencore::example_input("service.last_time_buy")
result <- do.call(scmopencore::service_last_time_buy, case)
print(result[c("status", "value")])
```

Input fields: `scenarios`, `opening_stock`, `quantities`, `unit_cost`, `shortage_cost`, `holding_cost`, `salvage_value`.

Example status: `OK`. Quantities: qty = 2, expected_cost = 6.

### service.trace_recall

For independent paths in one event, supply `lines`. Each line contains nonempty `inputs`, `outputs` and optional `assets`. Their unions must match the event. Only lines with affected inputs propagate exposure. Lines are simultaneous. Omit them for a common mixture.

Trace affected lots forward through known transformations and installations.

Use {id, generation} for every occurrence of a reused lot or asset ID.
A bare ID mixed with its qualified form makes the visible ledger ambiguous.
A lot ID denotes a specific material state. Events operate chronologically;
same-day causally dependent events require an explicit sequence number or
IDs ordered in causal sequence. An incomplete traversed record emits a
coverage gap. No unrelated material is marked or declared safe.

```r
case <- scmopencore::example_input("service.trace_recall")
result <- do.call(scmopencore::service_trace_recall, case)
print(result[c("status", "value")])
```

Input fields: `events`, `affected`, `as_of`, `known_at`.

Example status: `OK`.


<a id="emissions"></a>

## Emissions accounting

### emissions.transport

Compute tonne-kilometres and emissions for freight carriage.

The scalar method applies a supplied tonne-kilometre factor to payload
activity. For comparisons, supply a shipment manifest, candidate services
and a baseline service ID. Enter either packaged cargo mass or net goods
plus packaging. Each leg names the shipments and supplies loaded/empty
distances and distinct vehicle-km factor records. Gross vehicle mass minus
matched vehicle tare, or declared total carried mass, includes other cargo.
Without either measurement the manifest is the complete cargo. Empty travel
associated with a loaded leg receives the same cargo shares and zero tonne-km.
Services must deliver the same manifest over connected routes with compatible
boundaries and GWP bases for comparison. Totals retain unassigned emissions.

```r
case <- scmopencore::example_input("emissions.transport")
result <- do.call(scmopencore::emissions_transport, case)
print(result[c("status", "value")])
```

Input fields: `qty`, `unit_mass_kg`, `distance_km`, `factor_kg_co2e_per_tkm`, `factor_id`.

Example status: `OK`. Quantities: tonne_km = 200, kg_co2e = 10.

### emissions.product_footprint

Aggregate disjoint process coverage for a stated functional unit.

With a dated profile, boundary maps assemblies to nested segment IDs. Factor
records specify value, unit, GWP basis, source and validity/knowledge dates.
Activities name factor_id, phase, unit and optional yield or allocation_basis.
An included_in activity identifies detail already counted by a parent.
Material-cycle activities calculate recycled-content or equivalent-quality
closed-loop allocation. Displacement is reported separately from gross phases.
Missing factor evidence gives a subtotal and no complete per-unit result.

```r
case <- scmopencore::example_input("emissions.product_footprint")
result <- do.call(scmopencore::emissions_product_footprint, case)
print(result[c("status", "value")])
```

Input fields: `activities`, `required_segments`, `functional_units`.

Example status: `OK`. Quantities: kg_co2e = 9, per_unit = 3.

### emissions.scope_allocate

Classify activities for a single entity and reconcile gross inclusions.

A dated control profile selects operational or financial control. Use distinct
controller, purchaser, employer, generator, seller and customer identifiers.
Transport classification takes the supply-chain leg and point of sale into
account. When a purchased input includes a freight activity, its embedded
gross amount is removed before recording the freight in its own category.
Missing roles withhold the linked component from classified totals.

```r
case <- scmopencore::example_input("emissions.scope_allocate")
result <- do.call(scmopencore::emissions_scope_allocate, case)
print(result[c("status", "value")])
```

Input fields: `activities`, `rules`.

Example status: `OK`.

### emissions.scenario_compare

Compare equivalent fulfilled functions with complete, disjoint CO2e accounts.

A dated profile tests realised service quantities, horizon, functional unit,
currency, process boundary, GWP basis and minimum evidence quality. It returns
nondominated comparable plans and nonnegative shadow-price break-even points.
Cost includes any actual carbon charges already paid. Modelled shadow costs
are reported separately and never booked to cash or operating contribution.

```r
case <- scmopencore::example_input("emissions.scenario_compare")
result <- do.call(scmopencore::emissions_scenario_compare, case)
print(result[c("status", "value")])
```

Input fields: `plans`, `baseline`, `shadow_price_per_tonne`.

Example status: `OK`.

### emissions.transport_chain

Allocate energy and operational CO2e across identified vehicle, hub and intensity records.

Vehicle energy includes both loaded and empty runs and is allocated by
shipment tonne-km / pooled tonne-km. Hubs allocate measured energy by
throughput mass. An intensity record includes utilization in the factor.
Factors are kg CO2e per litre, kWh or tonne-km. Report subtotal and gaps
separately whenever any input needed to quantify an element is absent.

```r
case <- scmopencore::example_input("emissions.transport_chain")
result <- do.call(scmopencore::emissions_transport_chain, case)
print(result[c("status", "value")])
```

Input fields: `elements`.

Example status: `OK`. Quantities: kg_wtt = 10.4, kg_ttw = 52.6, kg_wtw = 63, known_kg_wtw = 63.


<a id="trade"></a>

## Dated trade and evidence profiles

### trade.evaluate_rules

Screen qualified facts using the simple synthetic profile or a dated rule table.

A screening_table groups rules by issue. Each rule has id, issue, numeric
priority, effect (PASS or BLOCK), and an all list of predicates. Predicates
specify fact, type (text, boolean, date or number), op and value. Use eq
or in for all types, and lt, le, gt or ge for dates and quantities. A
smaller priority number takes precedence within its issue. Equal-priority
conflicts require review. A material unknown prevents a definitive decision.
An established block on a separate issue prevents clearance.

```r
case <- scmopencore::example_input("trade.evaluate_rules")
result <- do.call(scmopencore::trade_evaluate_rules, case)
print(result[c("status", "value")])
```

Input fields: `profile`, `sanction_hit`, `classification_known`, `license_required`, `license_valid`.

Example status: `PASS`.

### trade.customs_cost

Apply the identified tariff measure to a declared customs value and quantity.

Optional profile.value_threshold specifies amount, currency and comparison
(gt, ge, lt or le). The condition applies to the whole declared customs
value in transaction.currency. A value outside the condition removes this
measure from consideration. Other tariff measures are evaluated separately.

```r
case <- scmopencore::example_input("trade.customs_cost")
result <- do.call(scmopencore::trade_customs_cost, case)
print(result[c("status", "value")])
```

Input fields: `transaction`, `profile`, `as_of`, `known_at`.

Example status: `OK`. Quantities: ad_valorem_duty = 10, specific_duty = 6, duty = 15.

### trade.origin

Evaluate a qualified product-specific origin test. The built-in EU_UK_TCA_ELECTRICAL_2025 profile checks bilateral trade in headings 8535 to 8537. Enter complete material values on the same currency basis as ex_works_price, EU or UK production and destination, and sufficient working beyond Article 43. Materials use origin_party and an identified dated origin_proof. Full bilateral cumulation requires the partner producer's supplier_declaration and complete nonoriginating_inputs. An unproven input is valued as non-originating. The trace separates restricted headings, ten-percent tolerance, MaxNOM at 50 percent and rejected cumulation. The result concerns product origin, with customs claim formalities and transport conditions assessed separately.

```r
case <- scmopencore::example_input("trade.origin")
result <- do.call(scmopencore::trade_origin, case)
print(result[c("status", "value")])
```

Input fields: `transaction`, `profile`, `as_of`, `known_at`.

Example status: `PASS`. Quantities: qualifies = True, nonorigin_share = 0.25.

### trade.cbam

Compute certificates for one qualified good and one import year.

Each actual credit price is EUR per tonne of good (or MWh), net of rebates.
Each default credit price is EUR per tonne CO2e and needs part-specific
emissions. Credit scopes must be disjoint; 'total' covers the entire good.
A structured credits mapping qualifies actual amounts attributed to the good
against a satisfactory Article 19 report and applicable rebates, or a
Commission annual default price. Its trace identifies the evidence, foreign
currency and the scope of each claim. Installation-level allocation and the
authenticity of documents are external inputs.
For a traceable free-allocation calculation, pass the transaction accepted
by cbam_free_allocation in place of its numeric result. A default good uses
the published intensity for the same country and commodity. With annual_scope,
set transaction_id in the allocation record to the selected import entry.

```r
case <- scmopencore::example_input("trade.cbam")
result <- do.call(scmopencore::trade_cbam, case)
print(result[c("status", "value")])
```

Input fields: `quantity`, `specific_emissions`, `free_allocation`, `annual_reference_price`, `in_scope`, `evidence_complete`, `import_year`, `known_at`, `cash_price`, `unit`, `credits`.

Example status: `OK`. Quantities: gross_certificates = 20, credit_certificates = 2, net_certificates = 14, cash_cost = 1008.

### trade.due_diligence

Check record completeness and, in the plot profile, formal lot-to-plot evidence.

Flags are qualified evaluations of each record. A failed requirement blocks;
unknown evidence remains open. Geographic checks establish only formal validity.
In a corrective_actions profile, required_actions identifies each action,
its risk and its due date. Each transaction action may carry completion and
effectiveness records, each with a date, known_from, risk and source.
Effectiveness also carries the qualified Boolean finding effective.
A late action remains open for disposition even after a positive review.

```r
case <- scmopencore::example_input("trade.due_diligence")
result <- do.call(scmopencore::trade_due_diligence, case)
print(result[c("status", "value")])
```

Input fields: `transaction`, `profile`, `as_of`, `known_at`.

Example status: `BLOCK`.

### trade.product_restrictions

Check a dated homogeneous-material limit, article disclosure, passport or EPR mass account. See guide/PRODUCT_PASSPORTS.md for passport inputs and guide/TRADE_CONTROLS.md for Annex II homogeneous-material concentration intervals and dated forced labour decisions.

```r
case <- scmopencore::example_input("trade.product_restrictions")
result <- do.call(scmopencore::trade_product_restrictions, case)
print(result[c("status", "value")])
```

Input fields: `transaction`, `profile`, `as_of`, `known_at`.

Example status: `PASS`. Quantities: above_limit = False, concentration = 0.001.

### trade.cbam_free_allocation

Calculate the free-allocation adjustment for qualified 2026 imports. Give import_year, quantity, unit and good. Each good has an id, commodity_code, known_from and verified flag. Select actual or default to match the emissions declaration. Default uses country_table. Actual uses a qualified production route when needed and an explicit complete list of precursor lots. Supply consumed_tonnes per input and output_tonnes for the same production boundary. For multiple installations include their respective physical quantities. A nested verified report may supply specific_allocation and reporting_year. Goods with unresolved evidence return UNDETERMINED. The trace gives each process and precursor contribution before presentation rounding.

```r
case <- scmopencore::example_input("trade.cbam_free_allocation")
result <- do.call(scmopencore::trade_cbam_free_allocation, case)
print(result[c("status", "value")])
```

Input fields: `transaction`, `known_at`.

Example status: `OK`. Quantities: specific_allocation = 0.64935, free_allocation = 6.4935.

### trade.eudr

Assess one EUDR lot using dated Annex scope, operator dates and plot-level evidence.

as_of is the market placement or export date. known_at is the observation
cutoff. A review of a particular placement uses the evidence available by the
relevant legal decision time. Covered branches include ordinary operators,
eligible primary operators using Article 4a, downstream operators and traders.
Coordinates use longitude then latitude as strings with at least six decimal
places. The EUDR_ROLES.md guide describes the data needed by role, including
statement identifiers, supplier history, retention and notification timing.
With transaction.assessment="annex_i", match a dated, externally assigned
CN8 against the applicable Annex I table. A transaction with product also
incorporates the matching findings into its role assessment. See EUDR_ANNEX.md
for the version boundaries, species, row descriptions and applicable exclusions.

```r
case <- scmopencore::example_input("trade.eudr")
result <- do.call(scmopencore::trade_eudr, case)
print(result[c("status", "value")])
```

Input fields: `as_of`, `known_at`, `transaction`.

Example status: `PASS`.

### trade.cbam_scope

Apply the 2026 EU single mass threshold to dated imports of one legal importer.

Each entry has id, importer, sector, import_date, known_from, qty, unit.
Power and hydrogen are assessed outside the mass exemption. A below-threshold
incomplete year cannot prove a final exemption. Exceedance covers the entire
eligible year's imports, including the first tonnes.

```r
case <- scmopencore::example_input("trade.cbam_scope")
result <- do.call(scmopencore::trade_cbam_scope, case)
print(result[c("status", "value")])
```

Input fields: `entries`, `transaction_id`, `importer`, `annual_complete`, `import_year`, `known_at`.

Example status: `IN_SCOPE`. Quantities: eligible_mass_t = 50.

### trade.cbam_default

Select an official country/code total and apply the 2026 sector mark-up.

Supply the exact English country-table heading or 'Other Countries and
Territories' for an externally qualified unlisted country. An eight-digit
CN or ten-digit TARIC code is required. A missing country-specific value
falls back to the official residual table. More-specific subheadings must
be resolved. The published total is used directly, including its rounding.

```r
case <- scmopencore::example_input("trade.cbam_default")
result <- do.call(scmopencore::trade_cbam_default, case)
print(result[c("status", "value")])
```

Input fields: `country_table`, `commodity_code`, `import_year`, `known_at`.

Example status: `OK`. Quantities: default_total = 0.93, specific_emissions = 1.023.

### trade.cbam_certificate_price

Look up the published 2026 purchase price for the quarter of import.

This frozen Commission snapshot covers Q1 through Q3 as of 7 December 2026.
An unpublished price remains unknown at the knowledge date.

```r
case <- scmopencore::example_input("trade.cbam_certificate_price")
result <- do.call(scmopencore::trade_cbam_certificate_price, case)
print(result[c("status", "value")])
```

Input fields: `import_date`, `known_at`.

Example status: `OK`. Quantities: quarter = 2026-Q3, price = 82.32.

