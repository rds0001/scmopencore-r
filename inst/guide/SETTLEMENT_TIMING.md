# Import settlement and fulfillment-based project accounts

An import with an assessed customs value of 100 and an ad valorem duty of 10% incurs duty of 10. In a caller-qualified synthetic tax profile with a tax rate of 20%, no further taxable costs and half the tax recoverable, import tax is 22, the receivable is 11, and recognized expense is 21. An importer's entitlement, applicable tariff, tax law and rates require dated qualification outside this cash calculation.

In Python, add these fields to the transaction passed to `trade.customs_cost`. In R, use named lists with the same keys in `trade_customs_cost`.

```python
transaction.update(
    recoverable_tax=dict(rate="0.2", recoverable_fraction="0.5", currency="EUR"),
    payment_profile=dict(id="IM7", import_day=0, duty_due_day=1,
                         tax_due_day=2, refund_day=5))
```

The `settlement` result contains signed payments −10 on day 1, −22 on day 2 and +11 on day 5. Without a known refund day the receivable stays in `pending_refund`. An unconfirmed preference suppresses definitive settlement. Supply either `amount` or `rate`; for a rate, the taxable base is customs value plus assessed duty plus optional separately qualified `taxable_additions`. With a stated amount the displayed basis is the illustrative transaction basis. For binary eligibility use `recoverable` instead of `recoverable_fraction`. Name each import with its own payment-profile ID before combining multiple transactions.

Pass `settlement.payments` to `economics.cashflow` and `settlement.contribution_events` to `economics.contribution`. Expense is recognized on import and excludes recoverable tax. For opening cash 5, the balances are −5, −27, −16 and peak funding is 27. An invoice record with `day=3`, `milestone="accept"` and `payment_lag=2` falls due on day 7 if actual acceptance is day 5. The absolute date is a floor. A null acceptance leaves the posting deferred. Supply explicit positive `fx_to_currency` when a payment's currency differs. For a discounted net-payment value, pass `discount=dict(base_day=0,days_per_period=365,rate_per_period="0.05")`. This applies periodic compounding with actual elapsed days over the stated days per period. NPV excludes opening cash; a second number includes it.

For a performance-linked penalty, use this recognition event and contract definition.

```python
contracts = {"C": dict(required_qty=3, due_day=2, late_day_rate=5, cap=12)}
event = dict(id="P", kind="penalty", contract_id="C", day=7, performance=[
    dict(id="L1", day=1, qty=2, accepted=True),
    dict(id="L2", day=5, qty=1, accepted=True)])
```

Complete acceptance occurs on day 5. Three late days give gross 15 and the cap limits recognition to 12. Partial deliveries accepted before the deadline do not release an in-full contract. At an earlier cutoff, remaining obligations accrue only through that cutoff. Rejected quantities and future observations are excluded. When acceptance is unknown, the method computes the first possible full acceptance from all eligible quantities and the first guaranteed one from confirmed quantities. It evaluates accrued gross and capped liability at both extremes. An obligation with the same capped amount at both ends remains recognizable. Unequal amounts return UNDETERMINED with the range in the performance trace. For example, three pieces confirmed by their due day create zero penalty even if a fourth piece later has unknown status. In that case the accepted quantity is reported as a range [3,4], while the completion day and the zero contribution impact remain exact. A null upper completion day means the listed evidence may never reach the contract quantity. The same contract can be recognized only once within each plan. For shared costs, an event may supply `allocation={"beneficiary":"P","shares":{"P":"0.4","Q":"0.6"}}`. Only the selected beneficiary's share enters that plan's result. The bridge reports the application of each event's accounting class. Funding, time value, realized expense and economic opportunity costs have distinct meanings.

## Allocate shipment charges to purchase lines

Supply `lines`, `currency`, `charges` and `settlement_quantum` to `landed_cost`. Each line has an ID, quantity, unit price and optional line discount. Individual charges specify `allocate_by` as `weight`, `volume` or `value`. Weight and volume are totals for each line in a common unit. Value uses net purchase value before settlement rounding. The settlement quantum applies to each line purchase and each converted charge. Ties round to even. Residual currency units go to the largest fractional claims, with ties decided by line ID. A recoverable charge affects cash and recovery separately. For lines costing 40 and 60 EUR, a 10 EUR freight charge divided by weights 1 and 3 gives landed costs of 42.50 and 67.50 EUR. The component table records each charge's cash and retained-cost allocation.

## Compare usage-dependent alternatives

In `lifecycle_tco`, each dated flow can include `cost_per_usage_unit` in addition to its fixed `cost`. Supply `usage_profile` with the common unit, inclusive `lower` and `upper` bounds, reference usage and named usage scenarios. The same usage level applies to every specified flow including its repetitions. With costs 120 + 2u and 60 + 5u the alternatives tie at 20 units. The second costs less at 10 and the first costs less at 30. Pairwise break-even results distinguish a crossing inside the interval, equality throughout it and no crossing. A common monetary price basis applies to the comparison. Explicitly mixing real and nominal flows across alternatives without a common basis gives an undetermined ranking.

## Price an executable recovery

For `recovery_compare`, use one common `economic_boundary` with the order due day, required quantity and optional baseline finish day. An option can give a complete `plan` with `due` and dated identified `deliveries` carrying nonnegative quantities. The first date at which their cumulative quantity covers the requirement determines the residual penalty. Alternatively give `finish` and `fulfilled_qty` for the whole plan. The dated plan takes precedence over a summary of days saved. A plan with insufficient fulfillment is held out of ranking. An explicitly refused approval excludes the option. Spending above an option's `approval_limit` requires `approval_granted=true`. With a contractual due day of 10, completion on day 19 and damages of 10 per day, a recovery costing 60 leaves a total loss of 150. A baseline finishing on day 20 costs 100.

A lifecycle cost event may carry a `currency` and a positive `fx_to_currency` expressed in reporting-currency units per event-currency unit. The rate applies to the signed fixed amount and to the cost per usage unit before discounting. For example, an event costing USD 80 at EUR 1.50 per USD contributes EUR 120 in year zero. An event in the reporting currency has factor one. An omitted event currency and a terminal residual use the reporting currency. An explicit foreign currency requires a rate. Usage comparisons retain exact ties at both ends of the qualified interval.
