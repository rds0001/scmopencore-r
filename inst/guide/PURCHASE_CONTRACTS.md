# Dated purchasing terms and approval

The four public purchasing methods support contract pricing, invoice advice, estimated supplier cost and negotiation proposals. Each optional profile below extends its corresponding scalar method. The bundled `purchasing_contracts.json` contains four complete, executable examples. All quantities, prices, tolerances and conversion directions must refer to the same purchasing unit unless the method explicitly converts them.

## Reprice an index-linked quotation

Pass `contract` to `procurement.indexed_price` or `procurement_indexed_price`. Provide `as_of`, `known_at`, `base_currency` and settlement `currency`. Each index has an `id`, `weight`, `records` and either a fixed contractual `base` or a `base_date`. The contract may supply a common `base_date`. Index and exchange-rate observations use the `data.asof` format with `id`, numeric `value`, inclusive ISO dates `valid_from` and `known_from`, and exclusive `valid_to` and `known_to` or null. A row can identify its bulletin or provider in `source`. Fix the current observation at `as_of` minus `lag_days` calendar days, using the index-specific lag when supplied. The base observation is fixed on `base_date`; both selections must be visible at `known_at`. Missing and overlapping editions produce an unresolved price.

Multiply the base price by each weighted index ratio and include the fixed contribution. An optional `floor` and `cap` apply to this total per unit in the base currency. If currencies differ, the explicit `fx` record has `from_currency`, `to_currency` and its own dated `records`. Select that rate at the unlagged `as_of` and `known_at`. Its quote is settlement currency per unit of base currency. Add separately payable freight and duty per unit in settlement currency. Uncertain inclusion of a positive charge requires review. Optional `decimal_places` between 0 and 12 rounds half up. Use `round_at="indexed"` to round after conversion and before charges or `"total"` to round the final total. The output shows unbounded and bounded prices in the base currency, source edition IDs, index contributions, selected rate and the payable price.

In the example, half of EUR 100 is fixed. The steel index rises from 100 to 120, contributing EUR 60. EUR 110 converted at 1.25 USD/EUR plus USD 2 duty gives USD 139.50. Freight is already included. A later correction to 150 changes the unconstrained base to EUR 125, while the agreed EUR 110 cap preserves the final price.

## Match one purchase line on its agreed basis

Use `basis` with `procurement.match_documents` or `procurement_match_documents`. The `contract` and `invoice` each specify `currency`, and may declare `line_id`, `supplier`, `incoterm`, `named_place`, `service` and `uom`. Any such field present on one side must agree on both. Use `as_of` for the business date and `known_at` for the knowledge cutoff. A contract may specify a start date `valid_from` and exclusive end `valid_to`. A missing required contract triggers review. With `contract_required=false`, `purchase_order` can supply the agreed basis. A cross-currency invoice needs a dated `fx` record oriented from invoice to contract currency. Invoice prices convert into contract currency before tolerance checks. Referenced credit ceilings and original price are denominated in contract currency.

`received_qty` and `previously_invoiced_qty` represent opening net quantities. Add any supplied `events` once, with unique event `id`, `line_id`, business `date`, knowledge date `known_at`, positive magnitude `qty`, and `kind`. A `receipt` or `return` adjusts physical entitlement. An `invoice` or `quantity_credit` adjusts previously billed units. A `price_credit` leaves billed quantity unchanged. Supply already reconciled event identities for the active invoice line. Rows dated or known after the cut are excluded. The optional `absolute_price_tolerance` is in contract currency per unit and combines with relative tolerance using the larger allowance. Equality is accepted before presentation rounding. `variance_action` selects REVIEW, ADJUST or REJECT for an exceeded numeric tolerance. Result amounts remain advice to an authorised reviewer.

An optional `ordered_qty` is the hard cumulative quantity authorised by the contract or identified purchase-order line. It can also be given to the scalar method. If multiple ceilings apply, their minimum controls. Receiving three units against an order for two permits billing for two units, even if a physical-receipt tolerance would permit three. An accepted historical credit restores the appropriate previously invoiced quantity as specified by its kind. If price and quantity both exceed their limits, the claim includes the full invoice price on excess units and only the overprice on the remaining units.

The event ledger checks the physical and prior-billing balances after every business date. Events on the same date are settled together unless every event for that date and line supplies a nonnegative integer `sequence`. In that case the checks apply after each sequence group. A return before the first receipt with zero opening stock produces `ERR_DOCUMENT_BALANCE` even when a later receipt makes the closing balance positive. Identifiers are audit keys; their lexical order does not determine event chronology.

The example has 10 received and 2 returned, 6 billed and 2 units credited. The invoice for the remaining 4 units at USD 10 converts to EUR 8 per unit using the visible USD/EUR 0.8 record. Its payable amount is EUR 32. The later report of another 99 units has no bearing on the earlier match.

## Compare cost assumptions

Pass `scenarios` to `procurement.should_cost` or `procurement_should_cost`. Each scenario has a unique `id` and may override `materials`, `processes`, `lot_size`, `setup_cost`, `overhead_rate`, `profit_rate`, `profit_basis` or `quoted_unit_price`. Material/process lists replace the corresponding baseline list. Optional `process_time_factors` maps known process IDs to positive multipliers for explicitly estimated learning or productivity at the scenario volume. Apply factors to time before charging processing and metered energy. All scenarios should describe the same finished unit and currency. No probabilities are assumed. Scenario rows include the full cost breakdown and selling-price difference from baseline. The `corridor` contains minimum and maximum across the base and declared scenarios. An unresolved cost component leaves the full corridor undetermined.

A material may declare `scrap_mode="loss"` for the fraction of input lost or `scrap_mode="additive"` for an allowance on required good output. For 90 good units, 10% loss requires 100 input units. A 10% additive allowance requires 99. At a unit price of 2 the costs are 200 and 198. Under the default `scrap_basis="same_loss"`, a non-unit yield and positive scrap must describe the same gross quantity. A yield of 0.9 and 10% input loss are counted once. A contradictory pair raises `ERR_SCRAP_YIELD_CONFLICT`. When distinct, separately observed production stages incur both losses, declare `scrap_basis="independent"`. For yield 0.8 followed by 10% input loss, 90 good units require 90/(0.8×0.9) = 125 input units. Store the different causal stages with the scenario assumptions. The result gives gross and good quantities plus material expense for each row with explicit scrap.

In the example, raw material costs 8, processing 10 and setup per unit 4. With 25% overhead and a 20% markup the price is 33. Doubling the raw price raises it to 45. Doubling the lot and halving the time gives 22.50. These assumptions define a scenario range of 22.50–45.

## Apply total commitment authority

Pass `authorization` to `procurement.negotiate` or `procurement_negotiate` with a positive `quantity`, `aggregate_limit`, optional `committed_amount`, optional `other_charges` and optional named `terms` flags. All monetary values use one currency. The existing per-unit `approval_limit`, walk-away, concession curve and deadline remain in force. Test the actual candidate price for acceptance or counteroffer. Exposure equals candidate price times quantity plus the commitments and extra charges. The concession calculation retains its full fractional precision through the decision. For target 10, walk-away 10.05 and concession fraction 0.333333, the price ceiling is 10.01666665. Equality is authorised. Exceeding the aggregate limit or receiving an unresolved or ineligible commercial term escalates the candidate without advancing the round. For a processed event include the same `authorization` snapshot in the stored row so that a material change to the event cannot silently replay it. The example escalates a two-unit offer at 10 against a total limit of 16.

```python
import json
from importlib.resources import files
from scmopencore import procurement

cases = json.loads(files("scmopencore").joinpath("datasets/purchasing_contracts.json").read_text())
price = procurement.indexed_price(**cases["procurement.indexed_price"])
assert price["value"]["landed_price"] == "139.5"
```

```r
cases <- jsonlite::read_json(system.file("extdata", "purchasing_contracts.json", package="scmopencore"))
price <- do.call(scmopencore::procurement_indexed_price, cases[["procurement.indexed_price"]])
stopifnot(price$value$landed_price == "139.5")
```
