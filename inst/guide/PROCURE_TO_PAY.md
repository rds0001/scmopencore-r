# Reconcile a procurement order book through bank settlement

Pass an observed order book to `reconcile_project_invoice` under `procure_to_pay`.
Each output links the priced offer, signed purchase order, received goods, invoice, credit and bank evidence by identifier.
The packaged W06 world contains 200 synthetic purchase orders and 300 supplier invoices. Its aggregate receipt controls change over time. A separate, optional journal adds dated goods receipts and banking observations for a worked settlement. Its receipt quantities describe a distinct fixed scenario.

```python
import json
from importlib.resources import files
from scmopencore import reference_world
from scmopencore.workflows import reconcile_project_invoice

world = reference_world("W06", as_of=3, known_at=3)
journal = json.loads(files("scmopencore").joinpath("datasets", "w06_settlements.json").read_bytes())
r = reconcile_project_invoice({"procure_to_pay": world, "procurement_evidence": journal})
assert r["orders"]["PO-0002"]["offers"]["FX-INDEX-BID"]["unit_price"] == "18"
assert r["posted_outflow"] == "18"
```

```r
library(scmopencore)
world <- reference_world("W06", as_of = 3, known_at = 3)
path <- system.file("extdata", "w06_settlements.json", package = "scmopencore")
journal <- jsonlite::fromJSON(path, simplifyVector = FALSE)
r <- reconcile_project_invoice(list(procure_to_pay = world, procurement_evidence = journal))
stopifnot(r$orders[["PO-0002"]]$offers[["FX-INDEX-BID"]]$unit_price == "18")
stopifnot(r$posted_outflow == "18")
```

## Dates, prices and award

Signed integer days share one origin, including negative historical days. A document needs an effective date at or before `valid_at` and an observation date at or before `known_at`. Each signed order fixes the historical pricing cutoff at the earlier of its `order_day` and snapshot knowledge. Legacy orders without issue dates use the snapshot control and its current valuations.

The separate journal has a unique `scenario_id`. Its `order_terms` identify an existing PO, its `order_day`, `known_day`, optional `license_known_day`, booked `offer_id` and complete candidate `offers`. The booked quantity, supplier and contract price come from the order book. Each offer has a supplier, price, optional offer ID and currency, qualification and optional dates `known_from`, `valid_from` and exclusive `valid_to`. The contract uses the signed unit price, including indexation and identified freight and duty. Freight and duty inputs are absolute amounts per unit in the offer currency.

A `financial_facts` row supplies an ID, kind (`fx` or `index`), named series, basis, effective day, knowledge day and value. The latest eligible effective day and its latest known revision win. Equal-ranked records are ambiguous. A currency pair such as USD/EUR means **EUR per USD**. The payable price is the indexed contractual unit price multiplied by that rate. Indexation uses the fixed weight plus the variable weight times current index divided by base index. A change of basis requires a named explicit bridge with positive multiplier, matching `from_basis` and `to_basis` and a dated observation. A missing price, unknown qualification or unconfirmed rule gate holds the order. The lowest quoted and lowest qualified comparisons retain the common ordered quantity. A missing eligible price contributes to `unpriced`. The signed supplier remains the identity used in execution.

The synthetic trade profile reads the order's explicit `sanction_hit`, `classification_known`, `license_required` and `license_valid` values. True, false and unknown are distinct. Legacy W06 orders omit the first three fields and inherit the fixture assumptions of a clear sanctions screen, known classification and mandatory licence. An omitted `license_valid` stays unknown. The corresponding observation dates are `sanction_known_day`, `classification_known_day`, `license_scope_known_day` and `license_known_day`. Information published after the order cutoff is unknown at award. A qualification rejection first published after the order cutoff remains unknown at award. An established sanctions hit or known refusal of a required licence blocks the order even when another check is unresolved. A licence exemption makes the licence-validity field immaterial. The order's `screening_rules` identify the rules used.

In the example, the signed dollar offer costs `10 × 240 / (100 × 2) × 1.5 = 18 EUR` per unit. The correction to 260 was published after the purchase and cannot change its price.

## Receipts, credits and cash

Each dated `receipts` row has a globally unique ID, PO ID, day, knowledge day and nonnegative quantity. Their presence selects the dated ledger. Otherwise each PO supplies a unique receipt ID and the aggregate quantity visible in that snapshot. Invoices require a unique ID, PO ID, posting day, optional knowledge day, quantity, unit price and currency. The price and quantity tolerances here are zero. The available invoice quantity is capped by the ordered quantity and physical receipts through the invoice day, after earlier approved net quantities. The comparison `individual_match` tests each document separately and reports how many purchase orders would exceed receipts.

Authorization replays each publication or receipt date in chronological order. Within a date it processes waiting invoices by posting day and document ID. A successful authorization reserves identified receipt quantities. Subsequent evidence can complete a pending older invoice, while quantities already committed to another invoice remain reserved. The most recent physical receipt eligible for that invoice is consumed first, with receipt ID breaking ties. A receipt must have arrived by the invoice posting day and have been observed by the approval day. Approved documents show their signed `receipt_allocations` by goods receipt ID. Quantity credits restore capacity to their original receipts and can enable a waiting invoice that day. A price adjustment leaves these quantities unchanged.

For example, three pieces received on day 1 are first certified on day 5. Two other pieces are received and certified on day 4. An invoice for three dated day 2 can clear on day 5. A separate invoice for two dated day 4 can clear on day 4 against the second receipt. A bank transfer against the latter retains its original authorization when the older evidence arrives.

A credit records a positive quantity and price, a `credit_against` original invoice and `credit_kind` of `quantity` or `price`. A quantity credit restores quantity capacity and reduces the outstanding amount. A price credit preserves invoiced units. The original invoice must be approved on this order and have sufficient residual value. Results retain the signed document amount and earliest evidence-supported `approval_day`. The input posting day and approval day may differ.

Payments have a unique ID, invoice ID, amount, currency, day, knowledge day, direction (`outflow` or `refund`) and confirmation (true, false or unknown). The journal must be in the settlement currency. Confirmed bank movements enter `posted_outflow` with their actual sign. An overpayment, premature payment or unsupported reference is marked `REVIEW`. Only a supported invoice account receives an allocation. A negative open amount is a recoverable supplier balance. False confirmation and unknown confirmation do not create observed cash flows. A missing payments register returns null for realized cash and open balances. When a register is supplied, balances cover its visible movements.

The supplement records 36 EUR paid for two units, followed by a one-unit credit for 18 EUR and an independently confirmed 18 EUR refund. On day 2 the refund exists economically but its evidence is disclosed on day 3. Net observed outflow on day 2 is 36 EUR and on day 3 is 18 EUR. A separate unconfirmed transfer creates no cash entry.

The workflow evaluates the supplied rule profile and declared bank evidence. It assumes one settlement currency, a common document quantity unit per PO and stable IDs. Tax postings, bank fees, retrospective determination of a new award, currency revaluation on the payment date, supplier-wide netting and external bank access are outside the profile.

For standalone purchasing decisions, the four direct methods cover the price fixing, invoice basis, should-cost scenarios and proposed total exposure. [Purchasing contracts and worked examples](PURCHASE_CONTRACTS.md)
