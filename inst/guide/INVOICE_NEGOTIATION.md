# Project invoices and conditional settlements

A project has received eight units. Five are already invoiced. The indexed contract price for each of the remaining three is EUR 12 including freight. At that price, the planned payment of EUR 36 on day 1 requires EUR 26 of funding against EUR 10 of opening cash. The customer pays EUR 30 on day 2. Sending an offer, accepting a settlement and paying an invoice are decisions outside this calculation.

Add `commercial_review` to the ordinary invoice inputs to evaluate a buyer negotiation round. Its `negotiation` field uses the arguments to the negotiation method. W13 takes the supplier offer from the invoice unit price. The independent `should_cost` estimate uses the same currency and finished-unit basis. It can inform negotiation targets. A target remains an explicit policy input.

For the supplied case, the round moves a quarter of the distance from EUR 9 to EUR 13, giving a EUR 10 counteroffer. Recognized revenue of EUR 50 is common to both plans. Contribution rises from EUR 14 to EUR 20 if the counteroffer succeeds. Under proposed day-3 settlement, the earlier customer receipt covers the EUR 30 payment. The projected funding requirement falls to zero. The scheduled invoice ledger continues to show EUR 26 of funding.

| Field | Accounting treatment |
|---|---|
| `project_events` | Common recognized revenues and costs for the contribution comparison. Exclude the invoice line, its freight and its duty if included in the indexed landed price. |
| `other_payments` | Common dated cash events. Exclude the invoice settlement. Differences between a recognized revenue and a cash receipt can reflect timing. |
| `invoice_milestone`, `proposal_milestone` | Optional keys into the top-level `milestones` mapping of confirmed completion days. A missing completion defers the payment. Cash traces show the confirmed subset and identify deferred IDs. |
| `comparison_status` | CONDITIONAL describes a what-if on the received quantity. Exhausted receipt balances, expired rounds and escalation yield separate reasons. Referenced credits use the credit reconciliation branch. |

The standalone benchmark rematches the invoice after setting prior invoiced quantity to zero. The cumulative check retains prior invoices and tolerances. The commercial comparison requires sufficient physically received, unbilled units even when a quantity tolerance would permit a larger invoice. The two cash projections use the same opening liquidity and other receipts.


```r
case <- jsonlite::fromJSON(system.file("extdata", "invoice_negotiation.json",
    package="scmopencore"), simplifyVector=FALSE)
review <- scmopencore::reconcile_project_invoice(case)$commercial_review
print(review$negotiation$proposal)
print(review$contribution$delta)
```

A weighted index fixing can carry its publication day in `known_at`.
It must be available by the invoice day and by each supplied workflow or
negotiation decision day. A later fixing gives `UNDETERMINED` with
`INDEX_NOT_YET_KNOWN`. Undated fixings are caller-qualified inputs.

When both tolerances are breached, the claim includes the full invoiced
price of excess units and the price difference on the remaining units.
An approved credit returns `cumulative_invoiced_qty` and
`remaining_creditable_amount` for the next reconciliation. A price
credit preserves the invoiced quantity. Explicit payment and contribution
currencies must match the project currency. Convert foreign amounts before
submitting them and retain the conversion basis with the source records.
