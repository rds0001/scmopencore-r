# Reconciling field exchanges and partial payments

In W18 a physical event belongs to one serialized asset. Each exchange, return,
repair, release, scrap or new receipt represents one unit. An explicit `qty`
must equal one. When different generations reuse a serial number, supply the
same structured `{id, generation}` identity throughout the trace, and use
`asset_identities` or `item_identities` to map local IDs to these identities.

For a proposed exchange the stock ledger withdraws every part in the scheduled
job's `spares_required`. For an observed exchange, a work slip may contain
`withdrawals`, a map of part IDs to whole units. It must include one unit of the
serialized replacement part. Without this map the ledger records only the one
confirmed serialized exchange. Qualified release of the returned core restores
one unit of its own material. Accessory kits used on site remain consumed. The
reported activity cost and emissions use the declared all-in per-event rates.
A different kit mix does not independently reprice that event.

Each confirmed payment references one incurred activity through `for_event`,
identifies its asset, and specifies the day, knowledge day and nonnegative
amount paid in the restoration currency. An explicit `currency` must match.
Use the same optional `transaction_id` when the work-order ledger and bank
statement refer to the same payment. Matching asset, activity, value date and
amount identify consistent copies of the posting. Conflicting copies produce
a reconciliation error. Two genuine installments can have equal amounts and
distinct transaction IDs. Without a bank ID the unique observation ID is
the posting key. A transfer settling several activities requires separate
identifiable allocation lines; refunds, exchange-rate conversion and netting
are outside this profile.

For an exchange costing 10 and a return costing 3, initial cash of 15 and
one bank payment of 4 leave cash of 11 and an incurred unpaid amount of 9.
Entering the bank confirmation under a second document ID leaves both figures
unchanged when it carries the same transaction ID. An additional payment of 3
leaves cash of 8 and an unpaid amount of 6. The observed ledger admits a record
when its effective date is within the observation horizon and its knowledge
date is within the inquiry's information cutoff. Projected ledgers instead
apply the declared payment lag. Each ledger reports `settled_amount` and
`outstanding_amount` at its cutoff.

## Documented asset paths

Call the native recall trace with `detail=True` in Python or `detail=TRUE` in R to request `asset_paths`. An event visible at the effective and knowledge cutoffs with explicit `lines` also enables this field. Each row gives the affected asset identity, including its generation when supplied, and the event IDs on a shortest documented path from an affected input to that asset. Among paths with the same number of events the method chooses the lexicographically smallest sequence of event IDs. The sequence follows causal event order.

For example, a confirmed transformation `batch` from the affected input to lot L and a later installation `mount` of L produce the path `["batch", "mount"]`. An unrelated installation contributes no event to that path. Lines within one event take their inputs simultaneously. The complete set of touched events and any gaps in coverage remain separately visible in the trace.
