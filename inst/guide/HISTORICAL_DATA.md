# Historical master data and stock replay

## Select a business-key version

Pass `key_fields=["site","material"]` to Python's `data.asof`, or `key_fields=c("site","material")` to R's `data_asof`. Each version has text business-key values, an ID, a payload in `value`, and four ISO-date bounds named `valid_from`, `valid_to`, `known_from` and `known_to`. End bounds may be null. The business and knowledge dates both include the start and exclude the end. In retrospective batch mode, the result lists one group per supplied key, with the selected payload or a gap or conflict. Excluded version IDs explain the interval decisions. These IDs are retrospective audit metadata. Only selected payloads may inform a simulated historical decision.

For publication revisions, supply `available_at` instead of the two knowledge bounds. A later publication closes the preceding knowledge interval within the same full business key and the same effective window. Two versions published on the same day are both visible until the next publication. Overlapping effective windows can still produce conflicts.

Suppose two prices have the same January effective date. The correction becomes known on February 1, when the first version's knowledge interval closes. A January 15 business-date query with knowledge as of January 31 selects the original price. Repeating that business-date query with knowledge as of February 1 selects the correction.

## Validate a quantity and convert it

In the quantity's field contract, specify `unit_field="uom"` and `allowed_units=["KG"]` to require kilograms. For a nullable quantity, set `missing_reason_field="reason"` and list the permitted codes in `allowed_missing_reasons`. Declare both referenced fields in the table schema. Set a reference’s `cardinality` to `many_to_one` when each child row must resolve to one specific parent. Two matching parent rows then produce an ambiguous-reference finding. Declare ordered date intervals in the table's `intervals` list, for example `{"start_field":"valid_from","end_field":"valid_to"}`. Use a nullable end field for an open interval. With `detail=true`, validation returns the original tables as `validated_tables` only if all rows satisfy the complete contract. A violating batch has a null view and sorted findings.

Use `detail=true` on unit conversion to obtain the applied factor in target units per source unit, its reduced numerator and denominator, and the signed rounding residual. For density 3 kg/L, converting 1 kg yields exactly 1/3 L. At two decimal places the posted quantity is 0.33 L, with a residual of 1/300 L. Converting zero with the same inputs preserves the reported factor.

## Continue from a closing stock balance

A `snapshot` has `through_day` (inclusive closing day) and `known_at` (knowledge used to prepare that closing balance). An opening of 6 at the close of day 3 already contains a receipt of 4 from day 2. A later receipt of 1 on day 4 gives a closing balance of 7. A newly discovered earlier receipt or a reversal referencing an event in the supplied pre-snapshot history requires rebasing on an earlier opening. Supply the complete event history for detecting those changes.

Record an open transfer in `incoming_transit` at its receiving location or receiving ownership pool, keyed by transfer ID with the quantity still in transit. A partial receipt reduces that amount. With `detail=true`, the result reports blocked and reserved units separately for each location. A pool trace also identifies which owner's account changed. Stock held without withdrawal rights contributes to physical custody and has zero availability for fulfillment.
