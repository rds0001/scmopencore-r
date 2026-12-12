# Release a complete engineering configuration

`bom.select_configuration` in Python and `bom_select_configuration` in R evaluate a configuration at business day `as_of`. The optional `engineering` model enumerates alternatives slot by slot. Supplying explicit `candidates` tests named proposals against the same rules. The example `configuration_release.json` is bundled with both packages.

Two motors of revision I and one controller of revision I cost 25 in total. Revision II motors require 1.5 units and one adapter per original motor. Three new motors at 3 and two adapters at 1 cost 11. Retaining the original controller at 5 gives 16. Replacing only the controller costs 21. Combining both replacements would cost 12, but violates the declared bus compatibility rule. The qualified configuration therefore costs 16. The dated bench test, firmware and licence must all be released.

## Parts, slots and substitutions

- `parts` lists `id`, `material`, `revision`, `functions` and optional `unit_cost`, `requires` and dated validity/knowledge bounds. Assign exactly one ID to each material/revision pair. Sharing a product class or material name confers no substitution permission. Quantities use the stated part's unit. Costs use one currency throughout. A missing unit cost means zero incremental cost for this comparison.
- `base_configuration` lists slots with `id`, base `part` ID and positive `qty`. Optional `required_functions` names the duties needed at that slot. By default all functions of the base revision are required. Top-level `required_functions` are duties needed somewhere in the finished configuration, including its extra components.
- Each substitution has a unique `id`, `from_part` naming the base slot part, `to_part` naming the replacement revision, positive `ratio` (default 1), `qualified` and optional `version`. The revision key on both sides is binding. A rule applies directly from the original slot, once. A reverse or two-hop operation requires its own engineering release. `valid_from` and `valid_to` constrain effective days. Optional `known_from` and `known_to` constrain the knowledge snapshot. Intervals include the lower bound and exclude the upper bound. Omitted lower bounds default to day zero, omitted upper bounds remain open. `known_at` defaults to `as_of`.
- `extras` maps each auxiliary part ID to a positive quantity per original slot unit. Both the replacement factor and extra quantities multiply the original required quantity. If two slots need the same adapter, both quantities count. Optional `additional_cost` is an incremental conversion cost per original slot unit. A rule may declare `provides_functions` for duties released for the assembled replacement and its adapters. Each installed component can also fulfil declared whole-system duties.
- `requires` references evidence IDs on a part, substitution, explicit candidate or joint rule. Use one ID per licence, firmware, inspection, installation qualification or other independent condition. `facts` maps IDs to true, false or null. A dated fact instead holds rows with `value`, valid and known bounds. Exactly one visible effective row supplies a decision. A gap or conflict requires review. Positive material availability cannot resolve a missing software licence.
- A rule's `application` is a map of required field values, compared with the model's `application` at the decision point. A known mismatch blocks and a missing value requires review. Use separate rule IDs for distinct approved versions whenever both are visible in one knowledge snapshot.
- Each `compatibility_rules` row has `id` and a list of part IDs. When every listed part is installed, `incompatible=true` blocks that joint configuration. Alternatively the row may impose shared `requires` gates. A joint rule may have valid and known bounds. These rules see all revision IDs, including adapters, once the entire bill has been assembled.
- Optional `available` declares a closed stock balance for this configuration. Omitted parts then have zero available units. Without this field, the output certifies the conditional technical bill and reports what to provision. With the field, any shortfall blocks release and identifies the additional quantity required. Different candidate evaluations use the same starting stock.

## Reading the result

Omit `candidates` to enumerate the base or one known direct rule per slot. The result labels combinations in sorted slot/rule-ID order, putting the base choice first at each slot. To test a proposal, supply for example `[{"id":"trial", "choices":{"drive":"motor-upgrade"}}]`. Omitted slots retain the base revision. Unknown rule IDs and wrong directions block the proposed configuration. The catalogue is a closed list of approved possibilities. A present rule whose `qualified` value is unknown remains conditional. `max_configurations` bounds explicit and generated proposals (default 10,000). Exceeding it returns `NOT_SOLVED` before enumeration.

`configurations` contains the slot decisions, rule versions, actual revision-specific quantities, extras, shortages, required measures and incremental cost. `failed` names negative findings and `missing` names unresolved evidence. A hard failure takes priority. A review candidate never becomes `best`. If a conditional alternative could rank ahead of the best releasable bill, the overall result is `UNDETERMINED` and still reports the releasable incumbent. If every configuration is blocked, the status is `INFEASIBLE`. Equal costs use candidate ID. When a part revision is outside the knowledge snapshot its functions, individual details and cost cannot support a release. Candidate cost is then unavailable.

The existing candidate-table profile also supports `required_components` and `incompatible_pairs` on each complete bill. With `qualification_detail=true`, physical deficits and conflicting pairs appear beside named gate results. This profile checks declared bills without searching for substitutes.

```python
import json
from importlib.resources import files
from scmopencore.bom import select_configuration

inputs = json.loads(files('scmopencore').joinpath('datasets/configuration_release.json').read_text())
report = select_configuration(**inputs)['value']
plan = report['configurations'][report['best']]
assert plan['cost'] == '16'
assert plan['components'] == {'motor-II':'3', 'adapter':'2', 'control-I':'1'}
```

```r
inputs <- jsonlite::read_json(system.file('extdata', 'configuration_release.json', package='scmopencore'))
report <- do.call(scmopencore::bom_select_configuration, inputs)$value
plan <- report$configurations[[report$best]]
stopifnot(plan$cost == '16', plan$components$adapter == '2')
```

For the substitute-kit workflow, pass `engineering` together with the candidates and their slot choices. The declared bill of each assembly must include every selected part and adapter. Additional installed parts participate in the same revision, evidence and joint compatibility checks. For each candidate, `component_delta` subtracts the original slot quantities from the offered bill. `engineering_cost` values the configured parts and substitution charges. Scheduling uses the candidate's material bill and resource calendar. A candidate may supply a `footprint` record with the inputs of product_footprint; the result preserves its coverage status and functional unit.
