# Screening, tariff thresholds and corrective measures

The following three controls use dated rule profiles supplied by the caller. Each profile needs an id, version, source, scope, valid_from and known_from. Evaluate a transaction with an effective date and a separate knowledge cutoff. A profile scope can match fields such as destination, product code or procedure. Record the source and edition that justify those choices.

## A value threshold on one tariff measure

For a synthetic compound measure with a lower customs-value threshold of EUR 100, set `ad_valorem="0.03"`, `specific_per_unit="0.4"`, `unit="KG"` and `value_threshold={"comparison":"ge","amount":"100","currency":"EUR"}`. A qualifying two-kilogram shipment worth exactly EUR 100 incurs EUR 3 plus EUR 0.80. With comparison `gt` the same shipment falls outside this measure. Other applicable duties can still be assessed. Use decimal strings for high-precision money and supply the customs value already converted using the applicable valuation rule.

## Conflicting screening rules

Use the `screening_table` profile of `trade.evaluate_rules` (R function `trade_evaluate_rules`). Rules group by issue. Each has an id, priority, effect and an `all` list of required predicates. A predicate such as `{"fact":"destination","type":"text","op":"in","value":["A","B"]}` returns unknown when the destination is missing. An empty list of predicates is an explicit unconditional rule.

A specific licence exception may take precedence over a general rule within the same issue if the profile author assigns the exception the lower numeric priority. Two matched rules at the same winning priority with opposite effects produce REVIEW. A known blocking rule on another issue continues to block the transaction. The result gives the matched rules, potentially decisive pending rules and missing facts. This table evaluates facts supplied by the caller. An actual sanctions or licence determination requires the applicable instruments and evidence.

## Implementation and evidence of effectiveness

The `corrective_actions` profile of `trade.due_diligence` checks a known action plan. Each required action identifies its risk and deadline. Supply a completion record and a separate effectiveness assessment with their own dates, knowledge dates, risks and sources. The effectiveness assessment carries a Boolean finding.

For a 1 March deadline, completion evidenced on 1 March is on time. If a positive effectiveness finding first becomes known on 3 March, a 2 March knowledge snapshot still reports UNVERIFIED. On 3 March the positive finding can support PASS. A negative finding blocks the control. A late action remains open for disposition even when its subsequent assessment confirms effectiveness.

## Forced labour product decisions in the EU

Use `trade.product_restrictions` (R function `trade_product_restrictions`) with profile kind `forced_labour_decision` for a dated decision concerning a specific product. Article 3 covers placing a product on the EU market, making it available there and exporting it from the Union. The product prohibition applies from 14 December 2027. Article 20(4) addresses decisions establishing a violation. Under Article 21(3), withdrawal by the lead competent authority has prospective effect. [Regulation (EU) 2024/3015, Articles 3, 20, 21 and 39](https://eur-lex.europa.eu/eli/reg/2024/3015/oj/eng)

Specify a product or lot identifier and the transaction's `market_action` (`place_eu`, `make_available_eu`, or `export_eu`). Each supplied authority decision needs an id, product_id, effective_from, known_from, verified flag, issuing authority and source_ref. The caller's documented scope_match assessment must cover the product and supply chain identified in the decision. A matching verified decision blocks the transaction. An application for review leaves it blocked. A verified withdrawal needs its own effective and knowledge dates, a reference and the same authority. It reopens assessment of the underlying Article 3 prohibition. Absence of a matching decision leaves the outcome undetermined. The profile uses caller-supplied evidence. It does not investigate labour conditions, adjudicate authorities' findings, or determine disposal and customs enforcement measures.

## Restricted substances in electrical equipment

Use `trade.product_restrictions` in Python or `trade_product_restrictions` in R
with profile kind `rohs_annex_ii`. Set the profile scope to the qualified market
and product population. The calculation uses Annex II of Directive 2011/65/EU
in its 1 July 2026 consolidation. Both the assessment and knowledge dates must
reach that date. Concentrations in this profile are milligrams per kilogram
of the individual homogeneous material. Provide all ten analytes for each
material: PB, HG, CD, CR_VI, PBB, PBDE, DEHP, BBP, DBP and DIBP.

Each transaction supplies a list of materials and a Boolean `materials_complete`.
Each material has a unique `id`, a `basis` of `homogeneous_material` and a
`measurements` mapping keyed by analyte. A cadmium result from one test report
can be represented as follows.

```json
{"CD":{"unit":"mg/kg","source_ref":"lab-17/page-2","known_from":"2026-09-10","lower":0,"upper":100}}
```

For a point determination set the lower and upper bounds to the measured value.
For a result below the laboratory reporting limit, use a supported lower bound
and the reporting limit as the upper bound. An interval from 0 to 100 mg/kg
meets the cadmium maximum. An interval from 90 to 110 leaves the result
undetermined. A lower bound above 100 triggers review for that material even
when every other material is below its limit. An incomplete list of materials
or missing analyte evidence precludes a passing screen. The result gives one row
per material and analyte with the threshold, interval and report reference.

A passing screen covers the supplied Annex II concentrations. Market
applicability, treatment of spare parts and toys, Annex III/IV exemptions,
and conformity documentation need separate assessment. An above-limit finding
therefore triggers REVIEW before a legal disposition. [Directive 2011/65/EU, Annex II](https://eur-lex.europa.eu/eli/dir/2011/65/2026-07-01/eng)

## Candidate List substance in an assembled product

For a professional recipient use profile kind `reach_article_33_recipient`.
This evaluates Article 33(1) for one identified Candidate List substance and one
recipient. Supply a dated, externally verified list entry as `candidate` with
`name`, `source_ref`, `included_from` and `known_from`. Classify constituent
articles and the applicable mass denominator before calling the method. Describe
the delivery with `recipient_kind="professional"`, `recipient_id`,
`articles_complete` and `articles`. Each article record contains these fields:

```json
{"id":"PIN","basis":"article","unit":"g","article_g":10,"substance_g":"0.011",
 "substance":"Example SVHC","source_ref":"lab-pin","known_from":"2026-12-07"}
```

This example pin contains 0.11% by weight. A much heavier housing in the same
product leaves the pin's information requirement intact. For proof of communication,
attach `notice` to the pin with `article_id`, `recipient_id`, the substance
name as `substance`, `provided_on`, `known_from`, `source_ref` and a verified
Boolean `safe_use_information_complete`. This last field records the supplier's
review that the information provided suffices for safe use. At exactly 0.1% the
concentration on its own does not trigger this provision. Consumer requests
follow the separate Article 33(2) procedure. [REACH, Article 33](https://eur-lex.europa.eu/eli/reg/2006/1907/2026-06-22/eng) · [Court of Justice, case C-106/14](https://eur-lex.europa.eu/legal-content/EN/TXT/?uri=CELEX:62014CJ0106)

## Weighing electrical and electronic equipment

For a consignment with a qualified product scope, `kind="eee_weight"` calculates
the EEE mass basis in kilograms under Article 2(a) of Regulation (EU) 2017/699.
Supply `items_complete` and an `items` list. Each item needs an ID, a count,
documented `in_scope`, per-unit `gross_kg`, `source_ref` and `known_from`.
Supply the following five mutually exclusive per-unit amounts in `excluded_kg`,
including explicit zeros where the packing record confirms none.

```json
{"packaging":3,"batteries_accumulators":2,"instructions_manuals":0.5,
 "nonelectrical_accessories":1,"consumables":0.5}
```

Four units at 30 kg shipping weight each yield 92 kg of EEE. Electrical and
electronic accessories remain included. A missing battery weight leaves the
consignment total undetermined. The result still reports separately accounted
mass. Member State totals, collected waste and national fee schedules require
additional inputs and decisions. [Regulation (EU) 2017/699, Article 2](https://eur-lex.europa.eu/eli/reg_impl/2017/699/oj/eng)

## Food-contact packaging and PFAS

Use `trade.product_restrictions` (R: `trade_product_restrictions`) with profile kind `ppwr_food_contact_pfas` and the usual dated profile and scope. Provide the qualified transaction flags `food_contact_packaging`, `placing_on_union_market`, `other_union_prohibition` and `proof_requested`. The branch screens placement from 12 August 2026. A PASS applies to these supplied PFAS facts.

The `assay` identifies the same packaging and carries `source_ref`, `sample_day`, `known_from` and optional exclusive `known_to`. Supply closed concentration intervals as `{lower, upper}`. For `max_targeted_ppb` use the highest qualified individual targeted result, excluding polymers. For `sum_targeted_ppb` use the targeted sum excluding polymers, after precursor degradation where applicable. For `all_pfas_ppm` use the total including polymers. The prohibited thresholds are 25 ppb, 250 ppb and 50 ppm respectively, including equality. A result straddling a threshold leaves the assessment undetermined unless another result establishes a prohibition. Laboratory scope, chemical identity and analytical coverage must be established upstream.

`total_fluorine_mg_kg` is a separate measurement. Above 50 mg/kg a request for attribution calls for documentary proof of the quantity of fluorine from PFAS or other sources. Record the evidence in `fluorine_attribution_documented` for the dated assay. A total-fluorine observation alone cannot establish the concentration of all PFAS. [Regulation (EU) 2025/40, Article 5(5), pages 38–39](https://eur-lex.europa.eu/eli/reg/2025/40/oj/eng/pdf)

## Packaging metals and reusable plastic crates

Use `ppwr_packaging_metals` with `placing_on_union_market` and the packaging or component's `component_id`. Supply an `assay` for that same ID with `sample_day`, `source_ref`, `known_from` and optionally exclusive `known_to`. Under `mg_per_kg` give lower and upper bounds for each of `lead`, `cadmium`, `mercury` and `chromium_vi`. For example, intervals fixed at 40, 20, 20 and 20 mg/kg respectively meet the inclusive sum limit. Test each component separately. A supplier's average across components cannot support this result. The result concerns the four-metal limit in Article 5(4). [Regulation (EU) 2025/40, Articles 5 and 70](https://eur-lex.europa.eu/eli/reg/2025/40/oj)

When the lower bound exceeds 100 mg/kg, set `derogation` to `none` if no exception applies. Use `plastic_crate_or_pallet` for the closed-loop route. Supply `loop_evidence` with its `source_ref`, matching `component_id`, `effective_day`, `known_from` and optional `known_to`. Use the following fields for the evidence established by the responsible operator.

| Inputs | Meaning |
| --- | --- |
| `plastic_crate_or_pallet`, `closed_controlled_chain`, `controlled_recycling`, `crate_pallet_recyclate` | Product identification, controlled loop, controlled manufacture or repair and origin of recycled feedstock |
| `other_material_percent`, `other_material_technically_minimal` | Actual weight percentage of other material, and evidence that this amount is technically necessary |
| `no_intentional_introduction`, `excess_from_recyclate_only`, `permanent_visible_id` | Origin of contamination and permanent visible identification |
| `dispatched`, `returned_to_authorised_recipient`, `lifecycle_complete` | Counts for the same cohort of affected units and whether its lifecycle has ended. A return rate below 90% during an open lifecycle remains unresolved. |
| `retired_units_authorised_disposal_or_recycling`, `inventory_accountability` | Treatment of units removed from service and the inventory and accountability system |
| `applicable_declaration_and_reporting_met`, `four_year_document_availability` | Annual declarations and reports or the applicable voluntary agreement, and technical documentation available for at least four years |

A missing condition produces an unresolved result unless another condition already fails. The output lists failed and missing conditions. [Decision 2009/292/EC, Articles 2–5](https://eur-lex.europa.eu/eli/dec/2009/292/oj)


For the `recycled_glass` route provide `glass_evidence` with the same component, source and date fields as the plastic dossier. Supply `glass_packaging`, `no_intentional_introduction`, `excess_from_recyclate_only` and `measurements_and_methods_available`. Identify a furnace in `furnace_id` and a window ending in `last_control_month` (YYYY-MM). Each `monthly_controls` entry contains a unique ID, furnace ID, month, sample day, source reference, known-from date, representative flag and four-metal sum in `sum_mg_per_kg`. A twelve-month mean strictly above 200 mg/kg triggers a report. Use `required_report_submitted` to confirm that the report with all required contents reached the competent authority. The assessment concerns the specified furnace and window. Review every consecutive window for every furnace. A within-limit component assay alone makes no determination about the furnace reporting duty. [Decision 2001/171/EC, Articles 3–5](https://eur-lex.europa.eu/eli/dec/2001/171/oj)

For lead-containing crystal packaging placed on the market use `crystal_glass`. The `glass_evidence` dossier identifies `melt_day` and the established conditions `annex_i_crystal_category`, `any_intentional_lead_necessary`, `surface_barrier`, `lead_free_transition_measures`, `producer_permanently_identified`, `free_return_information`, `identifiable_channels`, `controlled_collection`, `returns_to_original_producer` and `closed_loop_records_available`. For material melted on 31 December 2028 and placed the same day the screen calls for individual review. Article 5a(3) allows manufacture until that day, while Article 5a(4) expressly covers placement of material manufactured before that day. [Delegated Decision (EU) 2026/1948](https://eur-lex.europa.eu/eli/dec_del/2026/1948/oj)

Where a CBAM annual ledger includes `commodity_code`, the 2026 profile checks the CN sector for each visible entry before computing total eligible mass. It compares a verified allocation good to the selected ledger entry by sector and, when supplied, by CN code at their common precision. For example, CN 2523 10 00 (cement clinker) cannot use an import entry classified as hydrogen. An unfamiliar code requires qualified classification. The mapping uses the packaged 2026 benchmark codes and electricity. [CBAM Regulation, Annex I](https://eur-lex.europa.eu/eli/reg/2023/956/2025-10-20/eng)

For a PFAS assessment of an identified packaging component, give the same `component_id` on the transaction and its laboratory assay. A result from a differently identified component supplies no concentration evidence for the item assessed. A quantity-limited licence can report its remaining balance even when the requested quantity is unknown. That request remains undetermined.
