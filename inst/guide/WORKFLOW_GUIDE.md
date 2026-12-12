# Operational and commercial workflows

Each example uses local synthetic input. Inspect the decision, binding constraints and alternatives before quoting a customer.

## W01 · quote customer solution

Two controllers on hand must protect a one-unit fixed future commitment on day one. Each two-controller kit is thus promiseable starting with its own new receipt, day 3 or 2. Compare the same committed FAT, outage and settlement trace as in the independent bid oracle. Both 40 kg freight legs over 100 km at .06 kg/tkm produce .24 kg CO2e. Against the explicitly identical reference bid, capped damages avoided equal 100. Funding the faster receipt for 60 improves net margin by 40. An expedite fee of 100 breaks even.

```r
case <- scmopencore::workflow_example("W01")
decision <- scmopencore::quote_customer_solution(case)
print(decision)
```

## W02 · assess order insertion

The indivisible residual of bound work occupies the only cell [1,3). The new job occupies [3,5), one day late. Net 80-50-10=20. Only the new component is debited against current opening stock.

```r
case <- scmopencore::workflow_example("W02")
decision <- scmopencore::assess_order_insertion(case)
print(decision)
```

[Portfolio inputs and worked examples](PORTFOLIO_OPERATIONS.md)

Add the comparison record to price existing-order delays and alternative machines. [Costing an order in a live production calendar](ORDER_INSERTION.md)

## W03 · select substitute kit

Original board is absent. A qualified controller and adapter can be tested on day one, finishing on day two.

```r
case <- scmopencore::workflow_example("W03")
decision <- scmopencore::select_substitute_kit(case)
print(decision)
```

## W04 · assess engineering change

Four existing components become two acceptable heads; third costs 12. Extra labor costs 16. A surcharge of 35 leaves 7 incremental contribution. Acceptance moves from 4 to 6, cash receipt at 8, peak 28.

```r
case <- scmopencore::workflow_example("W04")
decision <- scmopencore::assess_engineering_change(case)
print(decision)
```

## W05 · allocate scarce components

The priority-zero eligible kit takes both chips despite inferior margin. One extra chip would allow the other eligible order, adding 80 gross or 75 net.

```r
case <- scmopencore::workflow_example("W05")
decision <- scmopencore::allocate_scarce_components(case)
print(decision)
```

## W06 · plan commissioning

Kit complete at 2; job released at 3; occupied team has no capacity until 4. Install [4,5), test [5,6), customer payment 7. Opening 10 minus expense 50 gives funding need 40.

```r
case <- scmopencore::workflow_example("W06")
decision <- scmopencore::plan_commissioning(case)
print(decision)
```

## W07 · plan partner rebalance

Optionally pass guaranteed_service with the stage records and demand bounds for the same network. Its status and service-time plan are reported separately. A failed stage check prevents an overall OK. The calculation uses the supplied stage assumptions and does not infer demand bounds from a single transfer plan.

For the dated comparison of independent EOQ replenishment with coordinated purchasing and transfers, see the [partner inventory policy guide](PARTNER_POLICIES.md).

5 entitled on hand + 3 in transit - 2 external backorders = 6 echelon stock. Only 5-1-2 = 2 can actually be shipped. Cost is 2x2+2x10=24 versus 40.

```r
case <- scmopencore::workflow_example("W07")
decision <- scmopencore::plan_partner_rebalance(case)
print(decision)
```

## W08 · coordinate recovery

Use known_at for dated approvals and planning_day for the first new activity. An action costing more than its approval_limit requires approval_granted to be true. Supply kg_co2e for each action to report action_kg_co2e per bundle. The empty bundle adds zero. With max_action_kg_co2e, bundles over the limit or with incomplete emissions cannot win. Only incremental emissions from the selected actions count.

Without delay stages finish at 3, otherwise at 8 (200 penalty). AIR improves by three days for 90 (total 170). SECOND restores all five for 150 (total 150). Both cost 240. Therefore select SECOND.

```r
case <- scmopencore::workflow_example("W08")
decision <- scmopencore::coordinate_recovery(case)
print(decision)
```

## W09 · price spares service

For a common installed_base of assets with id and revision, give each pool exchange_approvals containing revision and qualified. Every distinct installed revision needs approval. A refusal excludes the pool. Missing evidence leaves qualification open. max_cost caps the annual pool charge plus expected backlog costs over the supplied paths. Scenario outputs include the daily backlog, its sum in unit days, and ending serviceable stock.

Half-probability heavy case leaves one unit unserved on each of two days in the single pool. Weighted shortage cost is 4. A no-demand path contributes zero to weighted immediate fill numerator and denominator. Only two spares clear the 75% target.

```r
case <- scmopencore::workflow_example("W09")
decision <- scmopencore::price_spares_service(case)
print(decision)
```

## W10 · plan field service

The team reaches the customer on day one, finishes at three, and returns at four. Both directions count in 2x7x3 = 42.

```r
case <- scmopencore::workflow_example("W10")
decision <- scmopencore::plan_field_service(case)
print(decision)
```

[Portfolio inputs and worked examples](CREW_DISPATCH.md)

## W11 · plan obsolescence

Three demand units require a final buy of 3 at 3 each. Two installed upgrades remove exactly two needs on day one for a one-time cost of 4, leaving a total of 4+3=7.

```r
case <- scmopencore::workflow_example("W11")
decision <- scmopencore::plan_obsolescence(case)
print(decision)
```

[Portfolio inputs and worked examples](RETROFIT_FLEET.md)

## W12 · compare customer solutions

A dated product footprint declares the service represented by one unit. Its
`functional_unit` must match the common customer service. A mismatch returns
`FOOTPRINT_UNIT_MISMATCH` for that alternative and excludes it from the frontier.

The discounted one-year refund is 11/1.1=10. FAST is quicker, ECO is cheaper and lower carbon. DOMINATED loses to both and one spare is not comparable to an entire section.

```r
case <- scmopencore::workflow_example("W12")
decision <- scmopencore::compare_customer_solutions(case)
print(decision)
```

Provide initial_cash for the common opening balance and signed, dated payments for each alternative. The cash trace reports peak external funding. With a funding_limit, an unresolved milestone leaves the alternative pending. Product emissions are kilograms CO2e per declared functional unit. The benchmarks compare purchase_price and standalone_ready_day independently over all qualified alternatives with the requested functional unit. Missing quotes or dates are listed for follow-up.

## W13 · reconcile project invoice

Indexed 10*(0.5+0.5*12/10)+1 = 12. Five units already invoiced leave three accepted. Cash moves 10 - 36 + 30 = 4 with a trough of -26.

```r
case <- scmopencore::workflow_example("W13")
decision <- scmopencore::reconcile_project_invoice(case)
print(decision)
```

[Portfolio inputs and worked examples](INVOICE_NEGOTIATION.md)

## W14 · plan replenishment

Every strictly earlier history yields forecast 3. Known order 4 consumes all three forecast units in its bucket. Opening 4 supplies that order. Period-one receipt 3 needs period-zero release.

```r
case <- scmopencore::workflow_example("W14")
decision <- scmopencore::plan_replenishment(case)
print(decision)
```

## W15 · compare supply networks

A lane minimum_qty applies whenever the lane is used. Excess units consume capacity and incur the full price with no salvage credit. Set max_lead_time by customer to restrict eligible lanes using lead_time. Set decision_stage to opening on a capacity module to buy it before demand is known. Its cost counts against max_fixed_cost and is charged in every state. Other modules are recourse purchases. Assign dependency_groups to sites and list failed groups by scenario in scenario_outages. A shared failure disables every linked outbound lane. Open sites still incur fixed costs. Set max_fixed_cost to cap site opening charges and max_cvar to bound the tail of total scenario costs. The selected sites are common to all states. Inspect scenario_shipments for purchased units by lane, including any surplus. Reconcile scenario_costs with the physical plan.

Opening each facility before knowing demand yields state costs (7,9) and (4,12). Both have expected cost 8. Upper-half CVaR is respectively 9 and 12 so FIXED wins.

```r
case <- scmopencore::workflow_example("W15")
decision <- scmopencore::compare_supply_networks(case)
print(decision)
```

[Portfolio inputs and worked examples](PORTFOLIO_OPERATIONS.md)

## W16 · select trade route

Each route may supply origin_check, diligence_check, product_check, customs_check and cbam_check as arguments to the respective trade methods. Inspect checks for the individual findings. Exclude duties and CBAM from the supplied price and charges. The workflow adds duty or the settlement economic cost including nonrecoverable tax, converts it using customs_fx_to_currency when the transaction currency differs, and converts CBAM cash cost from EUR using eur_to_currency for other currencies. Missing cash prices or exchange rates leave the route unpriced.

Only the qualified transaction can ship. Missing permit evidence for UNKNOWN and confirmed sanction for BAD preclude their lower prices.

```r
case <- scmopencore::workflow_example("W16")
decision <- scmopencore::select_trade_route(case)
print(decision)
```

## W17 · value information

Supply both `signal_day` and `commitment_day` for a dated decision. A signal received on the binding day can still change the choice. A later signal has zero gross decision value. The perfect-information benchmark assumes timely revelation of the state.

Both unsignalled actions have mean cost 5. The perfect signal chooses 1 in S and 3 in T, mean 2. Net 5-2-0.5-1=1.5; the same 1.5 of fees and delay must be financed.

```r
case <- scmopencore::workflow_example("W17")
decision <- scmopencore::value_information(case)
print(decision)
```

## W18 · plan recall

With complete recorded genealogy and one qualified known device, the single visit finishes at three. The second late-known event stays outside the inquiry.

```r
case <- scmopencore::workflow_example("W18")
decision <- scmopencore::plan_recall(case)
print(decision)
```

