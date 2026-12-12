\name{assess_order_insertion}
\alias{assess_order_insertion}
\alias{select_substitute_kit}
\alias{assess_engineering_change}
\alias{allocate_scarce_components}
\alias{plan_commissioning}
\alias{plan_partner_rebalance}
\alias{coordinate_recovery}
\alias{price_spares_service}
\alias{plan_field_service}
\alias{plan_obsolescence}
\title{Integrated order, material, scheduling and service workflows}
\description{Evaluate a dated planning case using the listed native supply-chain calculations. Supply one named list, including the argument records of the component calculations.}
\usage{
assess_order_insertion(inputs)
select_substitute_kit(inputs)
assess_engineering_change(inputs)
allocate_scarce_components(inputs)
plan_commissioning(inputs)
plan_partner_rebalance(inputs)
coordinate_recovery(inputs)
price_spares_service(inputs)
plan_field_service(inputs)
plan_obsolescence(inputs)
}
\arguments{\item{inputs}{A named list. The fields for each workflow are given below. Day zero is the first planning bucket. Supply decimal quantities or monetary values as numbers or character strings. Identifiers are case-sensitive.}}
\details{
For order insertion, dated component requirements use the actual issue day
and the workflow knowledge cutoff. The optional \code{comparison$aggregate_period_days}
sets the number of days in each pooled resource period. The default pools
the remaining horizon. The \code{aggregate_capacity} comparison reports
period budgets and consumption alongside the daily overload replay.
The commissioning portfolio accepts
\code{list(commissioning_portfolio=reference_world("W03"))}. Its
daily site-specific material review, shared crew plan and independent
project schedules are documented in PORTFOLIO_OPERATIONS.md, along with
dated changes to section requirements, release dates and licence decisions.

The field service workflow accepts \code{unit_wait_cost} per person and
time unit. It reports total waiting time, waiting cost and combined
travel and waiting cost. If the required tour cannot be dispatched,
\code{unserved_jobs} identifies the jobs without an assignment.

\describe{
\item{\code{assess_order_insertion} (W02)}{Capacity and material constraints apply to existing and proposed operations. Nonpreemptible work in progress keeps its occupied resource and remaining duration. The candidate bill of materials is issued once, with opening stock supplied after existing issues. Alternatively, pass \code{list(manufacturing=reference_world("W02"))} to select and schedule the largest complete on-time order portfolio. Components are issued on assembly day, inspection follows the next day and completion is the following boundary. In the manufacturing world, \code{rounding_scope="order"} pools material requirements across the order before rounding up. With \code{"kit"} the planner rounds each component per kit. See the installed workflow guide for daily bookings, calendar vectors and the replay tables. The single-candidate objective minimises the latest candidate completion. Margin includes lateness penalties. With a \code{comparison} record, the workflow costs the existing book with and without the candidate, including customer damages and mode costs. It reports exact and FIFO/EDD/SPT finite schedules, a material-constrained capacity relaxation, machine and order changes, and its economic decision. See the installed ORDER_INSERTION.md guide and order_insertion_comparison.json example. Input fields include \code{as_of}, \code{existing_operations}, \code{wip}, \code{candidate_operations}, \code{capacities}, \code{opening}, \code{receipts}, \code{material_demand}, \code{gates}, \code{candidate_bom}, \code{consume_at}, \code{due_day}, \code{price}, \code{incremental_cost}, \code{late_penalty_per_day}.}
\item{\code{select_substitute_kit} (W03)}{Test each applicable configuration against its facts and validity dates. Apply its material requirements at the stated operation and compare feasible completion dates, then additional cost and identifier. Input fields include \code{candidates}, \code{facts}, \code{as_of}.}
\item{\code{assess_engineering_change} (W04)}{Explode both configurations and apply qualified reuse to available material. Optional \code{execution} reconciles installed assets, deposits, open purchase commitments, noncash impairment and dated costs for both configurations. Supply \code{milestone_work} to bind acceptance to completion of change-specific tasks. See the installed guide ENGINEERING_CHANGES.md. Price the remaining procurement and work, revise milestone dates and evaluate the cash required before milestone receipts. Input fields include \code{old_bom}, \code{new_bom}, \code{available}, \code{reuse_rules}, \code{unit_costs}, \code{additional_work_cost}, \code{change_price}, \code{currency}, \code{initial_cash}, \code{cost_day}, \code{jobs}, \code{changed_durations}, \code{milestones}.}
\item{\code{allocate_scarce_components} (W05)}{Use \code{list(scarce_portfolio=reference_world("W07"))} to compare whole-order awards for the same materials, bottleneck hours and penalties. FIFO requires observed order arrival days. See PORTFOLIO_OPERATIONS.md in the installed guide. Explode each qualified whole order and optimise tier counts, then contribution, subject to complete-order component availability. Re-solve each capacity change to obtain its incremental value. Input fields include \code{orders}, \code{supply}, \code{changes}.}
\item{\code{plan_commissioning} (W06)}{Schedule dependent activities against resource capacity, receipt dates and prerequisite evidence. Completion triggers each section payment after its contractual lag. Expenses enter the day-specific cash ledger. Input fields include \code{activities}, \code{capacities}, \code{opening}, \code{receipts}, \code{material_demand}, \code{gates}, \code{sections}, \code{currency}, \code{initial_cash}, \code{expenses}.}
\item{\code{plan_partner_rebalance} (W07)}{Optional guaranteed_service passes stage assumptions to multiechelon_guaranteed_service and returns the separate service-time plan and status. Calculate entitled echelon stock from the ownership tree. Transfers use local on-hand inventory after protected quantities, and compete against the specified shortage cost. Supply \code{policy_comparison} to compare local EOQ and safety-stock replenishment with coordinated procurement and transfers on the same calendar. Supply \code{distribution_replay} for the multi-material rolling simulation with firm orders, disposition rights, dated forecasts, joint demand/transit shocks, purchases and capital. See DISTRIBUTION_REPLAY.md and distribution_replay.json. The installed PARTNER_POLICIES.md guide and partner_policies.json example explain capital and service reconciliation. Input fields include \code{root}, \code{edges}, \code{inventory}, \code{transit}, \code{external_backorders}, \code{demand}, \code{protected}, \code{lanes}, \code{shortage_cost}.}
\item{\code{coordinate_recovery} (W08)}{Supply known_at for dated approvals and planning_day for the first new activity. An action above its approval_limit requires approval_granted. Supply kg_co2e per action and an optional max_action_kg_co2e limit. Inspect rejection_reasons for missing or denied qualification and conflicting actions. Revise the disrupted receipt arrival and compare qualified compatible action subsets. Each alternative modifies receipts or dated capacity before a fresh schedule and cash calculation. The objective includes action cost and lateness penalties. Input fields include \code{operations}, \code{capacities}, \code{opening}, \code{receipts}, \code{material_demand}, \code{gates}, \code{disruption}, \code{options}, \code{due_day}, \code{daily_penalty}, \code{initial_cash}, \code{currency}.}
\item{\code{price_spares_service} (W09)}{Use installed_base with asset identifiers and revisions, exchange_approvals per pool and an optional max_cost. Each scenario reports backlog, downtime in unit days and ending stock. Simulate repair and spare inventories for each pool and scenario. Aggregate immediate service and demand with scenario weights. Compare eligible pools by cost including waiting-unit days. Optional pool cycles add delivery and repair transit, yield, and a common target_sla with bounds for pending restorations. Input fields include \code{scenarios}, \code{pools}, \code{target_fill}, \code{unserved_unit_day_cost}.}
\item{\code{plan_field_service} (W10)}{Require the evidence specified by each job, then dispatch skill-compatible teams with their carried spares, service windows and route constraints. Convert travel distance to cost. Input fields include \code{jobs}, \code{teams}, \code{travel_time}, \code{distance}, \code{evidence}, \code{unit_travel_cost}.}
\item{\code{plan_obsolescence} (W11)}{Compare a final purchase with qualified retrofit programmes. Apply effective dates and capacity limits before evaluating each demand and repair-return path. Include programme cost in expected cost. The optional shelf profile applies dated final orders and per-lot expiry. Alternatively pass fleet for whole-asset exchanges under shared window capacities, per-asset retention costs and support deadlines. The portfolio input evaluates last buy, directed qualified retrofit and capacity-limited repair on one common dated asset failure tape, including successor parts, inventory balances and terminal value. Optional service_obligations specify the named assets and half-open month intervals requiring hardware life and software support. Full service also requires fulfillment of every failure obligation. See the installed guide RETROFIT_FLEET.md and the obsolescence_policies example. Input fields include \code{scenarios}, \code{opening_stock}, \code{quantities}, \code{unit_cost}, \code{shortage_cost}, \code{holding_cost}, \code{salvage_value}, \code{programs}.}
}}
\value{A named list with \code{workflow_id}, \code{status} and workflow-specific decisions and supporting quantities. Infeasible or missing-evidence cases carry their status through to the decision.}
