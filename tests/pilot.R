library(scmopencore)

portfolio <- customer_solution_example()
plan <- plan_customer_solution(portfolio)
stopifnot(plan$status == "OK", plan$total_kits == "4",
          identical(plan$requirements, list(CTRL = "4", SENSOR = "8")),
          identical(plan$selected_on_time_projects, list("P-A", "P-B")),
          plan$on_time_kits == "3", plan$on_time_project_margin == "190",
          identical(plan$unused_inventory_at_start, list(CTRL = "0", SENSOR = "2")),
          plan$baseline$finish_days[["P-C"]] == 6L,
          plan$disrupted$finish_days[["P-C"]] == 11L,
          plan$disrupted$penalty == "200", plan$disrupted$net_margin == "50",
          plan$alternatives$AIR$penalty == "80", plan$alternatives$AIR$net_margin == "80",
          plan$best_recovery == "SECOND", plan$net_recovery_improvement == "50")

p <- portfolio
p$qualified_recovery_options[[2L]]$mode <- "additional"
p$qualified_recovery_options[[1L]]$mode <- "expedite"
stock <- plan_customer_solution(p)$alternatives
stopifnot(stock$SECOND$ending_inventory$CTRL == "1", stock$AIR$ending_inventory$CTRL == "0")

# Results follow the bookings and known state. Frozen example projections are metadata.
p <- portfolio
p$frozen_method_inputs <- p$reference_bindings <- NULL
p$bom$qty <- "999"
stopifnot(identical(plan, plan_customer_solution(p)))
p$disruption$known_day <- 3
early <- plan_customer_solution(p)
stopifnot(early$best_recovery == "NONE", early$on_time_kits == "4",
          early$alternatives$AIR$status == "INELIGIBLE")

p <- portfolio
p$nonmaterial_prerequisites[[2L]]$ready_day <- NULL
unknown <- plan_customer_solution(p)
stopifnot(unknown$status == "UNDETERMINED", is.null(unknown$best_recovery),
          is.null(unknown$disrupted$penalty))

p <- portfolio
p$qualified_recovery_options[[2L]]$available_capacity <- "0"
air <- plan_customer_solution(p)
stopifnot(air$best_recovery == "AIR", air$alternatives$SECOND$status == "INELIGIBLE")
p$qualified_recovery_options[[1L]]$additional_cost <- "120"
stopifnot(plan_customer_solution(p)$best_recovery == "NONE")

p <- portfolio
p$nonmaterial_prerequisites[[3L]]$valid_through_day <- 4L
blocked <- plan_customer_solution(p)
stopifnot(blocked$status == "INFEASIBLE", is.null(blocked$best_recovery),
          is.null(blocked$disrupted$net_margin), !length(blocked$disrupted$schedule))

p <- portfolio
p$resource_contract$test_kit_capacity_per_day <- "2"
finite <- plan_customer_solution(p)
stopifnot(finite$baseline$status == "OK",
          identical(finite$selected_on_time_projects, list("P-A")),
          finite$baseline$finish_days[["P-B"]] == 7L)

p <- portfolio
p$projects[[2L]]$id <- p$projects[[1L]]$id
stopifnot(inherits(try(plan_customer_solution(p), silent = TRUE), "try-error"))

stock <- list(copper = "0.3")
orders <- lapply(c("Z", "C", "A", "B"), function(id) list(
  id = id, requirements = list(copper = "0.1"), margin = "-0.03", tier = 1L,
  mandatory = FALSE))
award <- allocation_optimize(stock, orders)
stopifnot(identical(award$value$selected, list("A", "B", "C")), award$value$margin == "-0.09")
orders[[1L]]$mandatory <- TRUE
stopifnot(identical(allocation_optimize(stock, orders)$value$selected, list("A", "B", "Z")))

atp <- promise_atp("0.3", "0.1", 1L, 3L,
                   list(list(day = 2L, qty = "0.2")), list(list(day = 3L, qty = "0.25")))
stopifnot(atp$value$max_additional_qty == "0.15")
jobs <- list(list(id = "x", start = 2L, duration = 1L, load = "2"),
             list(id = "y", start = 3L, duration = 2L, load = "2"))
cap <- schedule_capacity_check("2", jobs)
stopifnot(cap$status == "OK", cap$value$loads[[2L]]$load == "0",
          cap$value$code == "CAPACITY_FEASIBLE", !length(cap$value$violating_days))

graph <- list(list(parent = "kit", child = "frame", coefficient = "2", scrap = "0", scrap_mode = "loss"),
              list(parent = "frame", child = "bolt", coefficient = "3", scrap = "0", scrap_mode = "loss"),
              list(parent = "kit", child = "bolt", coefficient = "1", scrap = "0", scrap_mode = "loss"))
stopifnot(bom_explode("kit", "2", graph)$value$leaf_requirements$bolt == "14",
          bom_validate_dag(list(c("a", "b"), c("b", "a")))$value$code == "ERR_BOM_CYCLE")
jobs <- list(list(id = "a", duration = 1L, predecessors = list()),
             list(id = "b", duration = 0L, predecessors = list("a")),
             list(id = "z", duration = 1L, predecessors = list("a", "b")))
stopifnot(identical(project_critical_path(jobs)$value$critical_path, list("a", "b", "z")))
opt <- list(list(id = "air", saved_days = 4L, additional_cost = "4.5"))
comp <- economics_recovery_compare(4L, "1.25", opt)
stopifnot(comp$value$best == "air", comp$value$baseline_penalty == "5")
