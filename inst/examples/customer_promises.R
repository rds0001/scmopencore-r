library(scmopencore)

# Preserve one controller as safety stock. A complete delivery uses two sensors.
stock <- list(controller = 2, sensor = 3)
kit <- list(controller = 1, sensor = 2)
floor_stock <- list(controller = 1)
available <- promise_atp(stock, floor_stock, 0L, 3L, list(), list(), basket = kit)
stopifnot(available$status == "OK", available$value$max_additional_qty == "1")

# Both customer orders must ship. Only the second can use the day-two arrivals.
orders <- lapply(c("east", "west"), function(customer) {
  list(id = customer, tier = 1L, margin = 100, mandatory = TRUE, due_day = 1L,
       daily_penalty = 10, requirements = kit)
})
arrivals <- list(list(pool = "controller", day = 2L, qty = 1),
                 list(pool = "sensor", day = 2L, qty = 1))
awards <- allocation_optimize(stock, orders, horizon_day = 3L, receipts = arrivals,
                              protected = floor_stock)
stopifnot(awards$status == "OK", awards$value$deliveries$east$day == 0L,
          awards$value$deliveries$west$day == 2L, awards$value$penalty == "10")
print(awards$value$deliveries)

# Evaluate commissioning for a separate, standalone request from the same opening snapshot.
crew <- list(id = "regular", duration = 1L, loads = list(crew = 1))
commission <- list(id = "commission", ready_day = 0L, predecessors = list(), modes = list(crew))
permit <- list(status = TRUE, known_day = 0L, valid_from = 1L, valid_to = 3L)
route <- list(id = "standard", qualified = TRUE, cost = 8, operations = list(commission),
              gates = list(commission = permit), material_demand = list(commission = kit))
ready <- promise_ctp(list(), list(crew = c(1,1,1)), list(), stock, list(), list(),
                     alternatives = list(route), known_at = 0L)
stopifnot(ready$status == "OK", ready$value$finish_day == 2L)
print(ready$value$finish_day)
