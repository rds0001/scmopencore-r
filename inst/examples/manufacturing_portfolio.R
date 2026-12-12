# Plan assembly and next-day inspection across the manufacturing reference world.
world <- scmopencore::reference_world("W02")
for (scope in c("order","kit")) {
    world$rounding_scope <- scope
    plan <- scmopencore::assess_order_insertion(list(manufacturing=world))
    stopifnot(plan$status=="OK")
    print(list(rounding=scope, on_time=plan$on_time_orders, proof=plan$proof))
    print(plan$schedule[plan$selected_orders[[1L]]])
}
