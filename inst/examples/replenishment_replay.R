library(scmopencore)

# Compare the two rules from the closing state at period 1. The supplier's
# initial plan of three units was revised to two after the first decision.
po <- list(id="po-17",received_qty=2,arrival_day=3L,
           plan=list(list(known_at=1L,due_day=2L,qty=3),list(known_at=2L,due_day=4L,qty=2)))
policy <- list(opening_stock=1,opening_orders=list(po),lead_time=2L,protection_periods=2L,
               lot_multiple=2,minimum_order=2,safety_stock=0,control_target=5,unit_cost=20,
               holding_cost="0.1",finance_rate="0.01",shortage_cost=3,order_cost=1,shortage_mode="lost_sales")
assessment <- demand_backtest(c(2,0,4,0,2,6),list(1L,2L,3L,4L),list(1L),
                             method="moving_average",window=2L,inventory_replay=policy)
stopifnot(assessment$status=="OK")
replay <- assessment$value$inventory_replay
for (rule in c("forecast","control")) {
    print(replay[[rule]][c("total_cost","fill_rate","ending_pipeline")])
}
print(replay$delta_cost)
