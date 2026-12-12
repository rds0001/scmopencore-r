# Compare the same retrofit purchase commitments with and without the change.
bill <- function(parts) list(root="machine",qty=1,edges=lapply(names(parts),function(k)
  list(parent="machine",child=k,coefficient=parts[[k]],scrap=0,scrap_mode="loss")))
case <- list(old_bom=bill(list("board-old"=2,cable=1,plate=1,housing=1)),
  new_bom=bill(list("board-new"=1,cable=1,housing=1)),available=list(cable=1),reuse_rules=list(),
  unit_costs=list("board-new"=90),execution=list(as_of=1,need_day=6,noncash_write_down=20,
    installed=list(list(id="frame",material="housing",qty=1,unit_sunk_cost=40),
                   list(id="old",material="board-old",qty=1,unit_sunk_cost=80)),
    purchase_orders=list(list(id="standard",material="board-old",qty=1,unit_price=120,prepaid_per_unit=30,
      receipt_day=5,payment_day=5,cancel_until=2,cancel_fee_per_unit=10,cancel_refund_per_unit=20),
      list(id="custom",material="plate",qty=1,unit_price=12,receipt_day=5,payment_day=5)),
    approvals=list(release=TRUE),work=list(list(id="flash",kind="firmware",ready_day=3,duration=2,cost=8,
      predecessors=list(),requires="release"),list(id="verify",kind="test",duration=1,cost=4,predecessors="flash"))),
  jobs=list(list(id="base-accept",duration=2,predecessors=list())),changed_durations=list(),
  milestones=list(list(id="final",requires="base-accept",amount=40,payment_lag=2)),
  milestone_work=list(final="verify"),additional_work_cost=0,cost_day=1,change_price=40,currency="EUR",initial_cash=0)
result <- scmopencore::assess_engineering_change(case)
stopifnot(result$status=="OK")
print(result[c("installed","purchase_orders","incremental_cost","economic_cost_delta","cash_outflows","milestones","peak_funding")])
