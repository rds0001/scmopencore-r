library(scmopencore)
plan <- list(demand=list(kit=c(0,1),part=c(0,0)),scheduled_receipts=list(kit=c(0,0),part=c(0,0)),
    initial_stock=list(kit=0,part=0),lead_time=list(kit=0,part=0),
    edges=list(list(parent="kit",child="part",coefficient=1,scrap=0,scrap_mode="loss",valid_from=0, valid_to=1)))
stopifnot(do.call(planning_mrp,plan)$status=="OK")
gap <- do.call(planning_mrp,c(plan,list(require_bom_coverage="kit")))
stopifnot(gap$status=="UNDETERMINED",gap$value$release_day==1,
          gap$value$code=="ERR_BOM_REVISION_GAP")
frozen <- planning_mrp(c(0,3,0),c(0,0,0),0,0,freeze_through_day=1,
    firm_orders=list(list(id="fixed",qty=1,release_day=0,receipt_day=1)))
stopifnot(identical(unname(unlist(frozen$value$backlog)),c("0","2","0")),
          frozen$value$firm_orders[[1]]$id=="fixed")

lot <- planning_capacitated_lot(demand=list(p=c(4)),capacity=c(13),unit_load=2,setup_load=3,
    setup_cost=0,unit_cost=1,holding_cost=0,lot_multiple=2,bound_details=TRUE)
b <- lot$value$activation_bounds$p[[1L]]
stopifnot(lot$status=="OK",b$lot_limit==2,b$capacity_units==5,b$horizon_units==4,
          is.null(b$availability_units))

dist <- planning_drp(list(h=c(1,0),s=c(0,4)),list(h=5,s=0),
    list(list(id="hs",source="h",destination="s",lead_time=1,capacity=5)),
    stock_lots=list(list(id="blocked",node="h",qty=3,local_use=FALSE,transfer_lanes=list())))
stopifnot(identical(unname(unlist(dist$value$ending_inventory$h)),c("3","3")),
          identical(unname(unlist(dist$value$unmet$s)),c("0","3")))

lead <- list(mean_daily_demand=2,sd_daily_demand=1,z=1,iid_demand=TRUE,independent_lead=TRUE,
             mean_lead_days="1.5",sd_lead_days="0.5")
stopifnot(do.call(inventory_safety_stock,lead)$value$variance=="2.5")
lead$sd_lead_days <- 0
stopifnot(do.call(inventory_safety_stock,lead)$value$code=="ERR_FRACTIONAL_PERIOD")

layout <- multiechelon_risk_pooling(means=c(2),weights=c(1),covariance=matrix(1),service_factor=1,
    customer_delivery=list(promised_days=c(2),pooled_days=c(2),separate_days=c(3)))
stopifnot(identical(unname(unlist(layout$value$delivery$eligible_modes)),"pooled"))

# A fixed dispatch reserves its origin stock even with no local sales at A.
demand <- list(H=c(0,0),A=c(0,0),B=c(0,2))
opening <- list(H=2,A=0,B=0)
lanes <- lapply(c("A","B"),function(n)
  list(id=paste0("H",n),source="H",destination=n,capacity=2,lead_time=1))
booking <- list(list(id="promised",lane_id="HA",ship_day=0,qty=1))
firm <- planning_drp(demand,opening,lanes,fixed_shipments=booking)
stopifnot(firm$status=="OK",firm$value$ending_inventory$A[[2L]]=="1",
          firm$value$unmet$B[[2L]]=="1",firm$value$shipments[[1L]]$fixed_qty=="1",
          firm$value$network_ledger[[1L]]$ending_transit==2)
lanes[[1L]]$eligible <- FALSE
held <- planning_drp(demand,opening,lanes,fixed_shipments=booking)
stopifnot(held$status=="INFEASIBLE",identical(held$value$commitment_ids,list("promised")))
