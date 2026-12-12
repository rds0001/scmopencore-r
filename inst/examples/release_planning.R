library(scmopencore)
# The frozen assembly run retains issue A. The additional run uses issue B.
edge <- function(rev, qty, ...) list(parent="assembly", child="board", revision=rev,
    coefficient=qty, scrap=0, scrap_mode="loss", ...)
boards <- planning_mrp(
    demand=list(assembly=c(0,0,0,2),board=rep(0,4)),
    scheduled_receipts=list(assembly=rep(0,4),board=rep(0,4)),
    initial_stock=list(assembly=0,board=5),lead_time=list(assembly=1,board=0),
    edges=list(edge("A",2,valid_from=0, valid_to=2),edge("B",3,valid_from=2)),
    firm_orders=list(list(id="run-1",material="assembly",qty=1,
                          release_day=2,receipt_day=3,bom_revision="A")),
    known_at=0,freeze_through_day=1,require_bom_coverage="assembly")
print(boards$value$component_issues)

protection <- inventory_safety_stock(
    mean_daily_demand=8,sd_daily_demand=2,z=2,iid_demand=TRUE,independent_lead=TRUE,
    time_profile="continuous_increments",
    calendar_hours=list(period_hours=8,mean_lead_hours=12,sd_lead_hours=0,review_hours=6))
print(protection$value)

layouts <- multiechelon_risk_pooling(
    means=c(5,5),covariance=diag(c(4,4)),weights=c(1,1),service_factor=1,
    customer_delivery=list(promised_days=c(2,2),separate_days=c(1,2),pooled_days=c(3,2)))
print(layouts$value$delivery)
