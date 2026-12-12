library(scmopencore)
# Expiration and deliberate recovery affect stock only after approval.
x <- list(as_of=2,need_day=4,unit_costs=list(B=7),installed=list(list(
  id="fitted",material="A",qty=4,unit_sunk_cost=10,recover_qty=2,recovery_yield=.5,
  recovery_unit_cost=3,recovery_approved=TRUE)))
rule <- list(source="A",target="B",factor=2,qualified=TRUE,valid_from=0,valid_to=3)
run <- function() bom_change_impact(list(A=4),list(B=3),list(),list(rule),x)
r <- run()$value
stopifnot(identical(r$installed$fitted,list(retained="0",recovered="1",stranded="2",recovery_loss="1")),
          r$reused$B=="2",r$to_procure$B=="1",r$incremental_cost=="13",r$stranded_carrying_value=="30")
rule$valid_to <- 2
stopifnot(run()$value$to_procure$B=="3")
x$installed[[1]]$recovery_approved <- FALSE
stopifnot(run()$value$code=="ERR_CHANGE_RECOVERY")

# A late purchase misses the need date. A return releases paid cash only on its contractual day.
po <- list(id="late",material="A",qty=2,receipt_day=4,payment_day=5,unit_price=10,
           prepaid_per_unit=3,return_day=6,return_until=6,return_credit_per_unit=8)
x <- list(as_of=2,need_day=3,purchase_orders=list(po),unit_costs=list(A=11))
run <- function() bom_change_impact(list(A=1),list(A=1),list(),list(),x)$value
r <- run()
stopifnot(r$to_procure$A=="1",r$purchase_orders$late$returned=="2",r$incremental_cost=="0",
          identical(vapply(r$cash_outflows,"[[","","amount"),c("11","14","-16")))
x$purchase_orders[[1]]$return_until <- 5
stopifnot(run()$purchase_orders$late$committed_surplus=="2")
x$need_day <- 4
r <- bom_change_impact(list(A=2),list(B=3),list(),list(list(source="A",target="B",factor=2,qualified=TRUE)),x)$value
stopifnot(r$purchase_orders$late$used=="1.5",r$purchase_conversions[[1]]$target_qty=="3",length(r$to_procure)==0)

d <- list(list(id="root",material="finished",day=4,qty=1),list(id="component",parent_id="root",material="A",
          owner="east",location="site",day=2,qty=2),list(id="earlier",material="A",day=1,qty=1))
s <- list(list(id="lot",material="A",owner="east",location="site",day=0,qty=2))
fixed <- list(list(id="reserve",supply_id="lot",demand_id="component",qty=2))
run <- function() bom_pegging(d,s,fixed)
r <- run()$value
stopifnot(identical(r$demand_paths$component,list("root","component")),r$links[[1]]$kind=="fixed",r$unmet$earlier=="1")
fixed[[2]] <- list(id="extra",supply_id="lot",demand_id="earlier",qty=1)
r <- run()
stopifnot(r$status=="INFEASIBLE",identical(r$value$overdrawn_supply,list("lot")),is.null(r$value$links))
fixed <- fixed[1]
s[[1]]$owner <- "west"
stopifnot(run()$status=="INFEASIBLE")
s[[1]]$owner <- "east"
s[[1]]["qualified"] <- list(NULL)
stopifnot(run()$status=="CONDITIONAL")
d[[1]]$parent_id <- "component"
stopifnot(run()$value$code=="ERR_PEG_CAUSE_CYCLE")
