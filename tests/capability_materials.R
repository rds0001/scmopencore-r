library(scmopencore)
result <- planning_mrp(c(5, 0, 4), c(0, 0, 0), 0, 1L, 0, 3,
                       working_days = c(2L, 5L, 9L))
stopifnot(identical(result$value$planned_receipts, list("6", "0", "3")),
          identical(result$value$planned_releases, list("0", "3", "0")),
          result$value$past_due[[1L]]$receipt_day == 2L)
w <- planning_wagner_whitin(c(2, 1, 2), 5, 1)
stopifnot(w$value$total_cost == "10", identical(w$value$orders, list("5", "0", "0")))
z <- planning_wagner_whitin(c(0, 0), 3, 1, 2)
stopifnot(z$value$total_cost == "4", identical(z$value$orders, list("0", "0")))
cplan <- planning_capacitated_lot(c(1L, 2L), c(2L, 1L), 4, 2, 1)
stopifnot(identical(unlist(cplan$value$production), c(2, 1)), cplan$value$total_cost == "15")
stopifnot(planning_capacitated_lot(c(2L, 2L), 1L, 4, 2, 1)$status == "INFEASIBLE")
lane <- list(id = "truck", source = "DC", destination = "store", lead_time = 1L, capacity = "2")
flow <- planning_drp(list(DC = c(0, 0, 0), store = c(0, 0, 4)),
                     list(DC = "3", store = "0"), list(lane))
stopifnot(length(flow$value$shipments) == 2L,
          identical(flow$value$unmet$store, list("0", "0", "1")),
          sum(as.numeric(unlist(flow$value$ending_inventory$DC))) == 1)
candidate <- list(id = "kit", components = list(body = 1), requires = list("licensed"),
                  valid_from = 0L, valid_to = 3L, additional_cost = 2)
stopifnot(identical(bom_select_configuration(list(candidate), list(), 2L)$value$undetermined, list("kit")),
          identical(bom_select_configuration(list(candidate), list(licensed = TRUE), 3L)$value$blocked, list("kit")))
change <- bom_change_impact(list(V1 = 2), list(V2 = 3), list(V1 = 2),
                            list(list(source = "V1", target = "V2", factor = 1, qualified = TRUE)))
stopifnot(change$value$to_procure$V2 == "1", change$value$reused$V2 == "2")
trace <- bom_pegging(list(list(id = "job", material = "M", day = 2L, qty = "3")),
                     list(list(id = "r1", material = "M", day = 1L, qty = "2"),
                          list(id = "r2", material = "M", day = 3L, qty = "4")))
stopifnot(trace$value$unmet$job == "1", trace$value$remaining$r1 == "0",
          trace$value$remaining$r2 == "4")
edge <- list(parent="kit",child="part",coefficient=2,scrap=0,scrap_mode="loss")
d <- list(kit=c(1,0,2), part=c(0,0,0))
r <- list(kit=c(0,0,0), part=c(0,0,0))
multi <- planning_mrp(d,r,list(kit=0,part=0),list(kit=1L,part=0L),edges=list(edge))
stopifnot(identical(multi$value$items$part$gross_requirements,list("2","4","0")),
          multi$value$past_due_component_requirements[[1L]]$qty=="2")
edge$known_from <- 4L
historical <- bom_explode("kit",3,list(edge),known_at=3L,trace=TRUE)
stopifnot(historical$value$leaf_requirements$kit=="3",historical$value$lineage[[1L]]$qty=="3")
cycle <- bom_validate_dag(list(c("a","b"),c("b","a")),detail=TRUE)
stopifnot(identical(cycle$value$cycle,list("a","b","a")))
requirements <- list(A=c(0L,2L),B=c(0L,2L))
plan <- planning_capacitated_lot(requirements,c(3L,3L),list(A=1,B=1),0,list(A=1,B=4),
                                 lot_multiple=list(A=2,B=2),setup_load=list(A=1,B=1))
stopifnot(plan$status=="OK",identical(plan$value$production$A,list(2,0)),
          plan$value$total_cost=="4",identical(plan$value$capacity_used,list(3,3)))
blocked <- planning_capacitated_lot(requirements,c(3L,3L),1,0,1,setup_load=list(A=1,B=1),
                                   available_qty=list(A=c(0L,2L),B=c(0L,2L)))
stopifnot(blocked$status=="INFEASIBLE")
worlds <- list(list(id="H",weight=.5,demand=list(A=c(0L,3L))),list(id="L",weight=.5,demand=list(A=c(0L,1L))))
info <- list(H=c("root","up"),L=c("root","down"))
hedge <- planning_capacitated_lot(list(A=c(0L,1L)),c(2,2),0,list(A=c(1,2)),0,scenarios=worlds,information_sets=info)
stopifnot(hedge$status=="OK",hedge$value$policy[["0"]]$root$A==1,
          hedge$value$scenarios$H$total_cost=="5",hedge$value$scenarios$L$total_cost=="1",
          hedge$value$expected_cost=="3")


family <- list(demand=list(a=c(1L,0L),b=c(0L,1L)),capacity=c(3L,3L),
               setup_cost=0,unit_cost=0,holding_cost=1,setup_families=list(a="f",b="f"),
               family_setup_cost=list(f=5),family_setup_load=list(f=1L))
shared <- do.call(planning_capacitated_lot,family)
stopifnot(shared$status=="OK",shared$value$total_cost=="6",
          shared$value$family_setup_cost=="5",
          identical(shared$value$family_setups$f,list(TRUE,FALSE)),
          all(unlist(shared$value$capacity_used)==c(3,0)))
family$capacity <- c(2L,2L)
stopifnot(do.call(planning_capacitated_lot,family)$value$total_cost=="10")


components <- list(demand=list(core=c(0L,0L),kit=c(0L,2L)),capacity=c(1L,2L),
                   setup_cost=0,unit_cost=1,holding_cost=1,component_requirements=list(kit=list(core=1L)),
                   material_receipts=list(core=c(0L,1L)))
built <- do.call(planning_capacitated_lot,components)
stopifnot(built$status=="OK",built$value$total_cost=="4",
          all(unlist(built$value$component_consumption$core)==c(0,2)))
components$component_requirements$core <- list(kit=1L)
stopifnot(do.call(planning_capacitated_lot,components)$value$code=="ERR_BOM_CYCLE")
