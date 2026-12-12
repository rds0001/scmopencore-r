library(scmopencore)
edge <- function(a,b,y) list(revision="A",parent=a,child=b,units_per_parent=1,yield_ratio=y)
world <- list(
  horizon=3L, materials=lapply(c("kit","left","right","part"),function(id) list(id=id)),
  bom_edges=list(edge("kit","left","1"),edge("kit","right","1"),edge("left","part","0.8"),edge("right","part","0.8")),
  component_stock=list(part=5L),
  orders=list(list(id="batch",revision="A",material_id="kit",qty=2L,assembly="A1",inspection="I1",due=3L)),
  resources=list(list(id="A1",stage="assembly",kit_capacity_per_day=2L),
                 list(id="I1",stage="inspection",kit_capacity_per_day=2L)))
solve <- function(w) assess_order_insertion(list(manufacturing=w))
out <- solve(world)
stopifnot(out$per_kit$A$kit$part=="3",out$schedule$batch$requirements$part=="5",out$remaining_stock$part=="0")
world$rounding_scope <- "kit"
stopifnot(solve(world)$completed_orders==0)
world$component_stock$part <- 6L
stopifnot(solve(world)$withdrawals[[1L]]$qty=="6")
world$component_stock$part <- 25L
world$orders <- lapply(letters[1:3],function(id) { v <- world$orders[[1L]]; v$id <- id; v })
world$resources[[2L]]$kit_capacity_per_day <- c(2L,2L,2L)
world$resource_bookings <- list(list(id="fixed",resource="I1",day=1L,qty=2L))
out <- solve(world)
stopifnot(out$proof$method=="time_indexed_integer",out$proof$material_upper_bound==3,
          out$proof$optimality_bound==1,identical(out$selected_orders,list("a")),out$schedule$a$finish_day==3)
world$orders[[1L]]$release <- 2L
stopifnot(identical(solve(world)$selected_orders,list("b")))
world$resource_bookings[[1L]]$qty <- 3L
stopifnot(solve(world)$code=="ERR_RESOURCE_BOOKING")
world$resource_bookings <- NULL
world$bom_edges[[5L]] <- world$bom_edges[[1L]]
stopifnot(solve(world)$code=="ERR_DUPLICATE_ID")
world$bom_edges[[5L]] <- edge("part","kit","1")
stopifnot(solve(world)$code=="ERR_BOM_CYCLE")
