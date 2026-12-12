library(scmopencore)
base <- list(demand=c(0L,1L),capacity=c(1L,1L),unit_cost=c(1,5),holding_cost=0,setup_cost=0)
solve <- function(data,search) do.call(planning_capacitated_lot,c(data,list(search=search)))
empty <- solve(base,list(node_limit=0L))
partial <- solve(base,list(node_limit=4L))
proved <- solve(base,list(node_limit=30L))
stopifnot(empty$status=="NOT_SOLVED",is.null(empty$value$production),empty$value$search$objective_lower_bound=="1",
          partial$status=="FEASIBLE",partial$value$search$termination=="NODE_LIMIT",
          partial$value$total_cost=="5",partial$value$search$absolute_gap=="4",
          all(unlist(partial$value$production)==c(0,1)),
          proved$status=="OK",proved$value$search$optimal,proved$value$total_cost=="1")
world <- base
world$demand <- list(P=c(0,1))
world$scenarios <- list(list(id="H",weight="0.5"),list(id="L",weight="0.5",demand=list(P=c(0,0))))
world$information_sets <- list(H=c("ROOT","H"),L=c("ROOT","L"))
v <- solve(world,list(node_limit=100L))$value
stopifnot(v$expected_cost=="2.5",v$policy[["0"]]$ROOT$P==0,v$policy[["1"]]$H$P==1,
          v$policy[["1"]]$L$P==0)
empty <- solve(world,list(node_limit=0L))
stopifnot(empty$status=="NOT_SOLVED",empty$value$search$objective_lower_bound=="0.5",
          is.null(empty$value$policy))
for (mapped in c(FALSE,TRUE)) {
  n <- 28L
  data <- list(demand=c(rep(0,n-1L),1),capacity=rep(1,n),setup_cost=0,
               unit_cost=c(1,rep(2,n-1L)),holding_cost=1)
  if (mapped) data$demand <- list(P=data$demand)
  result <- solve(data,list(time_limit_seconds="0.02"))
  stopifnot(result$status %in% c("FEASIBLE","NOT_SOLVED"),result$value$search$termination=="TIME_LIMIT")
  if (result$status=="FEASIBLE") stopifnot(sum(unlist(result$value$production))==1,
       result$value$search$incumbent_cost==result$value$total_cost)
}
base$capacity <- c(0,0)
v <- solve(base,list(node_limit=50L))
stopifnot(v$status=="INFEASIBLE",v$value$search$termination=="EXHAUSTED",is.null(v$value$search$incumbent_cost))
value <- planning_capacitated_lot(demand=list(KIT=c(0L,1L),PART=c(0L,0L)),capacity=c(2L,1L),
  setup_cost=0,unit_cost=list(KIT=10,PART=3),holding_cost=list(KIT=0,PART=1),
  component_requirements=list(KIT=list(PART=2L)),setup_families=list(KIT="F",PART="F"),
  family_setup_cost=1,search=list(node_limit=300L))
stopifnot(value$status=="OK",value$value$total_cost=="20",all(unlist(value$value$production$PART)==c(2,0)),
          all(unlist(value$value$component_consumption$PART)==c(0,2)))
