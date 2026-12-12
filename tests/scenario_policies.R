library(scmopencore)
plans <- list(A=list(x=0,y=8),B=list(x=4,y=4))
weights <- list(x="0.25",y="0.75")
groups <- list(x="same",y="same")
for(sense in c("min","max")) {
  result <- scenarios_evaluate(plans,weights,"A",groups,sense)
  value <- result$value
  stopifnot(result$status=="OK",value$information_gap=="1",value$executable$expected_regret=="1")
  if(sense=="min") stopifnot(value$executable$policy$same=="B",value$perfect_information$expected=="3")
  if(sense=="max") stopifnot(value$executable$policy$same=="A",value$perfect_information$expected=="7")
}
result <- scenarios_evaluate(plans,weights,"A",groups,feasibility=list(
  A=list(x=TRUE,y=FALSE),B=list(x=FALSE,y=TRUE)))
stopifnot(result$status=="INFEASIBLE",is.null(result$value$executable$policy),
          result$value$perfect_information$expected=="3")

tree <- list(root="order",opening_stock=list(M=0),nodes=list(
  list(id="order",children=list(normal="0.9",peak="0.1"),actions=list(
    list(id="buy",cost=6,produce=list(M=1)),list(id="wait",cost=0))),
  list(id="normal",actions=list(list(id="keep",cost=0))),
  list(id="peak",actions=list(list(id="issue",cost=0,consume=list(M=1)),list(id="emergency",cost=40)))))
for (weight in c(0,1)) {
    tree$risk <- list(alpha="0.9",tail_weight=weight)
    r <- scenarios_stochastic_plan(material_tree=tree)
    stopifnot(r$status=="OK")
    if (weight==0) stopifnot(r$value$nodes$order$action=="wait",r$value$expected_cost=="4",r$value$cvar=="40")
    if (weight==1) stopifnot(r$value$nodes$order$action=="buy",r$value$expected_cost=="6",r$value$cvar=="6")
}
