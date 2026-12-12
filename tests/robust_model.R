library(scmopencore)
guide <- readLines(system.file("guide","ROBUST_BUDGET.md",package="scmopencore"),warn=FALSE)
start <- match("```json",guide)
end <- min(which(seq_along(guide)>start & guide=="```"))
model <- jsonlite::fromJSON(paste(guide[seq.int(start+1L,end-1L)],collapse="\n"),simplifyVector=FALSE)
r <- scenarios_robust_budget(model=model)
stopifnot(r$status=="OK",abs(r$value$decision$local-6)<1e-8,r$value$decision$import==0,abs(r$value$price_of_robustness-6)<1e-8,
          r$value$nominal_decision$import==6,identical(r$value$active_rows,list("delivery")))
m <- model
m$variables[[1]]$upper <- 0
r <- scenarios_robust_budget(model=m)
stopifnot(r$status=="INFEASIBLE",abs(r$value$nominal_objective-12)<1e-8,is.null(r$value$price_of_robustness))
var <- function(id,lo,hi,kind="continuous") list(id=id,lower=lo,upper=hi,kind=kind)
row <- list(id="limit",sense="<=",rhs=0,nominal=list(buffer=-1),groups=list(
    list(id="east",variables=list("A"),gamma="0.5"),list(id="west",variables=list("B"),gamma="0.5")),
    deviations=list(A=list(down=0,up=2),B=list(down=0,up=2)))
m <- list(variables=list(var("A",1,1),var("B",1,1),var("buffer",0,10)),
          objective=list(sense="min",coefficients=list(buffer=1)),constraints=list(row))
r <- scenarios_robust_budget(model=m)
stopifnot(r$status=="OK",r$value$decision$buffer==2,identical(r$value$rows$limit$adversary,list(A=0.5,B=0.5)))
m$constraints[[1]]$groups[[2]]$variables <- list("A")
stopifnot(scenarios_robust_budget(model=m)$status=="ERROR")
m$constraints[[1]]$groups <- NULL
m$constraints[[1]]$gamma <- 0.5
r <- scenarios_robust_budget(model=m)
stopifnot(r$value$decision$buffer==1,identical(r$value$rows$limit$adversary,list(A=0.5,B=0)))
fixed <- scenarios_robust_budget(1,list(boiler=4,oven=2),"1.5",7)
stopifnot(fixed$status=="OK",fixed$value$worst_activity=="6",fixed$value$slack=="1")
m <- list(variables=list(var("X",-2,2,"integer"),var("Y",-1,3,"integer")),
          objective=list(sense="min",coefficients=list(X=-2,Y=3)),constraints=list(
          list(id="c1",sense="<=",rhs=-2,nominal=list(X=1,Y=-3),gamma=0,deviations=list()),
          list(id="c2",sense=">=",rhs=4,nominal=list(X=-3,Y=2),gamma=0,deviations=list())))
r <- scenarios_robust_budget(model=m)
stopifnot(r$status=="OK",r$value$decision$X == -2,r$value$decision$Y==0,r$value$objective_value==4)

m <- list(variables=list(var("x",-2,2,"integer"),var("y",-1,3)),objective=list(sense="max",coefficients=list()),constraints=list(
    list(id="a",sense="<=",rhs=5,nominal=list(x=1,y=-2),gamma=0,deviations=list()),
    list(id="b",sense=">=",rhs=6,nominal=list(x=-1,y=3),gamma=0,deviations=list())))
r <- scenarios_robust_budget(model=m)
stopifnot(r$status=="OK",r$value$decision$x == -2,abs(r$value$decision$y-4/3)<1e-8)
