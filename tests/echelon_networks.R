library(scmopencore)
lanes <- list(list(id="ab",from="A",to="B",lead_time=1,capacity=c(2,0,0),eligible=TRUE,
                   dispatch_lot=2,received_lot=1,unit_cost=1),
              list(id="bc",from="B",to="C",lead_time=1,capacity=c(0,1,0),eligible=TRUE,unit_cost=1))
result <- multiechelon_rebalance(list(A=2,B=0,C=0),list(A=c(0,0,0),B=c(0,0,0),C=c(0,0,1)),
                                list(A=0,B=0,C=0),lanes,8,dated=list())
stopifnot(result$status=="OK",result$value$total_cost=="3",result$value$savings=="5")
r <- list(id="r",parents=list(),inbound_service=0,processing_time=1,service_times=2,
          external_service_max=1,demand_bound=c(0,1),mean_demand=1,holding_cost=1)
stopifnot(multiechelon_guaranteed_service(list(r))$status=="INFEASIBLE")
rows <- list(list(id="up",parent=NULL,inbound_service=0,processing_time=1,service_times=0,mean_demand=2,
                  demand_bound=c(0,5),holding_cost=2),
             list(id="down",parent="up",processing_time=1,service_times=0,mean_demand=1,
                  demand_bound=c(0,2),holding_cost=3))
detail <- multiechelon_guaranteed_service(rows,detail=TRUE)$value
stopifnot(detail$stages$up$holding_cost=="6",detail$stages$down$holding_cost=="3",detail$holding_cost=="9")
rows[[1]]$capacity_per_period <- 1
stopifnot(multiechelon_guaranteed_service(rows)$status=="INFEASIBLE")
rows[[1]]$capacity_per_period <- 3
stopifnot(multiechelon_guaranteed_service(rows)$status=="UNDETERMINED")
