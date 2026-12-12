library(scmopencore)
slot <- list(from="A",to="B",departure_day=1L,arrival_day=2L,capacity=3L)
for(at in 0:1){
  r <- network_transport_plan(c("A","B"),list(list(id="s",node="A",day=0L,qty=3L)),
    list(list(id="d",node="B",day=2L,qty=3L)),
    list(c(slot,list(id="rail",unit_cost=1,fixed_cost=3,minimum_qty=3L,booking_cutoff_day=0L)),
         c(slot,list(id="van",unit_cost=4))),2L,as_of_day=at)
  stopifnot(r$status=="OK",r$value$total_cost==c("6","12")[at+1])
}
types <- list(list(id="small",weight_capacity=2,volume_capacity=2,fixed_cost=4),
              list(id="large",weight_capacity=4,volume_capacity=4,fixed_cost=6,available_count=1))
for(t in c(0,2)){
  pieces <- list(list(id="A",weight=2,volume=1,ready_day=0,latest_day=2),
                 list(id="B",weight=2,volume=1,ready_day=t,latest_day=2))
  r <- network_load_consolidation(pieces,container_types=types,wait_cost_per_day=2)
  stopifnot(r$status=="OK",r$value$total_cost==if(t==0) "6" else "8")
}
tm <- list(D=list(D=0,X=2),X=list(D=2,X=0))
job <- list(id="S",location="X",earliest=0,latest=5,duration=1,load_change=0)
vehicle <- list(id="T",depot="D",capacity=1,initial_load=0,shift_start=0,shift_end=8,
                breaks=list(list(start=1,finish=3)))
for(method in c("exact","insertion")){
  r <- network_vehicle_routes(list(job),list(vehicle),tm,tm,method=method)
  stopifnot(r$status=="OK",r$value$route_trace$T$return_day==8,r$value$route_trace$T$visits[[1]]$arrival==5)
}
sites <- list(list(id="A",fixed_cost=4,capacity=2,closure_cost=5,terminal_value=7,minimum_operating_periods=2),
              list(id="B",fixed_cost=8,capacity=2))
lanes <- list(list(id="A",site="A",customer="C",capacity=2,unit_cost=1),
              list(id="B",site="B",customer="C",capacity=2,unit_cost=0))
for(h in 1:2){
  r <- network_facility_location(sites,list(C=2),lanes,horizon_periods=h)
  stopifnot(r$status=="OK",r$value$total_cost==c("8","4")[h],r$value$objective_lower_bound==r$value$total_cost,
            r$value$absolute_gap=="0")
}
