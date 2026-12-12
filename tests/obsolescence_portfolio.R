library(scmopencore)
path <- system.file("examples","obsolescence_policies.R",package="scmopencore",mustWork=TRUE)
sys.source(path,envir=environment())
stopifnot(is.null(result$cheapest_full_service),
          result$comparisons[[2L]]$same_event_service,result$comparisons[[2L]]$cost_difference=="-778.5")
s <- result$policies
stopifnot(s$last_buy$total_cost=="34515.8",s$retrofit$total_cost=="137530.8",s$repair$total_cost=="33737.3",
          s$last_buy$served==61L,s$retrofit$served==60L,s$repair$served==61L,
          s$retrofit$installations==250L,sum(vapply(s$retrofit$work,function(w) w$status=="window_interrupted",FALSE))==4L)
for (plan in s) {
  stopifnot(plan$required_asset_months==30000L,plan$provided_asset_months==sum(vapply(plan$months,"[[",0.0,"provided_assets")),
            plan$provided_asset_months==if(plan$installations>0) 13098L else 11225L)
  stopifnot(plan$demand==94L,length(plan$months)==60L,length(plan$events)==60L)
  for(z in plan$parts) stopifnot(z$opening+z$received+z$repair_returned==z$issued+z$closing)
}
portfolio$qualifications <- list()
stopifnot(length(plan_obsolescence(list(portfolio=portfolio))$policies$retrofit$work)==0L)

# One failure at the opening does not establish a five-month support entitlement.
p <- jsonlite::fromJSON(system.file("extdata","obsolescence_portfolio.json",package="scmopencore"),simplifyVector=FALSE)
w <- reference_world("W08")
a <- w$installed_assets[[1L]]
w$horizon <- 5L
w$installed_assets <- list(a)
ids <- vapply(w$product_revisions,"[[","","id")
old <- match(a$revision,ids)
new <- match(w$product_revisions[[old]]$successor,ids)
w$product_revisions[[old]]$software_support_end <- 0L
w$product_revisions[[old]]$hardware_retire <- 2L
w$product_revisions[[new]]$software_support_end <- 4L
w$product_revisions[[new]]$hardware_retire <- 5L
w$retrofit_windows <- list(list(id="window",start_month=0L,duration_months=1L,installation_slots=1L))
p$world <- w
p$support_updates <- p$window_interruptions <- list()
p$purchases <- list(last_buy=list(),retrofit=list(),repair=list())
p$failures <- list(list(asset=a$id,period=0L,known_from=0L,spare_failures=1L))
p$repair$capacity <- rep(1L,5L)
joint <- p
joint$purchases$combined <- list()
stopifnot(service_last_time_buy(portfolio=p)$value$cheapest_full_service=="retrofit",
          service_last_time_buy(portfolio=p,quantities=0)$status=="ERROR",
          "combined" %in% names(service_last_time_buy(portfolio=joint)$value$policies))
r <- plan_obsolescence(list(portfolio=p))
stopifnot(identical(r$full_service_policies,list("retrofit")),r$cheapest_full_service=="retrofit",
          r$comparisons[[1L]]$same_event_service,!r$comparisons[[1L]]$same_service)
p$service_obligations <- list(list(id="opening",asset=a$id,start_month=0L,end_month=1L))
stopifnot(length(plan_obsolescence(list(portfolio=p))$full_service_policies)==3L)
