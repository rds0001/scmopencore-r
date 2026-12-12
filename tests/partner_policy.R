library(scmopencore)
world <- jsonlite::fromJSON(system.file("extdata","partner_policies.json",package="scmopencore",mustWork=TRUE),
                            simplifyVector=FALSE)
r <- plan_partner_rebalance(world)
stopifnot(r$status=="OK",r$local$total_cost=="16",r$coordinated$total_cost=="3",r$served_gain==1,
          r$capital_periods_change=="-10",r$excluded_units==7,r$coordinated$trace[[1]]$owned_transit==2)
