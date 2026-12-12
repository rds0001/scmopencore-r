library(scmopencore)
world <- list(horizon=4L, depots=list(list(id="D")), spare_types=list(list(id="P")),
              installed_assets=lapply(0:2, function(i) list(id=paste0("A", i), site="D", revision="R")),
              qualification=list(list(revision="R", approved_spares=list("P"))),
              repair_centers=list(list(id="C", inspection_slots_per_day=c(0L, 1L, 1L, 1L), repair_days=1L)),
              stock=list(list(depot="D", spare="P", serviceable=2L, quarantine=1L)),
              planned_services=lapply(0:2, function(i)
                list(asset=paste0("A", i), day=0L, spare="P", repair_center="C")))
plan <- plan_repair_network(list(world=world, shortage="backorder", technician_slots=list(D=c(1L, 0L, 2L, 1L))))
stopifnot(identical(vapply(plan$jobs, "[[", 0L, "service_day"), c(0L, 2L, 2L)),
          identical(vapply(plan$jobs, "[[", 0L, "inspect_day"), c(1L, 2L, 3L)),
          identical(vapply(plan$jobs, "[[", 0L, "return_day"), c(2L, 3L, 4L)),
          identical(plan$summary$fill_rate, "0.333333"), plan$summary$ending_in_repair == 1L)
world$planned_services[[1L]]["return_quality"] <- list(NULL)
world$planned_services[[2L]]$return_quality <- "scrap"
world$installed_assets[[3L]]$revision <- "obsolete"
plan <- plan_repair_network(list(world=world))
stopifnot(identical(vapply(plan$jobs, "[[", "", "disposition"), c("HELD", "SCRAPPED", "NONE")),
          plan$jobs[[3L]]$status == "UNQUALIFIED", plan$closing_stock[[1L]]$quarantine == 2L,
          plan$summary$scrapped == 1L, plan$summary$fill_rate == "0.666667")
world$stock <- c(world$stock, world$stock)
stopifnot(inherits(try(plan_repair_network(list(world=world)), silent=TRUE), "try-error"))
world <- reference_world("W04")
for (policy in c("finite", "unlimited")) {
  plan <- plan_repair_network(list(world=world, policy=policy))
  stopifnot(length(plan$jobs) == 250L, length(plan$daily) == 365L, length(plan$center_days) == 730L,
            plan$summary$on_date_service == if (policy == "finite") 237L else 238L,
            plan$summary$overloaded_center_days == if (policy == "finite") 0L else 14L,
            plan$summary$assets == 1000L, plan$summary$closing_serviceable == 296L,
            plan$summary$quarantine_excluded == 120L)
}
