library(scmopencore)
world <- reference_world("W08")
counts <- table(vapply(world$installed_assets, "[[", "", "revision"))
windows <- lapply(world$retrofit_windows,function(w) {
    list(id=w$id,start=w$start_month,finish=w$start_month+w$duration_months,slots=w$installation_slots)
})
eligible <- Filter(function(r) length(r$successor)==1L && nzchar(r$successor),world$product_revisions)
cohorts <- lapply(eligible,function(r) {
    routes <- lapply(windows,function(w) {
        list(id=w$id,window=w$id,qualified=TRUE,exchange_cost=r$replacement_cost_eur)
    })
    list(id=r$id,assets=as.integer(counts[[r$id]]),ready=0L,support_end=r$software_support_end+1L,
         retire=r$hardware_retire,cost_per_unsupported_period=25L,retain_cost=NULL,routes=routes)
})
# EUR 25 per unsupported asset-month is an illustrative valuation assumption.
result <- plan_obsolescence(list(fleet=list(cohorts=cohorts,windows=windows)))
stopifnot(result$status=="OK")
print(result$window_loads)
print(result$cost)
