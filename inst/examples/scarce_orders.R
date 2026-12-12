library(scmopencore)
result <- allocate_scarce_components(list(scarce_portfolio=reference_world("W07")))
stopifnot(result$status=="OK")
policies <- c(list(optimized=result$optimized),result$baselines)
for (name in names(policies)) {
    plan <- policies[[name]]
    if (plan$status=="OK") {
        cat(name,plan$complete_orders,"complete orders,",plan$net_contribution_eur,"EUR\n")
    } else {
        cat(name,plan$status,plan$code,"\n")
    }
}
