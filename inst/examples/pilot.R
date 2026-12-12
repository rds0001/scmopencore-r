library(scmopencore)
portfolio <- customer_solution_example()
plan <- plan_customer_solution(portfolio)
print(plan$disrupted$finish_days)
print(vapply(plan$alternatives, function(scenario) scenario$net_margin, ""))

# Qualifying the alternative component and its capacity is a separate decision.
portfolio$qualified_recovery_options[[2L]]$qualified <- FALSE
print(plan_customer_solution(portfolio)$best_recovery)
