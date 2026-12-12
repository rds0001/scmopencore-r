# Replay the three declared policies on all 500 observed assets over 60 months.
library(scmopencore)
file <- system.file("extdata","obsolescence_portfolio.json",package="scmopencore",mustWork=TRUE)
portfolio <- jsonlite::fromJSON(file,simplifyVector=FALSE)
portfolio$world <- reference_world("W08")
result <- plan_obsolescence(list(portfolio=portfolio))
stopifnot(result$status=="OK")
for (id in names(result$policies)) {
  plan <- result$policies[[id]]
  cat(id,plan$served,"/",plan$demand,"service units,",plan$provided_asset_months,"/",plan$required_asset_months,
      "supported asset-months,",plan$total_cost,"EUR\n")
}
