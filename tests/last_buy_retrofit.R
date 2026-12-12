library(scmopencore)
ledger <- list(known_day=2,legacy_revisions="A",assets=list(list(id="pump",generation="g1",revision="A")),
               events=list(list(id="work",asset_id="pump",generation="g1",status="completed",
                                day=1,known_day=2,from_revision="A",to_revision="B",cost="2.5",
                                evidence_id="service-report")))
paths <- list(list(id="steady",weight="1",returns=c(0,0,0),asset_demand=list(
  list(asset_id="pump",generation="g1",quantities=c(1,1,1)))))
replay <- function() service_last_time_buy(paths,0,c(0,1,3),3,10,0,0,retrofit=ledger)
v <- replay()$value
stopifnot(v$qty==1,v$expected_cost=="5.5",identical(unlist(v$demand_paths$steady$legacy_demand),c(1,0,0)),
          v$without_retrofit$expected_cost=="9")
ledger$known_day <- 1
stopifnot(replay()$value$expected_cost=="9")
ledger$known_day <- 2
ledger$events[[1]]$generation <- "previous"
stopifnot(replay()$value$code=="ERR_ASSET_GENERATION")
ledger$known_day <- 1
stopifnot(replay()$status=="OK")
