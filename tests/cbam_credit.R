library(scmopencore)
# The installed example supplies a fictional, certified point-source tax record.
example_path <- system.file("examples","cbam_credit.R",package="scmopencore",mustWork=TRUE)
sys.source(example_path,envir=environment())
a <- args
a$credits$claims[[1L]]$attributed_gross_per_unit <- NULL
a$credits$claims[[1L]]$attribution <- list(attributed_tco2e_per_unit=4,rebated_tco2e_per_unit=1,
        price_local_per_tco2e=1200,refund_local_per_tco2e=200,evidence=claim$payment_evidence)
out <- do.call(trade_cbam,a)
stopifnot(out$status=="OK",out$value$credit_trace$claims$tax$attribution$priced_tco2e_per_unit=="3",
          out$value$credit_certificates=="0.2")
b <- args
other <- claim
other$id <- "other"
other$scope <- "total"
other$mechanism_id <- "LOCAL-2"
other$assessment <- document("assessment",qualified=TRUE)
b$credits$claims[[2L]] <- other
b$credits$certificate$certified_eur_per_unit <- 10
stopifnot(do.call(trade_cbam,b)$value$credit_certificates=="0.4")
b$credits$claims[[2L]]$mechanism_id <- claim$mechanism_id
stopifnot(do.call(trade_cbam,b)$value$code=="OVERLAPPING_CREDIT_SCOPE")
c <- args
c$credits$origin_evidence$commodity_code <- "31021010"
stopifnot(do.call(trade_cbam,c)$value$code=="GOODS_ORIGIN_CONFLICT")
