library(scmopencore)
examples <- jsonlite::read_json(system.file('extdata','purchasing_contracts.json',package='scmopencore'))
inputs <- examples[['procurement.indexed_price']]
price <- do.call(procurement_indexed_price,inputs)$value
stopifnot(price$landed_price=='139.5',price$indices$steel$current_record_id=='feb')
inputs$contract$known_at <- '2026-04-01'
price <- do.call(procurement_indexed_price,inputs)$value
stopifnot(price$unbounded_base=='125',price$landed_price=='139.5')
inputs <- examples[['procurement.match_documents']]
stopifnot(do.call(procurement_match_documents,inputs)$value$invoice_amount=='32')
inputs$basis$fx <- NULL
stopifnot(do.call(procurement_match_documents,inputs)$status=='UNDETERMINED')
corridor <- do.call(procurement_should_cost,examples[['procurement.should_cost']])$value$corridor
stopifnot(corridor$low=='22.5',corridor$high=='45')
inputs <- examples[['procurement.negotiate']]
stopifnot(do.call(procurement_negotiate,inputs)$value$reason=='aggregate_approval_limit')
inputs$authorization$quantity <- 1
stopifnot(do.call(procurement_negotiate,inputs)$value$action=='ACCEPT')
fields <- examples[['procurement.match_documents']]
fields$received_qty <- fields$invoice_qty <- 3
fields$basis$events <- list();fields$basis$contract$ordered_qty <- 2
fit <- do.call(procurement_match_documents,fields)
stopifnot(fit$status=='REVIEW',fit$value$claim_amount=='8')
fields$received_qty <- 0
post <- function(id,seq,kind,qty) list(id=id,line_id='L',date='2026-01-01',known_at='2026-01-01',sequence=seq,kind=kind,qty=qty)
for(s in c(0,2)) {
    fields$basis$events <- list(post('ret',1,'return',1),post('in',s,'receipt',4))
    stopifnot(do.call(procurement_match_documents,fields)$status == if(s==0) 'REVIEW' else 'ERROR')
}
raw <- list(id='P',good_qty=90,yield='0.9',unit_cost=2,scrap_mode='loss',scrap='0.1')
point <- function(raw) procurement_should_cost(list(raw),list(),1,0,0,0)
stopifnot(point(raw)$value$material=='200');raw$yield <- '0.8'
stopifnot(point(raw)$value$code=='ERR_SCRAP_YIELD_CONFLICT');raw$scrap_basis <- 'independent'
stopifnot(point(raw)$value$material=='250')
fields <- examples[['procurement.negotiate']]
fields$offer <- '10.1';fields$target <- 10;fields$walk_away <- '10.05';fields$concession_curve <- list('0.333333',1)
fields$authorization <- list(quantity=2,aggregate_limit=30)
fit <- do.call(procurement_negotiate,fields)$value
stopifnot(fit$proposal=='10.01666665',fit$aggregate_exposure=='20.0333333')
