library(scmopencore)
case <- function() jsonlite::fromJSON(system.file('extdata','repair_revision_policy.json',package='scmopencore'),simplifyVector=FALSE)
p <- plan_repair_network(case()); life <- p$lifecycle
stopifnot(identical(vapply(p$jobs,`[[`,'','status'),c('ON_TIME','MISSED','ON_TIME','ON_TIME')),
          identical(vapply(p$jobs,`[[`,'','disposition'),c('HELD','NONE','HELD','RELEASED')),
          p$jobs[[1]]$return_day==2L,is.null(p$jobs[[3]]$return_day),p$jobs[[3]]$core_spare=='O',p$jobs[[3]]$issued_spare=='N',p$jobs[[4]]$core_spare=='N',
          identical(vapply(life$reviews,`[[`,0,'ordered'),c(2,0,0,0,0,0)),p$closing_stock[[1]]$quarantine==3,p$closing_stock[[2]]$serviceable==1,
          life$purchase_cost_eur=='17',life$holding_cost_eur=='1',life$missed_due_cost_eur=='3',life$total_cost_eur=='21')
x <- case();x$world$stock[[1L]]$serviceable <- 3L
x$lifecycle$withdrawals <- c(x$lifecycle$withdrawals,list(list(id='WD-N',spare='N',known_day=1L,valid_day=2L)))
p <- plan_repair_network(x);life <- p$lifecycle
stopifnot(length(life$orders)==1L,life$closing_on_order==0L,life$receipts[[1]]$disposition=='HELD',length(life$movements)==1L,life$movements[[1]]$quantity==1L,
          identical(vapply(p$jobs,`[[`,'','status'),c('ON_TIME','ON_TIME','UNQUALIFIED','UNQUALIFIED')),sum(vapply(p$closing_stock,`[[`,0,'quarantine'))==6L)
x <- case();x$world$stock[[1]]$serviceable <- 0L;x$shortage <- 'backorder';x$world$planned_services <- x$world$planned_services[1]
x$lifecycle$stock_targets[[1L]] <- utils::modifyList(x$lifecycle$stock_targets[[1]],list(spare='O',target=1L,lead_days=9L,lot_multiple=3L,minimum_order=4L))
p <- plan_repair_network(x);life <- p$lifecycle
stopifnot(life$reviews[[1]]$position == -1L,life$reviews[[2]]$position==5L,life$closing_on_order==6L,life$received_quantity==0L,p$summary$ending_backlog==1L)
x <- case();x$lifecycle$asset_revisions <- c(x$lifecycle$asset_revisions,list(list(id='late-old',asset='A',revision='R0',valid_day=0L,known_day=3L)))
p <- plan_repair_network(x);stopifnot(p$jobs[[4]]$revision=='R1',p$jobs[[4]]$issued_spare=='N')
