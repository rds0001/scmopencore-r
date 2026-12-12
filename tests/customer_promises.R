library(scmopencore)
basket <- promise_atp(list(A=5,B=2),list(A=1),0L,2L,list(),
                      list(list(id="reserved",pool="A",day=1L,qty=2,included_in_opening=TRUE)),
                      basket=list(A=2,B=2))
stopifnot(basket$status=="OK",basket$value$max_additional_qty=="1",
          identical(basket$value$limiting_pools,list("B")))
strict <- promise_atp(0,0,1L,1L,list(list(day=1L,qty=1)),list(list(day=1L,qty=1)),
                      event_order="commitments_first")
stopifnot(strict$value$code=="ERR_EXISTING_COMMITMENT_SHORTFALL")
evidence <- list(list(id="one",fact_id="L",status=TRUE,known_day=0L,valid_from=1L,valid_to=3L),
                 list(id="two",fact_id="L",status=TRUE,known_day=0L,valid_from=3L,valid_to=6L),
                 list(id="three",fact_id="L",status=FALSE,known_day=2L,valid_from=4L,valid_to=6L))
stopifnot(promise_prerequisites("L",evidence,1L,0L,execution_until=6L)$status=="PASS")
conflict <- promise_prerequisites("L",evidence,1L,2L,execution_until=6L,responsibilities=list(L="customer"))
stopifnot(conflict$status=="REVIEW",conflict$value$actions[[1L]]$responsible_party=="customer")
rows <- list(list(id="A",tier=0L,margin=2,mandatory=FALSE,requirements=list(x=1),due_day=1L,daily_penalty=1),
             list(id="B",tier=0L,margin=5,mandatory=FALSE,requirements=list(x=1),due_day=1L,daily_penalty=1))
events <- list(list(pool="x",day=2L,qty=1))
out <- allocation_repromise(list(x=1),rows,list(A=1L,B=1L),list("A"),horizon_day=2L,receipts=events)
stopifnot(out$status=="OK",identical(out$value$original,list(A=1L,B=1L)),length(out$value$changes)==1L,
          out$value$changes[[1L]]$action=="reschedule",out$value$changes[[1L]]$previous_day==1,
          out$value$changes[[1L]]$proposed_day==2)
locked <- allocation_repromise(list(x=1),rows,list(A=1L,B=1L),list(),horizon_day=2L,
                               receipts=events,freeze_through=1L)
stopifnot(locked$status=="INFEASIBLE")

cut <- promise_atp(1,3,1L,2L,list(list(day=1L,qty=6)),list(),detail=TRUE)$value
stopifnot(cut$max_additional_qty=="4",length(cut$protection_violations)==1L,
          cut$protection_violations[[1]]$day==0L,cut$protection_violations[[1]]$shortfall=="2")
