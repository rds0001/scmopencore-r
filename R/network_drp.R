# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.drp_network <- function(demand,opening,lanes,receipts,lots,fixed_shipments=NULL) {
  nodes <- .p_sort(names(demand))
  .p_check(length(nodes)>0 && !anyDuplicated(nodes) && setequal(nodes,names(opening)) &&
             all(names(receipts) %in% nodes))
  h <- length(demand[[nodes[1]]]);.p_check(h>0)
  whole <- function(x) {
    q <- .p_dec(x)
    .p_check(q%%1e6==0,"ERR_DRP_WHOLE_UNITS")
    .p_day(q/1e6)
  }
  series <- function(x) .c_vec(x,h,scalar=!is.list(x) && length(x)==1,parse=whole)
  for(k in nodes) .p_id(k)
  d <- lapply(demand,series);available <- lapply(opening,whole)
  receipt <- stats::setNames(lapply(nodes,function(k) series(if(is.null(receipts[[k]])) 0 else receipts[[k]])),nodes)
  cap <- sum(unlist(available),unlist(receipt))
  links <- .p_named(lanes);tagged <- if(is.null(lots)) list() else .p_named(lots)
  parents <- stats::setNames(vector("list",length(nodes)),nodes)
  for(r in links) {
    a <- .p_id(r$source);b <- .p_id(r$destination)
    .p_check(a %in% nodes && b %in% nodes && a!=b)
    parents[[b]] <- unique(c(parents[[b]],a))
  }
  .p_topology(parents,"ERR_NETWORK_CYCLE")
  stock <- req <- incoming <- owner <- arcs <- actual <- draws_by_edge <- list()
  instant <- character()
  place <- function(key,n,qty=0,d=NULL,inc=NULL,gate=FALSE) {
    stock[[key]] <<- qty; req[[key]] <<- as.list(if(is.null(d)) rep(0,h) else d)
    incoming[[key]] <<- as.list(if(is.null(inc)) rep(0,h) else inc)
    owner[[key]] <<- n
    if(gate) instant <<- c(instant,key)
    key
  }
  connect <- function(a,b,lead=0,capacity=cap,eligible=TRUE,freight="0",fixed="0",send=1,receive=send) {
    id <- sprintf("e%08d",length(arcs))
    arcs[[length(arcs)+1L]] <<- list(id=id,from=a,to=b,lead_time=lead,capacity=capacity,eligible=eligible,
                                     unit_cost=freight,fixed_cost=fixed,dispatch_lot=send,received_lot=receive)
    id
  }
  stocknode <- consumer <- gate <- tag_nodes <- list()
  restricted <- vapply(tagged,function(r) .p_id(r$node),"")
  for(i in seq_along(nodes)) {
    n <- nodes[i];with_lot <- n %in% restricted
    stocknode[[n]] <- place(sprintf("n%08d",i-1L),n,available[[n]],if(!with_lot) d[[n]],receipt[[n]])
    if(with_lot) {
      consumer[[n]] <- place(sprintf("d%08d",i-1L),n,d=d[[n]],gate=TRUE)
      connect(stocknode[[n]],consumer[[n]])
    } else consumer[[n]] <- stocknode[[n]]
  }
  default <- function(v,x) if(is.null(v)) x else v
  txt <- function(q) format(q,scientific=FALSE,trim=TRUE)
  fixed <- if(is.null(fixed_shipments)) list() else .p_named(fixed_shipments)
  bookings <- lapply(links,function(r) numeric(h))
  manifest <- minimums <- list()
  for(key in .p_sort(names(fixed))) {
    row <- fixed[[key]]; lane <- .p_id(row$lane_id)
    depart <- .p_day(row$ship_day); qty <- whole(row$qty)
    .p_check(lane %in% names(links) && depart<h && qty>0,"ERR_DRP_FIXED_SHIPMENT")
    size <- whole(default(links[[lane]]$dispatch_lot,1))
    .p_check(size>0,"ERR_DRP_LOT_SIZE")
    if(qty%%size!=0) return(list(status="INFEASIBLE",code="ERR_DRP_FIXED_SHIPMENT",commitment_ids=list(key)))
    arrival <- as.double(depart)+.p_day(links[[lane]]$lead_time)
    manifest[[length(manifest)+1L]] <- list(id=key,lane_id=lane,ship_day=depart,arrival_day=arrival,qty=txt(qty))
    bookings[[lane]][depart+1L] <- bookings[[lane]][depart+1L]+qty
  }
  ids <- .p_sort(names(links))
  for(i in seq_along(ids)) {
    id <- ids[i];r <- links[[id]];a <- r$source;b <- r$destination
    if(a %in% restricted) {
      gate[[id]] <- place(sprintf("g%08d",i-1L),a,gate=TRUE)
      connect(stocknode[[a]],gate[[id]])
    } else gate[[id]] <- stocknode[[a]]
    send <- whole(default(r$dispatch_lot,1))
    edge <- connect(gate[[id]],stocknode[[b]],.p_day(r$lead_time),as.list(series(r$capacity)),if("eligible" %in% names(r)) r$eligible else TRUE,
                    default(r$unit_cost,"0"),default(r$fixed_cost,"0"),send,whole(default(r$received_lot,send)))
    actual[[edge]] <- id
    if(any(bookings[[id]]>0)) minimums[[edge]] <- bookings[[id]]
  }
  ids <- .p_sort(names(tagged))
  for(i in seq_along(ids)) {
    id <- ids[i];r <- tagged[[id]];n <- .p_id(r$node);q <- whole(r$qty)
    .p_check(n %in% nodes && (identical(r$local_use,TRUE) || identical(r$local_use,FALSE)) && "transfer_lanes" %in% names(r),"ERR_DRP_RIGHTS")
    allowed <- vapply(r$transfer_lanes,.p_id,"",USE.NAMES=FALSE)
    .p_check(!anyDuplicated(allowed) && all(allowed %in% names(links)) &&
               all(vapply(links[allowed],function(ln) ln$source==n,TRUE)),"ERR_DRP_RIGHTS")
    sn <- stocknode[[n]];stock[[sn]] <- stock[[sn]]-q;.p_check(stock[[sn]]>=0,"ERR_DRP_STOCK")
    tag_nodes[[id]] <- place(sprintf("z%08d",i-1L),n,q)
    if(r$local_use) {
      edge <- connect(tag_nodes[[id]],consumer[[n]])
      draws_by_edge[[edge]] <- list(lot=id,node=n,lane=NULL)
    }
    for(ln in .p_sort(allowed)) {
      edge <- connect(tag_nodes[[id]],gate[[ln]])
      draws_by_edge[[edge]] <- list(lot=id,node=n,lane=ln)
    }
  }
  shield <- lapply(stock,function(v) 0)
  plan <- .ech_dated(stock,req,shield,arcs,"0",list(receipts=incoming),service_first=TRUE,
                     pass_through=instant,dispatch_minimums=minimums)
  if(!is.null(plan$status)) {
    if(length(fixed) && plan$status=="INFEASIBLE")
      return(list(status="INFEASIBLE",code="ERR_DRP_FIXED_SHIPMENT",commitment_ids=as.list(.p_sort(names(fixed)))))
    return(plan)
  }
  moves <- draws <- list();sent <- arrived <- lost <- numeric(h)
  fulfilled <- lapply(bookings,function(q) numeric(h))
  for(tr in plan$transfers) {
    key <- tr$lane;t <- tr$ship_day+1L;end <- tr$arrival_day+1L
    if(!is.null(actual[[key]])) {
      moves[[length(moves)+1L]] <- list(lane_id=actual[[key]],ship_day=t-1L,arrival_day=end-1L,planned_qty=txt(tr$sent),
                                        qty=txt(tr$sent),received_qty=txt(tr$received),lost_qty=txt(tr$lost))
      if(length(fixed)) {
        lane <- actual[[key]]
        committed <- bookings[[lane]][t]
        fulfilled[[lane]][t] <- tr$sent
        moves[[length(moves)]]$fixed_qty <- txt(committed)
        moves[[length(moves)]]$additional_qty <- txt(tr$sent-committed)
      }
      sent[t] <- sent[t]+tr$sent
      if(end<=h) {
        arrived[end] <- arrived[end]+tr$received
        lost[end] <- lost[end]+tr$lost
      }
    } else if(!is.null(draws_by_edge[[key]])) {
      tag <- draws_by_edge[[key]]
      draws[[length(draws)+1L]] <- list(lot_id=tag$lot,node=tag$node,day=t-1L,lane_id=tag$lane,qty=txt(tr$sent))
    }
  }
  ends <- short <- list()
  for(n in nodes) {
    ends[[n]] <- numeric(h);short[[n]] <- unlist(plan$unmet[[consumer[[n]]]],use.names=FALSE)
    parts <- names(owner)[vapply(owner,identical,TRUE,n)]
    for(key in parts) ends[[n]] <- ends[[n]]+vapply(plan$ledger[[key]],"[[",0,"ending")
  }
  physical <- sum(unlist(available));transit <- 0;net <- vector("list",h);complete <- 0
  for(t in seq_len(h)) {
    rec <- sum(vapply(receipt,"[[",0,t));served <- sum(vapply(d,"[[",0,t))-sum(vapply(short,"[[",0,t))
    close <- sum(vapply(ends,"[[",0,t));travelling <- transit+sent[t]-arrived[t]-lost[t]
    .p_check(travelling>=0 && physical+transit+rec==close+travelling+served+lost[t],"ERR_SOLUTION_CHECK")
    net[[t]] <- list(day=t-1L,opening_on_hand=physical,opening_transit=transit,receipts=rec,dispatched=sent[t],arrivals=arrived[t],
                     served=served,transit_loss=lost[t],ending_on_hand=close,ending_transit=travelling)
    physical <- close;transit <- travelling;complete <- complete+served
  }
  if(length(moves)) moves <- moves[order(vapply(moves,"[[",0,"ship_day"),vapply(moves,"[[","","lane_id"),method="radix")]
  arr <- function(v) as.list(vapply(v,txt,"",USE.NAMES=FALSE))
  ans <- list(shipments=moves,ending_inventory=lapply(ends,arr),unmet=lapply(short,arr),
              network_ledger=net,fulfilled_units=complete,freight_cost=plan$transfer_cost,optimal=TRUE)
  if(length(fixed)) {
    for(lane in names(bookings))
      .p_check(all(fulfilled[[lane]]>=bookings[[lane]]),"ERR_SOLUTION_CHECK")
    ans$fixed_shipments <- manifest
  }
  if(!is.null(lots)) {
    if(length(draws)) draws <- draws[order(vapply(draws,"[[",0,"day"),vapply(draws,"[[","","node"),
                                           vapply(draws,function(r) default(r$lane_id,""),""),vapply(draws,"[[","","lot_id"),method="radix")]
    ans$stock_draws <- draws
    ans$remaining_stock_lots <- stats::setNames(lapply(names(tag_nodes),function(id) txt(plan$ending_stock[[tag_nodes[[id]]]])),names(tag_nodes))
    if(!length(tag_nodes)) ans$remaining_stock_lots <- stats::setNames(list(),character())
  }
  ans
}
