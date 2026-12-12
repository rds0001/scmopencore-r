# Integer half-open shift breaks and independently priced horizon obligations.
.nc_breaks <- function(v) {
  windows <- lapply(v$breaks,function(r) c(.p_day(r$start),.p_day(r$finish)))
  if(!length(windows)) return(list())
  windows <- windows[order(vapply(windows,"[[",0,1L))]
  prev <- .p_day(v$shift_start);end <- .p_day(v$shift_end)
  for(w in windows) {
    .p_check(prev<=w[1] && w[1]<w[2] && w[2]<=end,"ERR_DRIVER_BREAK")
    prev <- w[2]
  }
  windows
}
.nc_start <- function(t,d,windows) {
  for(w in windows) if(d>0 && t<w[2] && t+d>w[1]) t <- w[2]
  t
}
.nc_end <- function(t,d,windows) .nc_start(t,d,windows)+d
.nc_terms <- function(s,h) {
  .p_check(.p_day(h)>0,"ERR_OPERATING_HORIZON")
  list(close=vapply(s,function(r).p_dec(.mb_value(r$closure_cost,0)),0),
       value=vapply(s,function(r).p_dec(.mb_value(r$terminal_value,0)),0),
       allowed=vapply(s,function(r).p_day(.mb_value(r$minimum_operating_periods,0))<=h,TRUE),
       audit=any(vapply(s,function(r)any(c("terminal_value","closure_cost","minimum_operating_periods") %in% names(r)),TRUE)))
}
.nc_typed_loads <- function(types,groups,mass,volume,positions,occupied,full) {
  specs <- .p_named(types);ids <- .p_sort(names(specs));.p_check(length(ids)>0,"ERR_CONTAINER_TYPE")
  specs <- specs[ids]
  n <- length(mass)
  lim <- vapply(specs,function(r) min(n,.p_day(.mb_value(r$available_count,n))),0)
  costs <- lapply(specs,function(r) c(.p_dec(r$weight_capacity),.p_dec(r$volume_capacity),.p_dec(r$fixed_cost),
                       .p_dec(.mb_value(r$per_weight_cost,0)),.p_dec(.mb_value(r$per_volume_cost,0))))
  options <- lapply(groups,function(g) {
    if(is.null(g)) return(numeric())
    w <- sum(mass[g$members]);v <- sum(volume[g$members])
    vapply(costs,function(z) if(w<=z[1] && v<=z[2]) .p_limit(z[3]+.p_ratio(w,z[4],1e6)+.p_ratio(v,z[5],1e6)) else Inf,0)
  })
  before <- function(a,b) {
    for(i in seq_len(min(length(a),length(b)))) {
      x <- a[[i]];y <- b[[i]]
      if(!identical(x$members,y$members)) return(.p_path_before(x$members,y$members))
      if(x$type!=y$type) return(x$type<y$type)
    }
    length(a)<length(b)
  }
  memo <- new.env(parent=emptyenv())
  best <- function(mask,remaining) {
    if(!mask) return(list(cost=0,loads=list()))
    key <- paste(c(mask,remaining),collapse=",")
    if(exists(key,memo,inherits=FALSE)) return(memo[[key]])
    top <- list(cost=Inf);sub <- mask;first <- bitwAnd(mask,-mask)
    while(sub>0L) {
      if(bitwAnd(sub,first)!=0L && length(options[[sub]])) {
        for(i in which(remaining>0 & is.finite(options[[sub]]))) {
          left <- remaining;left[i] <- left[i]-1
          tail <- best(bitwXor(mask,sub),left)
          if(!is.finite(tail$cost)) next
          g <- groups[[sub]];fee <- unname(options[[sub]][i])
          cost <- .p_limit(tail$cost+g$cost+fee)
          loads <- c(list(list(members=g$members,type=i,day=g$day,fee=fee)),tail$loads)
          if(cost<top$cost || (cost==top$cost && before(loads,top$loads))) top <- list(cost=cost,loads=loads)
        }
      }
      sub <- bitwAnd(mask,sub-1L)
    }
    memo[[key]] <- top;top
  }
  x <- best(full,lim)
  if(!is.finite(x$cost)) return(list(status="INFEASIBLE",code="ERR_LOAD_LIMITS"))
  loads <- lapply(x$loads,function(g) {
    r <- list(shipments=as.list(g$members),departure_day=g$day,container_type=ids[g$type],tariff=.p_txt(g$fee))
    if(!is.null(positions)) r$occupied_positions <- occupied(g$members)
    r
  })
  list(loads=loads,total_cost=.p_txt(x$cost),geometry=if(is.null(positions)) "NOT_CHECKED" else "STANDARD_PALLET_POSITIONS")
}

.nc_certificate <- function(value,close,terminal) list(closure_cost=.p_txt(close),terminal_value=.p_txt(terminal),
    objective_lower_bound=.p_txt(value),absolute_gap="0",optimal=TRUE)

