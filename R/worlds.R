reference_world <- function(world_id,as_of=0,known_at=0,order_intake=FALSE) {
    if (length(world_id)!=1L || !(world_id %in% sprintf("W%02d",seq_len(8))))
        stop("Expected a reference world ID from W01 to W08.")
    if (!is.logical(order_intake) || length(order_intake)!=1L || is.na(order_intake) ||
        (order_intake && world_id!="W07")) stop("order_intake is a logical option for the W07 world.")
    valid <- .ec_day(as_of)
    known <- .ec_day(known_at)
    path <- system.file("extdata",paste0(world_id,".json.gz"),package="scmopencore",mustWork=TRUE)
    con <- gzfile(path,"rt")
    on.exit(close(con))
    source <- jsonlite::fromJSON(paste(readLines(con,warn=FALSE),collapse="\n"),simplifyVector=FALSE)
    world <- source$base
    if(max(valid,known)>world$horizon) stop("Snapshot date exceeds the world horizon.")
    eligible <- Filter(function(e) e$valid_from<=valid && e$known_from<=known,source$events)
    if(length(eligible)) {
        ix <- order(vapply(eligible,"[[",0.0,"valid_from"),vapply(eligible,"[[",0.0,"known_from"),
                    vapply(eligible,"[[","","id"),method="radix")
        changes <- split(eligible[ix],vapply(eligible[ix],"[[","","entity"))
        matched <- integer()
        visit <- function(x) {
            if(!is.list(x)) return(x)
            id <- x[["id",exact=TRUE]]
            if(!is.null(id) && id %in% names(changes)) {
                for(e in changes[[id]]) {
                    if(e$field %in% names(x)) {
                        x[[e$field]] <- e$value
                        matched <<- c(matched,e$id)
                    }
                }
            }
            lapply(x,visit)
        }
        world <- visit(world)
        if(length(matched)!=length(eligible)||anyDuplicated(matched)) stop("Ambiguous world change target.")
    }
    if (world_id=="W03") {
        future <- Filter(function(e) e$known_from<=known && valid<e$valid_from,source$events)
        if (length(future)) {
            revisions <- lapply(future,function(e) list(id=e$id,section=e$entity,field=e$field,
                valid_from=e$valid_from,known_from=e$known_from,value=e$value))
            world$revisions <- c(world$revisions,revisions)
        }
    }
    if (order_intake) {
        log_path <- system.file("extdata","w07_order_intake.json",package="scmopencore",mustWork=TRUE)
        journal <- jsonlite::fromJSON(log_path,simplifyVector=FALSE)
        ids <- vapply(world$orders,"[[","","id")
        for (row in journal$records) {
            if (row$arrival_day<=valid && row$known_day<=known) {
                i <- match(row$order_id,ids)
                world$orders[[i]]$arrival_day <- row$arrival_day
                world$orders[[i]]$arrival_known_day <- row$known_day
            }
        }
        world$intake_scenario <- journal$scenario_id
    }
    world$valid_at <- valid
    world$known_at <- known
    world
}
