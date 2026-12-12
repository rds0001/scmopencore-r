.bom_conversion <- function(material,source,target,policy) {
    if(is.null(source) && is.null(target)) return(.q(1))
    .p_check(.eudr_text(source) && .eudr_text(target),"ERR_BOM_UNIT")
    if(identical(source,target)) return(.q(1))
    r <- data_unit_convert(1,source,target,conversion_context=policy$unit_contexts[[material]],detail=TRUE)
    .p_check(r$status=="OK","ERR_BOM_UNIT")
    .m_div(.q(r$value$factor_numerator),.q(r$value$factor_denominator))
}

.bom_lots <- function(root,qty,demands,policy,branches,order,trace) {
    mode <- if(is.null(policy$mode)) "aggregate" else policy$mode
    .p_check(mode %in% c("operation","batch","aggregate"),"ERR_ROUNDING_POLICY")
    inc <- .p_map(policy$increments,function(x) {
        v <- .q_nonnegative(x)
        .p_check(v[1L]>0)
        v
    })
    .p_check(xor(is.null(demands),is.null(root) && is.null(qty)),"ERR_DEMAND_PROFILE")
    orders <- .p_named(if(is.null(demands)) list(list(id="ROOT",root=root,qty=qty)) else demands)
    requests <- leaves <- list()
    postings <- lineage <- list()
    for(id in .p_sort(names(orders))) {
        r <- orders[[id]]
        node <- .p_id(r$root)
        batch <- .p_id(if(is.null(r$batch)) id else r$batch)
        unit <- policy$material_units[[node]]
        source <- if(is.null(r$uom)) unit else r$uom
        amount <- .m_mul(.q_nonnegative(r$qty),.bom_conversion(node,source,unit,policy))
        requests[[node]] <- c(requests[[node]],list(list(batch=batch,path=c(id,node),raw=amount)))
    }
    for(node in unique(c(order,names(requests)))) {
        req <- requests[[node]]
        if(!length(req)) next
        labels <- switch(mode,operation=seq_along(req),batch=vapply(req,"[[","","batch"),aggregate=rep(1L,length(req)))
        for(label in unique(labels)) {
            records <- req[labels==label]
            total <- Reduce(.m_plus,lapply(records,"[[","raw"),init=.q(0))
            increment <- inc[[node]]
            rounded <- total
            if(!is.null(increment)) {
                ratio <- .m_div(total,increment)
                rounded <- .m_mul(.m_ceiling(ratio),increment)
                postings[[length(postings)+1L]] <- list(material=node,batch=if(mode=="batch") records[[1L]]$batch else NULL,
                     raw=.m_text(total),required=.m_text(rounded),rounding_excess=.m_text(.m_plus(rounded,total,-1)))
            }
            children <- branches[[node]]
            if(!length(children)) leaves[[node]] <- if(is.null(leaves[[node]])) rounded else .m_plus(leaves[[node]],rounded)
            if(mode!="operation" && !trace) records <- list(list(batch=records[[1L]]$batch,path=character(),raw=total))
            for(rec in records) {
                share <- if(.m_sign(total)==0) .q(0) else .m_mul(rounded,.m_div(rec$raw,total))
                if(trace && !length(children)) lineage[[length(lineage)+1L]] <- list(
                    demand_id=rec$path[1L],path=as.list(rec$path[-1L]),qty=.m_text(share))
                for(edge in children) {
                    child <- edge$to
                    requests[[child]] <- c(requests[[child]],list(list(batch=rec$batch,path=c(rec$path,child),
                                               raw=.m_mul(share,edge$factor))))
                }
            }
        }
    }
    if(length(postings)) {
        field <- function(k) vapply(postings,function(p) if(is.null(p[[k]])) "" else p[[k]],"")
        postings <- postings[do.call(base::order,c(lapply(c("material","batch","raw","required"),field),list(method="radix")))]
    }
    out <- list(leaf_requirements=lapply(leaves,.m_text),rounding=postings)
    if(length(policy$material_units)) out$leaf_units <- policy$material_units[intersect(names(leaves),names(policy$material_units))]
    if(trace) {
        if(length(lineage)) {
            depth <- max(vapply(lineage,function(r) length(r$path),0L))
            columns <- lapply(seq_len(depth),function(i) vapply(lineage,function(r) if(i<=length(r$path)) r$path[[i]] else "",""))
            ix <- do.call(base::order,c(list(vapply(lineage,"[[","","demand_id")),columns,
                                        list(vapply(lineage,"[[","","qty"),method="radix")))
            lineage <- lineage[ix]
        }
        out$lineage <- lineage
    }
    out
}
