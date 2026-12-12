procurement_match_documents <- function(contract_unit_price, price_tolerance, qty_tolerance,
                                        received_qty, previously_invoiced_qty, invoice_qty,
                                        invoice_unit_price, absolute_qty_tolerance="0", credit_against=NULL, basis=NULL, absolute_price_tolerance="0", ordered_qty=NULL) {
    args <- as.list(environment())
    if(!is.null(basis)) return(.scm_calculate("procurement.match_documents", args,
        .pc_match(args[setdiff(names(args),"basis")],basis)))
    .scm_calculate("procurement.match_documents", args, {
        price <- .q_nonnegative(contract_unit_price)
        invoice <- .q_nonnegative(invoice_unit_price)
        qty <- .q_nonnegative(invoice_qty)
        received <- .q_nonnegative(received_qty)
        previous <- .q_nonnegative(previously_invoiced_qty)
        total <- .q_plus(previous,qty)
        relative <- .q_mul(received,.q_nonnegative(qty_tolerance))
        absolute <- .q_nonnegative(absolute_qty_tolerance)
        allowed_qty <- .q_plus(received,if (.q_cmp(absolute,relative)>0) absolute else relative)
        pr <- .q_mul(price,.q_nonnegative(price_tolerance)); pa <- .q_nonnegative(absolute_price_tolerance)
        allowed_price <- .q_plus(price,if(.q_cmp(pr,pa)>0) pr else pa)
        order <- if(!is.null(ordered_qty)) .q_nonnegative(ordered_qty)
        beyond_order <- !is.null(order) && .q_cmp(total,order)>0
        beyond_receipts <- .q_cmp(total,allowed_qty)>0
        if (!is.null(credit_against)) {
            c <- credit_against
            ref <- .p_id(c$invoice_id)
            .scm_require(c$kind %in% c("quantity","price") && qty[1]>0)
            remaining <- .q_nonnegative(c$remaining_qty)
            creditable <- .q_nonnegative(c$remaining_amount)
            original <- .q_nonnegative(c$original_unit_price)
            amount <- .q_mul(qty,invoice)
            if (.q_cmp(qty,previous)>0 || .q_cmp(qty,remaining)>0 ||
                .q_cmp(amount,creditable)>0 || .q_cmp(invoice,original)>0)
                list(status="REVIEW",code="CREDIT_EXCEEDS_REFERENCE",invoice_id=ref)
            else list(status="APPROVE",code="CREDIT_MATCHED",invoice_id=ref,
                      invoice_amount=.q_text(.q_plus(.q(0),amount,-1)),
                      cumulative_invoiced_qty=.q_text(if(c$kind=="quantity") .q_plus(previous,qty,-1) else previous),
                      remaining_creditable_amount=.q_text(.q_plus(creditable,amount,-1)))
        } else if (beyond_receipts || beyond_order) {
            binding_order <- beyond_order && (!beyond_receipts || .q_cmp(order,received)<=0)
            excess <- .q_plus(total,if(binding_order) order else received,-1)
            if (.q_cmp(excess, qty) > 0) excess <- qty
            claim <- .q_mul(excess, invoice)
            if (.q_cmp(invoice, allowed_price) > 0) {
                eligible <- .q_plus(qty, excess, -1)
                claim <- .q_plus(claim, .q_mul(eligible, .q_plus(invoice, price, -1)))
            }
            list(status = "REVIEW", code = if(binding_order) "ORDER_QTY_EXCEEDED" else "QTY_TOLERANCE_EXCEEDED",
                 claim_amount = .q_text(claim))
        } else if (.q_cmp(invoice, allowed_price) > 0) {
            list(status = "REVIEW", code = "PRICE_TOLERANCE_EXCEEDED",
                 claim_amount = .q_text(.q_mul(qty, .q_plus(invoice, price, -1))))
        } else {
            list(status = "APPROVE", code = "MATCHED", invoice_amount = .q_text(.q_mul(invoice, qty)),
                 cumulative_invoiced_qty = .q_text(total))
        }
    }, limits = "Single currency, common unit and one contract line.")
}

procurement_indexed_price <- function(base_price, fixed_weight, indices, freight, duty, contract=NULL) {
    if(!is.null(contract)) return(.scm_calculate("procurement.indexed_price",as.list(environment()),
        .pc_price(base_price,fixed_weight,indices,freight,duty,contract)))
    .scm_calculate("procurement.indexed_price", as.list(environment()), {
        total <- ratio <- .q_nonnegative(fixed_weight)
        for (index in indices) {
            w <- .q_nonnegative(index$weight)
            base <- .q_nonnegative(index$base)
            .scm_require(base[1] > 0)
            total <- .q_plus(total, w)
            ratio <- .q_plus(ratio, .q_mul(w, .q_div(.q_nonnegative(index$current), base)))
        }
        .scm_require(.q_cmp(total, .q(1)) == 0, "ERR_INDEX_WEIGHTS")
        price <- .q_mul(.q_nonnegative(base_price), ratio)
        charges <- list(freight=freight,duty=duty)
        detailed <- any(vapply(charges,is.list,logical(1)))
        unresolved <- character()
        for (k in names(charges)) {
            term <- charges[[k]]
            if (is.list(term)) {
                amount <- .q_nonnegative(term$amount)
                flag <- term$included_in_base
                .scm_require(is.null(flag) || identical(flag,TRUE) || identical(flag,FALSE))
                if (is.null(flag) && amount[1L]>0) unresolved <- c(unresolved,k)
                charges[[k]] <- if (isTRUE(flag)) .q(0) else amount
            } else charges[[k]] <- .q_nonnegative(term)
        }
        if (length(unresolved)) list(status="UNDETERMINED",code="ERR_PRICE_INCLUSION",unresolved=as.list(unresolved))
        else {
            result <- list(indexed_base=.q_text(price),landed_price=.q_text(Reduce(.q_plus,charges,init=price)))
            if (detailed) result$additional_charges <- lapply(charges,.q_text)
            result
        }
    })
}
