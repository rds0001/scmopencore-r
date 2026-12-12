library(scmopencore)
for (cut in list(c(0,0,15),c(2,2,48),c(2,3,50))) {
    world <- reference_world("W07",cut[1],cut[2],order_intake=TRUE)
    visible <- Filter(function(r) !is.null(r$arrival_day),world$orders)
    stopifnot(length(visible)==cut[3],
              all(vapply(visible,function(r) r$arrival_day<=cut[1] && r$arrival_known_day<=cut[2],TRUE)))
}
fifo <- allocate_scarce_components(list(scarce_portfolio=world))$baselines$fifo
expected <- c(1,2,3,4,5,6,9,10,13,14,17,21,25,26,28,29,31,32,42,48)
stopifnot(identical(unname(unlist(fifo$selected)),sprintf("ORDER-%04d",expected)),
          identical(fifo$net_contribution_eur,"-179"),
          all(vapply(reference_world("W07",2,3)$orders,function(r) is.null(r$arrival_day),TRUE)))
