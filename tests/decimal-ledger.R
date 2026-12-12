library(scmopencore)
third <- data_unit_convert("1","KG","L","3")
stopifnot(third$value$qty==paste0("0.",strrep("3",40)))
exact <- data_unit_convert("9007199254740991","G","G")
stopifnot(exact$value$qty=="9007199254740991")
opening <- list(A=list(on_hand="6",blocked="1",commitments=list(C="2")),B="0")
issue <- list(id="I",kind="issue",location="A",qty="2",commitment_id="C",day=0L,known_day=0L,sequence=0L)
undo <- list(id="U",kind="reverse",reverses="I",day=1L,known_day=3L,sequence=0L)
before <- data_replay_inventory(opening,list(issue,undo),1,2)
after <- data_replay_inventory(opening,list(issue,undo),1,3)
stopifnot(before$value$on_hand$A=="4",after$value$on_hand$A=="6",
          before$value$free$A=="3",after$value$free$A=="3")
again <- undo
again$id <- "V"
again$sequence <- 1L
stopifnot(data_replay_inventory(opening,list(issue,undo,again),1,3)$value$code=="ERR_REVERSAL_REFERENCE")
