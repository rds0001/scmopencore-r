\name{scmopencore-package}
\alias{scmopencore-package}
\alias{scmopencore}
\docType{package}
\title{Offline Supply Chain Planning and Decision Analysis}
\description{
Forecast demand, plan inventory and production, compare supplier offers,
and evaluate customer commitments using native R calculations.
}
\details{
Start with \code{\link{evaluate_bid}} to compare the cost of expediting
materials with delay damages and peak funding. Use
\code{\link{example_input}} for individual methods or
\code{\link{workflow_example}} for complete decisions.
The installed method and workflow guides include reproducible examples.
Inspect status, units, dates and evidence before using a calculated value.
}
\examples{
bid <- evaluate_bid(bid_example())
bid$options[[bid$best_option]][c("install_finish", "peak_funding")]
lot <- do.call(inventory_eoq, example_input("inventory.eoq"))
lot$value$qty
system.file("guide", "WORKFLOW_GUIDE.md", package = "scmopencore")
}
\keyword{package}
