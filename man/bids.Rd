\name{evaluate_bid}
\alias{evaluate_bid}
\alias{bid_example}
\title{Compare Executable Project Bids}
\description{Schedule indivisible factory and site activities around fixed bookings. Compare each offer against a common baseline, including contract damages, a minimum price for the target margin and the peak funding requirement.}
\usage{
evaluate_bid(inputs)
bid_example()
}
\arguments{\item{inputs}{A named list, as returned by \code{bid_example()}.}}
\details{Supply nonnegative working-day indices. Factory acceptance uses resource FAT and installation uses INSTALL. Half-open intervals permit a new job at a booked job's finish. An installation must fit inside one site window. Evidence flags are TRUE, FALSE or NULL. Each alternative has its own material day and additional cost. Costs occur on receipt, factory acceptance and installation. Customer payments have a milestone, a price share and a lag. All dated flows use one currency. The price floor rounds up to cents.}
\value{A bid comparison with status, best option and per-option dates, contribution, damages, floor price, funding trace and break-even acceleration cost. The example function returns only synthetic inputs.}
\examples{
bid <- evaluate_bid(bid_example())
bid$options[[bid$best_option]]$min_offer_price
}
