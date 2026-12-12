\name{reference_world}
\alias{reference_world}
\title{Reproduce the Observable State of an Industrial Reference World}
\description{Read a synthetic starting snapshot and apply the revisions effective and known by the supplied cutoffs.}
\usage{reference_world(world_id, as_of = 0, known_at = 0, order_intake = FALSE)}
\arguments{
\item{world_id}{W01 through W08.}
\item{as_of}{Effective integer working day, or month for W08.}
\item{order_intake}{Attach the separately observed synthetic W07 order-intake journal. An arrival appears only once both its arrival and publication dates are visible.}
\item{known_at}{Latest known integer time in the same unit. The W03 snapshot also carries known future revisions for use on their effective dates during prospective planning.}
}
\value{A nested list of the world's observable records and snapshot metadata.}
\examples{
world <- reference_world("W01", as_of=3, known_at=2)
length(world$orders)
}
