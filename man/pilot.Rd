\name{plan_customer_solution}
\alias{plan_customer_solution}
\title{Schedule complete customer projects and compare receipt recovery choices}
\description{Explode a common kit bill of materials, allocate whole projects
under a declared priority policy, reserve stage capacity, and compare the net
margin of each individually qualified supply option.}
\usage{plan_customer_solution(inputs)}
\arguments{
 \item{inputs}{A named list in the format returned by \code{customer_solution_example()}.
 For a local JSON file use \code{jsonlite::fromJSON(path, simplifyVector = FALSE)}.}
}
\details{Receipt lines can record a full delivery with actual_day and actual_known_day. Once the posting is visible at known_day, its physical arrival supersedes the planned date and cannot be delayed or expedited. Represent partial postings as separate receipt lines.

Projects determine kit demand. Assembly, test, and installation each occupy their
own resource over a half-open interval of working days. The stage capacity is
charged for every kit in a project. Waiting between stages is permitted.
Documentation must cover assembly, the licence must cover the interval from
assembly through installation, and site access must cover installation.
Each dispatch day selects a jointly schedulable set of whole projects.
The objective maximizes project counts in ascending priority tier order,
then total base margin, then prefers the lexicographically smallest sorted IDs.
Only a disruption known as of \code{known_day} (default 0) affects supply.
All options are evaluated against that same disrupted ledger. By default an
expedited quantity replaces part of the affected receipt. Setting the option's
\code{mode} to \code{"additional"} supplies extra material. Eligibility requires
explicit qualification and sufficient option capacity.
The portfolio profile covers up to 18 projects, a 366-day horizon, identical kit
configurations and one common three-stage route. The value INFEASIBLE refers to
the dispatch policy and supplied calendar. This policy maximizes allocation at
individual decisions and carries no portfolio-wide optimality guarantee.
}
\value{A named list with status, material requirements, stock at first assembly,
on-time projects, and their margin. Baseline, disrupted and alternative plans
provide per-project finish dates, stage starts, penalty, incremental cost and
net margin. A missing prerequisite yields UNDETERMINED. Financial outcomes for
incomplete schedules are NULL. An ineligible option is explicitly marked.
The least-cost feasible recovery is named in \code{best_recovery}. In a tie,
NONE has priority, followed by option ID. Quantities and money are returned
as decimal strings.}
\examples{
plan <- plan_customer_solution(customer_solution_example())
plan$best_recovery
plan$disrupted$finish_days
}
