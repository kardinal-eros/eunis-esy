\encoding{UTF-8}
\name{esy}
\alias{esy}
\alias{esy.default}
\alias{esy.Vegsoup}
\alias{types}
\alias{classification}
\alias{print.esyClassification}
\alias{as.data.frame.esyClassification}
\title{Classify Plots with an Expert System}
\description{
Assigns plots to the types of an expert system.
}
\usage{
esy(x, expert, ...)

\method{esy}{Vegsoup}(x, expert, header = esyHeader(x), synonyms = NULL, verbose = TRUE, ...)

\method{esy}{default}(x, expert, header = NULL, synonyms = NULL, verbose = TRUE, ...)

types(x)

classification(x)
}
\arguments{
  \item{x}{an object of class \code{Vegsoup}, or a data frame with columns \code{plot}, \code{taxon} and \code{cover} (percent). For \code{types} and \code{classification} a value of \code{esy}.}
  \item{expert}{a value of \code{\link{read.esy}}.}
  \item{header}{data frame with column \code{plot} and the data of sites, see \code{\link{esyHeader}}.}
  \item{synonyms}{see \code{\link{matchTaxa}}.}
  \item{verbose}{logical. Tell about unknown taxa and missing data of sites.}
  \item{...}{not used.}
}
\details{
Covers are translated to percentages with the \code{\link{coverscale}} of \code{x}. Covers of a taxon in several layers, or of several taxa with the same name in the expert system, are combined under the assumption that they overlap at random.

A plot can fulfil the formulas of several types. It is assigned to the one with the highest priority.

Results are the same as those of the code of Bruelheide et al. (2021), except for two kinds of formulas. The first ask if the cover of a group is greater than that of all other species (\code{<#SC Group GR #$$>}). These are never true in that code, because the cover is also compared to the group itself. The second use the cover of all species except those of a group (\code{<#T$ EXCEPT #TC Group GR 25>}), which that code takes for 0. They appear in EUNIS-ESy of 2025.
}
\value{
An object of class \code{\linkS4class{VegsoupESY}} if \code{x} is of class \code{Vegsoup}. It extends class \code{\link[vegsoup:VegsoupPartition-class]{VegsoupPartition}}, types are the partitions.

If \code{x} is a data frame, a list of class \code{esyClassification} with items \code{classification}, \code{formulas} (logical matrix), \code{taxa} (value of \code{\link{matchTaxa}}) and \code{missing} (number of plots without data of sites).

\code{classification} returns a data frame with columns \code{plot}, \code{type}, \code{label} and \code{all}, all types of the plot. \code{types} returns a named vector. Plots without type have \code{"?"}, plots with more than one type of the same priority have \code{"+"}.
}
\references{
Bruelheide, H., Tichý, L., Chytrý, M. & Jansen, F. (2021) \doi{10.1111/avsc.12562}
}
\seealso{\code{\link{explain}}, \code{\linkS4class{VegsoupESY}}}
\examples{
data(windsfeld)
x <- read.esy(system.file("extdata/example.txt", package = "vegsoupESY"))
h <- esyHeader(windsfeld, country = "Austria", dunes = "N_DUNES", coast = "N_COAST")
r <- esy(windsfeld, x, h)
r

#	use types as variable of sites
r$type <- types(r)


#	EUNIS
x <- read.esy()
r <- esy(windsfeld, x, h,
	synonyms = system.file("extdata/synonyms.csv", package = "vegsoupESY"))
r
explain(r, "lf01")

#	types are partitions
partitionNames(r)
f <- fidelity(r, verbose = FALSE)
head(getStat(f))
}
