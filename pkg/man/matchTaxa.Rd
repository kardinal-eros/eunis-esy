\encoding{UTF-8}
\name{matchTaxa}
\alias{matchTaxa}
\title{Match Names of Taxa with an Expert System}
\description{
Finds the names of an expert system that correspond to the names of taxa.
}
\usage{
matchTaxa(x, expert, synonyms = NULL)
}
\arguments{
  \item{x}{an object of class \code{Vegsoup} or a vector of names. If it is a value of \code{\link{esy}} and \code{expert} is missing, the names matched by \code{esy} are returned.}
  \item{expert}{a value of \code{\link{read.esy}}.}
  \item{synonyms}{data frame, or path of a csv file, with columns \code{taxon} (name in \code{x}) and \code{esy} (name in the expert system). It takes precedence over all other matches.}
}
\details{
Names are used as they are, if possible. If not, \code{synonyms}, different spelling (\code{ssp.} and \code{subsp.}, missing \code{s. str.} or \code{s. lat.}), aggregates, and finally the species of a subspecies or variety are tried. Hybrids and plants determined to the genus are never assigned to a species.

A taxon that is not found is not necessarily a problem. Expert systems only list species they use, or that have synonyms. Unknown taxa count for the total cover of a plot.

The package has a list of common synonyms in the Eastern Alps, see examples. It is a starting point, please check it before use.
}
\value{
A data frame with columns \code{taxon}, \code{esy} (\code{NA} if there is none) and \code{match}, a factor with levels \code{exact}, \code{synonym}, \code{spelling}, \code{aggregate}, \code{species} and \code{none}.
}
\examples{
x <- read.esy(system.file("extdata/example.txt", package = "vegsoupESY"))
matchTaxa(c("Betula carpatica", "Picea abies ssp. abies", "Poa sp."), x)

head(read.csv(system.file("extdata/synonyms.csv", package = "vegsoupESY")))
}
