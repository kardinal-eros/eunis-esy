\encoding{UTF-8}
\name{vegsoupESY-package}
\alias{vegsoupESY-package}
\alias{vegsoupESY}
\docType{package}
\title{Expert System Classification of Vegsoup Objects}
\description{
Assigns plots of \code{\linkS4class{Vegsoup}} objects to the types of an expert system in the language of the programs JUICE and TURBOVEG 3, for example to the habitats of EUNIS with EUNIS-ESy.
}
\details{
Version 2025-10-03 of EUNIS-ESy (Chytrý and co-authors, CC BY 4.0, \url{https://zenodo.org/records/16895007}) is part of the package. Files of other versions and other expert systems can be read, too.

The usual steps are \code{\link{read.esy}} to read the expert system, \code{\link{matchTaxa}} to check the names of taxa, \code{\link{esyHeader}} to prepare data of sites, \code{\link{esy}} to classify and \code{\link{explain}} to see the reasons for an assignment.
}
\references{
Bruelheide, H., Tichý, L., Chytrý, M. & Jansen, F. (2021) Implementing the formal language of the vegetation classification expert systems (ESy) in the statistical computing environment R. \emph{Applied Vegetation Science}. \doi{10.1111/avsc.12562}

Chytrý, M. et al. (2020) EUNIS Habitat Classification: Expert system, characteristic species combinations and distribution maps of European habitats. \emph{Applied Vegetation Science}, 23: 648--675. \doi{10.1111/avsc.12519}
}
\keyword{package}
