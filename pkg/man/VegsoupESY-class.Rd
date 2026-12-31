\encoding{UTF-8}
\name{VegsoupESY-class}
\docType{class}
\alias{VegsoupESY-class}
\alias{[,VegsoupESY,ANY,ANY,missing-method}
\alias{bind,VegsoupESY-method}
\alias{show,VegsoupESY-method}
\alias{rownames<-,VegsoupESY,character-method}
\alias{rownames<-,VegsoupESY,integer-method}
\alias{row.names<-,VegsoupESY,character-method}
\alias{row.names<-,VegsoupESY,integer-method}
\title{Class "VegsoupESY"}
\description{
Plots classified with an expert system. The class extends \code{\link[vegsoup:VegsoupPartition-class]{VegsoupPartition}}, each type is a partition with the code of the type as its name.
}
\section{Objects from the Class}{
Objects are returned by \code{\link{esy}}.
}
\section{Slots}{
  \describe{
    \item{\code{classification}:}{data frame with types of plots, see \code{\link{classification}}.}
    \item{\code{formulas}:}{logical matrix of plots and formulas.}
    \item{\code{taxa}:}{data frame with names of taxa, see \code{\link{matchTaxa}}.}
    \item{\code{obs}:}{data frame with the species data used by formulas.}
    \item{\code{header}:}{data frame with the data of sites, see \code{\link{esyHeader}}.}
    \item{\code{expert}:}{the expert system, see \code{\link{read.esy}}.}
  }
}
\section{Extends}{
Class \code{"VegsoupPartition"}, directly. Class \code{"Vegsoup"}, by class \code{"VegsoupPartition"}.
}
\details{
Plots that are not assigned (\code{"?"}), or assigned to several types (\code{"+"}), are partitions, too. They are the last ones. Drop them before types are compared, see examples.

Methods of class \code{VegsoupPartition} can be used, for example \code{\link[vegsoup]{fidelity}}. Its result has no slots of class \code{VegsoupESY}. Indexing keeps the types of the complete plots, also if species are dropped. \code{bind} keeps types if all objects were classified with the same expert system.

\code{\link[vegsoup]{VegsoupPartition}} does not accept objects of the class, use \code{as(x, "Vegsoup")} to classify the plots by other means. Methods that move plots to other partitions, such as \code{optsil}, don't change slot \code{classification}, hence \code{\link{types}} still returns the types of the expert system.
}
\examples{
data(windsfeld)
r <- esy(windsfeld, read.esy(), esyHeader(windsfeld, country = "Austria"), verbose = FALSE)
is(r, "Vegsoup")

#	only plots with a single type
x <- r[!types(r) \%in\% c("?", "+"), ]
partitions(x)
partitionNames(x)

#	numerical classification of the same plots
VegsoupPartition(as(x, "Vegsoup"), k = 3)
}
