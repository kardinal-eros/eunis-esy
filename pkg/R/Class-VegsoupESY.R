#	result of esy() for objects of class Vegsoup, types are partitions

setOldClass("esy")

setClass("VegsoupESY",
	representation(
	#	one row for each plot, same order as plots
	classification = "data.frame",
	#	plots by formulas
	formulas = "matrix",
	#	names of taxa, value of matchTaxa()
	taxa = "data.frame",
	#	species and sites data as used by formulas, needed by explain()
	obs = "data.frame",
	header = "data.frame",
	expert = "esy"),
	contains = "VegsoupPartition",
	validity = function (object) {
		#	slots are empty when the object is created from class VegsoupPartition
		if (nrow(object@classification) == 0) return(TRUE)
		p <- rownames(object)
		if (!identical(object@classification$plot, p) || !identical(object@header$plot, p) ||
			!identical(rownames(object@formulas), p)) {
			"classification must match rownames"
		} else {
			TRUE
		}
	}
)

#	order of types, plots without a single type are last
.typeLevels <- function (x) {
	x <- sort(unique(x))
	c(setdiff(x, c("+", "?")), intersect(c("+", "?"), x))
}

#	develop class VegsoupESY from class Vegsoup
#	r: list with the items of class esyClassification, plots as in x
.VegsoupESY <- function (x, r) {
	x <- new("VegsoupPartition", as(x, "Vegsoup"))
	type <- r$classification$type
	l <- .typeLevels(type)
	x@part <- setNames(as.numeric(match(type, l)), rownames(x))
	x@k <- length(l)
	x@labels <- l
	x@partitioning.method <- "external"
	rownames(r$classification) <- NULL
	rownames(r$header) <- NULL
	new("VegsoupESY", x, classification = r$classification, formulas = r$formulas,
		taxa = r$taxa, obs = r$obs, header = r$header, expert = r$expert)
}

#	list of class esyClassification, the same items for both classes
.asClassification <- function (x) {
	if (inherits(x, "esyClassification")) return(x)
	if (!inherits(x, "VegsoupESY")) stop("need a value of esy()", call. = FALSE)
	r <- list(classification = x@classification, formulas = x@formulas, taxa = x@taxa,
		obs = x@obs, header = x@header, expert = x@expert, missing = .missing(x@header, x@expert))
	class(r) <- "esyClassification"
	return(r)
}

#	The classification of a plot does not depend on other plots. It is that of the
#	complete plots, even if species are dropped.
setMethod("[",
	signature(x = "VegsoupESY",
	i = "ANY", j = "ANY", drop = "missing"),
	function (x, i, j, ..., drop = TRUE) {
		if (missing(i)) i <- rep(TRUE, nrow(x))
		if (missing(j)) j <- rep(TRUE, ncol(x))
		r <- as(x, "VegsoupPartition")[i, j]
		if (nrow(x@classification) == 0) return(r)
		m <- match(rownames(r), x@classification$plot)
		obs <- x@obs[x@obs$plot %in% rownames(r), , drop = FALSE]
		y <- new("VegsoupESY", r,
			classification = x@classification[m, , drop = FALSE],
			formulas = x@formulas[m, , drop = FALSE],
			taxa = x@taxa[x@taxa$taxon %in% obs$original, , drop = FALSE],
			obs = obs,
			header = x@header[m, , drop = FALSE],
			expert = x@expert)
		rownames(y@classification) <- rownames(y@header) <- NULL
		return(y)
	}
)

.renamePlots <- function (x, value) {
	old <- rownames(x)
	r <- as(x, "VegsoupPartition")
	rownames(r) <- value
	new <- rownames(r)
	x@classification$plot <- x@header$plot <- new
	rownames(x@formulas) <- new
	x@obs$plot <- new[match(x@obs$plot, old)]
	as(x, "VegsoupPartition") <- r
	return(x)
}

setReplaceMethod("rownames",
	signature(x = "VegsoupESY", value = "character"),
	.renamePlots
)
setReplaceMethod("rownames",
	signature(x = "VegsoupESY", value = "integer"),
	.renamePlots
)
setReplaceMethod("row.names",
	signature(x = "VegsoupESY", value = "character"),
	.renamePlots
)
setReplaceMethod("row.names",
	signature(x = "VegsoupESY", value = "integer"),
	.renamePlots
)

#	types have the same meaning in all objects classified with the same expert system
setMethod("bind",
	signature(... = "VegsoupESY"),
	function (..., deparse.level = 1) {
		x <- list(...)
		same <- vapply(x, function (y) base::identical(y@expert$expressions, x[[1]]@expert$expressions) &&
			base::identical(y@expert$types, x[[1]]@expert$types) &&
			base::identical(y@expert$groups, x[[1]]@expert$groups), TRUE)
		if (!all(same)) {
			message("different expert systems, return class VegsoupPartition")
			return(do.call("bind", lapply(x, as, "VegsoupPartition")))
		}
		r <- do.call("bind", lapply(x, as, "Vegsoup"))
		f <- function (n) do.call("rbind", lapply(x, slot, n))
		k <- f("classification")
		i <- match(rownames(r), k$plot)
		taxa <- f("taxa")
		header <- f("header")
		.VegsoupESY(r, list(classification = k[i, , drop = FALSE],
			formulas = f("formulas")[i, , drop = FALSE],
			taxa = taxa[!duplicated(taxa$taxon), , drop = FALSE],
			obs = f("obs"), header = header[i, , drop = FALSE], expert = x[[1]]@expert))
	}
)

setMethod("show",
	signature(object = "VegsoupESY"),
	function (object) {
		callNextMethod()
		cat("\n")
		print(.asClassification(object))
	}
)

classification <- function (x) .asClassification(x)$classification
