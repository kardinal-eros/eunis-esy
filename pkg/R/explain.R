#	why is a plot (not) assigned to a type?
explain <- function (x, plot, type) {
	x <- .asClassification(x)
	plot <- as.character(plot)
	if (length(plot) != 1 || !plot %in% x$header$plot) stop("plot must be the name of a single plot")
	if (missing(type)) type <- x$classification$type[x$classification$plot == plot]
	if (length(type) != 1) stop("need a single type")
	if (type %in% c("?", "+")) stop("plot is not assigned to a single type, supply argument type")
	j <- which(x$expert$types$type == type)
	if (length(j) == 0) stop("there is no type ", type)
	
	obs <- x$obs[x$obs$plot == plot, ]
	v <- .classify(obs, x$header[x$header$plot == plot, , drop = FALSE], x$expert, plot, keep = TRUE)
	r <- lapply(j, function (k) {
		i <- x$expert$uses[[k]]
		data.frame(expression = x$expert$expressions[i],
			left = vapply(v$values[i], function (x) format(x$left, digits = 4), ""),
			right = vapply(v$values[i], function (x) format(x$right, digits = 4), ""),
			result = vapply(v$values[i], "[[", TRUE, "result"))
	})
	names(r) <- paste0(x$expert$types$formula[j], " is ", v$formulas[1, j])
	return(r)
}
