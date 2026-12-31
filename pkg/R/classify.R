#	evaluate the formulas of an expert system

#	cover of the union of covers that overlap at random
.total <- function (x) (1 - prod(1 - x / 100)) * 100

#	plot: integer, numbers of plots, taxon: names, cover: percent
#	returns functions for sums by plot
.evaluator <- function (plot, taxon, cover, n, expert, header) {
	member <- lapply(expert$groups, function (g) which(taxon %in% g))
	log1 <- log1p(-pmin(cover, 100) / 100)
	root <- sqrt(cover)
	
	sums <- function (value, i) {
		r <- numeric(n)
		if (length(i) > 0) {
			s <- rowsum(value[i], plot[i], reorder = FALSE)
			r[as.integer(rownames(s))] <- s
		}
		return(r)
	}
	count <- function (i) tabulate(plot[i], n)
	total <- function (i) round((1 - exp(sums(log1, i))) * 100, 10)
	highest <- function (i) {
		r <- numeric(n)
		if (length(i) > 0) {
			i <- i[order(cover[i])]
			r[plot[i]] <- cover[i] # the last one stays
		}
		return(r)
	}
	
	#	records of groups or species
	select <- function (name) {
		unique(unlist(lapply(name, function (x) {
			if (x %in% names(member)) member[[x]] else which(taxon == x)
		})))
	}
	records <- function (x) {
		i <- select(x$name)
		if (!is.null(x$except)) i <- setdiff(i, select(x$except))
		return(i)
	}
	all <- seq_along(plot)
	without <- function (i) if (length(i) > 0) all[-i] else all
	
	value <- function (type, i) {
		switch(substr(type, 1, 3),
			"###" = , "##D" = , "##N" = count(i),
			"##C" = round(sums(cover, i), 5),
			"##Q" = round(sums(root, i), 5),
			"#TC" = , "spe" = total(i),
			"#SC" = highest(i),
			stop("can't evaluate ", type, call. = FALSE)) 
	}
	
	#	the same sum for all groups of the set except the own one
	cache <- new.env()
	others <- function (type, name) {
		set <- expert$set[match(name, names(expert$groups))]
		g <- setdiff(names(expert$groups)[expert$set %in% set], name)
		r <- numeric(n)
		for (k in g) {
			key <- paste(type, k)
			if (is.null(cache[[key]])) cache[[key]] <- value(type, member[[k]])
			r <- pmax(r, cache[[key]])
		}
		return(r)
	}
	
	#	returns left side, right side and result
	function (e) {
		if (e$type == "header") {
			h <- .column(header, e$field)
			if (is.null(h)) h <- rep(NA, n)
			if (e$numeric) {
				#	as in the original implementation
				a <- suppressWarnings(as.numeric(h))
				a[is.na(a)] <- 0
			}
			else {
				a <- as.character(h)
				a[is.na(a)] <- ""
			}
			b <- rep(e$value, n)
			op <- e$op
		}
		else {
			x <- e$left
			y <- e$right
			op <- e$op
			whole <- x$type %in% c("#T$", "#$$")
			i <- if (whole) select(x$except) else records(x)
			a <- if (x$type == "#T$") total(without(i))
				else if (x$type == "#$$") highest(without(i))
				else if (grepl("^#[0-9]", x$type)) count(i)
				else value(x$type, i)
			if (is.na(op)) {
				if (grepl("^#[0-9]", x$type)) {
					b <- rep(as.numeric(substring(x$type, 2)), n)
					op <- "GE"
				}
				#	half of the species of the group
				else if (x$type == "###") {
					b <- rep(length(unique(unlist(expert$groups[x$name]))) / 2, n)
					op <- "GE"
				}
				else {
					b <- others(x$type, x$name)
					op <- "GR"
				}
			}
			else {
				b <- switch(y$type,
					"number" = rep(y$value, n),
					"percent" = round(total(all) * y$value / 100, 10),
					#	all others
					"#T$" = total(without(union(i, select(y$except)))),
					"#$$" = highest(without(union(i, select(y$except)))),
					#	any other species of the group
					"#SC" = highest(setdiff(records(y), i)),
					value(y$type, records(y)))
			}
		}
		r <- switch(op, "GR" = a > b, "GE" = a >= b, "EQ" = a == b)
		return(list(left = a, right = b, result = r))
	}
}

#	obs: data frame with columns plot, taxon and cover, header: same order as plots
.classify <- function (obs, header, expert, plots, keep = FALSE) {
	p <- match(obs$plot, plots)
	n <- length(plots)
	
	#	Taxa occur several times in a plot, for example in different layers.
	key <- paste(p, obs$taxon, sep = "\r")
	if (anyDuplicated(key)) {
		cover <- tapply(obs$cover, factor(key, unique(key)), .total)
		i <- !duplicated(key)
		obs <- data.frame(plot = obs$plot[i], taxon = obs$taxon[i], cover = as.vector(cover))
		p <- p[i]
	}
	f <- .evaluator(p, obs$taxon, obs$cover, n, expert, header)
	v <- lapply(expert$parsed, f)
	E <- lapply(v, "[[", "result")
	L <- vapply(expert$calls, function (x) eval(x, list(E = E), baseenv()), logical(n))
	L <- matrix(L, nrow = n, dimnames = list(plots, NULL))
	#	nothing is equal to nothing, plots without species have no type
	L[!seq_len(n) %in% p, ] <- FALSE
	
	#	highest priority, several formulas of a type are not a tie
	t <- expert$types
	r <- vapply(seq_len(n), function (i) {
		j <- which(L[i, ])
		if (length(j) == 0) return("?")
		j <- unique(t$type[j[t$priority[j] == max(t$priority[j])]])
		if (length(j) == 1) j else "+"
	}, "")
	a <- vapply(seq_len(n), function (i) paste(unique(t$type[L[i, ]]), collapse = " "), "")
	res <- list(
		classification = data.frame(plot = plots, type = r, label = t$label[match(r, t$type)], all = a),
		formulas = L)
	if (keep) res$values <- v
	return(res)
}
