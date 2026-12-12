

initpoints <- function(boundaries, n.points, integer, method = "halton") {

    if (method == "halton") {
        s <- as.matrix(randtoolbox::halton(n = n.points -
            2, dim = length(boundaries)), ncol = length(boundaries))
        pmin <- pmax <- c()
        for (i in seq_len(length(boundaries))) {
            dmin <- boundaries[[i]][1]
            dmax <- boundaries[[i]][2]
            s[, i] <- dmin + s[, i] * (dmax - dmin)
            pmin[i] <- dmin
            pmax[i] <- dmax
        }
        if(integer) s <- round(s)
        points <- rbind(s, as.numeric(pmin), as.numeric(pmax))
    }

    if (method == "sobol") {
        s <- as.matrix(randtoolbox::sobol(n = n.points,
            dim = length(boundaries), scrambling = 0),
            ncol = length(boundaries))

        for (i in seq_len(length(boundaries))) {
            dmin <- boundaries[[i]][1]
            dmax <- boundaries[[i]][2]
            s[, i] <- dmin + s[, i] * (dmax - dmin)
        }
        if(integer) points <- round(s) else points <- s
    }


    if (method == "random") {

        s <- matrix(stats::runif(n.points * length(boundaries)),
            ncol = length(boundaries))

        for (i in seq_len(length(boundaries))) {
            dmin <- boundaries[[i]][1]
            dmax <- boundaries[[i]][2]
            s[, i] <- dmin + s[, i] * (dmax - dmin)
        }
        if(integer) points <- round(s) else points <- s
    }


    colnames(points) <- names(boundaries)

    return(points)
}




# find.design(integer = TRUE): the lower bound of each design parameter is
# rounded up and the upper bound down (ceiling / floor), so that the initial
# designs (which include both bounds) and all later designs are whole numbers
# within the user's range (10.2 to 20.8 -> 11 to 20). Bounds that are whole
# numbers already are kept as they are (also their storage type). A range
# must hold at least two whole numbers (an error otherwise). Same rule and
# texts as mlpwr for Python.
integer_boundaries <- function(boundaries) {
    nms <- names(boundaries)
    for (i in seq_along(boundaries)) {
        b <- boundaries[[i]]
        if (!is.numeric(b) || length(b) != 2 || anyNA(b))
            next
        lo <- ceiling(b[1])
        hi <- floor(b[2])
        k <- if (!is.null(nms) && nzchar(nms[i])) nms[i] else i
        shown <- paste0("(", fmt_g(b[1]), ", ", fmt_g(b[2]), ")")
        if (hi - lo + 1 < 1)
            stop("The boundaries of ", k, " ", shown, " contain no whole ",
                "number. For a continuous design parameter use integer = FALSE.",
                call. = FALSE)
        if (hi - lo + 1 == 1)
            stop("The boundaries of ", k, " ", shown, " contain only one ",
                "whole number (", lo, "). To keep ", k, " fixed, set it inside ",
                "simfun (e.g. a default argument) and leave it out of ",
                "boundaries; for a continuous design parameter use ",
                "integer = FALSE.", call. = FALSE)
        if (all(b == round(b)))
            next
        nb <- c(lo, hi)
        names(nb) <- names(b)
        boundaries[[i]] <- nb
    }
    boundaries
}


# Check the start_range argument of find.design() against the boundaries
# (already a named list) and return it in the same form: a list with one
# c(lower, upper) per design parameter, named and ordered as the boundaries.
# With integer designs, find.design() first rounds the boundaries inwards
# (integer_boundaries()); start_range is then rounded inwards in the same way
# (lower bound up, upper bound down) and must lie within these rounded
# boundaries. As both ends are whole numbers, this is the same as lying
# within the boundaries as given. Without start_range nothing here runs, so
# results are those of integer_boundaries() alone.
check_start_range <- function(start_range, boundaries, integer) {
    k <- length(boundaries)
    dnames <- names(boundaries)
    if (!is.list(start_range)) {
        if (k > 1)
            stop("start_range must be a list with one c(lower, upper) per ",
                "design parameter, like boundaries.", call. = FALSE)
        start_range <- list(start_range)
        names(start_range) <- dnames
    }
    if (length(start_range) != k)
        stop("start_range must have one c(lower, upper) per design ",
            "parameter (", k, "), like boundaries.", call. = FALSE)
    sn <- names(start_range)
    if (!is.null(sn) && any(nzchar(sn))) {
        if (!setequal(sn, dnames))
            stop("The names of start_range (", paste(sn, collapse = ", "),
                ") must match those of boundaries (",
                paste(dnames, collapse = ", "), ").", call. = FALSE)
        start_range <- start_range[dnames]
    } else {
        names(start_range) <- dnames
    }
    for (nm in dnames) {
        s <- start_range[[nm]]
        b <- boundaries[[nm]]
        if (!is.numeric(s) || length(s) != 2 || any(!is.finite(s)))
            stop("start_range for ", nm, " must be two finite numbers ",
                "c(lower, upper).", call. = FALSE)
        if (integer)
            s <- c(ceiling(s[1] - 1e-8), floor(s[2] + 1e-8))
        if (!(s[1] < s[2]))
            stop("start_range for ", nm, " must have a lower bound below ",
                "its upper bound", if (integer) " (after rounding to whole numbers)",
                ".", call. = FALSE)
        if (s[1] < min(b) || s[2] > max(b))
            stop("start_range for ", nm, " (", s[1], " to ", s[2],
                ") must lie within the boundaries (", min(b), " to ",
                max(b), ").", call. = FALSE)
        start_range[[nm]] <- as.numeric(s)
    }
    start_range
}
