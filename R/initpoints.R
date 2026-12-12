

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
