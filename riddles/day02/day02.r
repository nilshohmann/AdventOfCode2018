validateFirst <- function() {
    return(expect(calculateFirst("input_test_1.txt"), 12))
}

solveFirst <- function() {
    return(calculateFirst("input.txt"))
}

validateSecond <- function() {
    return(expect(calculateSecond("input_test_2.txt"), "fgij"))
}

solveSecond <- function() {
    return(calculateSecond("input.txt"))
}

calculateFirst <- function(filename) {
    boxes <- splitStr(readInputFile(filename), "\n")

    c2 <- 0
    c3 <- 0
    for (b in boxes) {
        h <- list()

        for (c in splitStr(b, "")) {
            h[[c]] <- if (is.null(h[[c]])) 1 else h[[c]] + 1
        }

        h <- unlist(h)

        if (2 %in% h) {
            c2 <- c2 + 1
        }

        if (3 %in% h) {
            c3 <- c3 + 1
        }
    }

    return(c2 * c3)
}

calculateSecond <- function(filename) {
    boxes <- splitStr(readInputFile(filename), "\n")

    b <- strsplit(boxes, "")
    findSimilar <- function(a, b) {
        r <- c()
        for (i in seq_along(a)) {
            if (a[i] == b[i]) {
                r <- c(r, a[i])
            }
        }
        return(r)
    }

    for (i in 1:(length(boxes)-1)) {
        for (j in (i+1):length(boxes)) {
            s <- findSimilar(b[[i]], b[[j]])
            if (length(s) == length(b[[i]])-1) {
                return(paste(s, collapse=""))
            }
        }
    }

    return("-")
}