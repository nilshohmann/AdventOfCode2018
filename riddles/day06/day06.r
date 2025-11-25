validateFirst <- function() {
    return(expect(calculateFirst("input_test.txt"), 17))
}

solveFirst <- function() {
    return(calculateFirst("input.txt"))
}

validateSecond <- function() {
    return(expect(calculateSecond("input_test.txt", 32), 16))
}

solveSecond <- function() {
    return(calculateSecond("input.txt", 10000))
}

calculateFirst <- function(filename) {
    coordinates <- list.map(list.map(splitStr(readInputFile(filename), "\n"), splitStr(., ", ")), as.integer(.))
    names(coordinates) <- c(LETTERS, tolower(LETTERS))[1:length(coordinates)]

    rx <- range(list.map(coordinates, .[1]))
    width <- rx[2]-rx[1]+1
    ry <- range(list.map(coordinates, .[2]))
    height <- ry[2]-ry[1]+1
    offset <- c(rx[1]-1, ry[1]-1)

    for (c in names(coordinates)) {
        coordinates[[c]] <- coordinates[[c]] - offset
    }

    cField <- matrix(rep("", width*height), nrow=width)
    nField <- matrix(rep(999, width*height), nrow=width)

    remaining <- width * height
    for (c in names(coordinates)) {
        p <- coordinates[[c]]

        cField[p[1],p[2]] <- c
        nField[p[1],p[2]] <- 0
        remaining <- remaining - 1
    }

    get <- function(m, x, y) {
        if (x < 1 || y < 1 || x > NROW(m) || y > NCOL(m)) {
            return(NULL)
        }
        return(m[x, y])
    }

    counts <- as.list(rep(1, length(coordinates)))
    names(counts) <- names(coordinates)

    i <- 1
    while (remaining > 0) {

        for (c in names(coordinates)) {
            for (p in frame(coordinates[[c]], i)) {
                n <- get(nField, p[1], p[2])

                if (!is.null(n)) {
                    if (n == 999) {
                        nField[p[1], p[2]] <- i
                        cField[p[1], p[2]] <- c
                        remaining <- remaining - 1
                        counts[[c]] <- counts[[c]] + 1
                    } else if (n == i) {
                        b <- cField[p[1], p[2]]
                        if (b != "-") {
                            counts[[b]] <- counts[[b]] - 1
                        }
                        cField[p[1], p[2]] <- "-"
                    }
                }
            }
        }

        i <- i + 1
    }

    for (c in unique(c(
        cField[1,],
        cField[width,],
        cField[,1],
        cField[,height]
    ))) {
        counts[[c]] <- 0
    }

    return(max(unlist(counts)))
}

calculateSecond <- function(filename, maxDistance) {
    coordinates <- list.map(list.map(splitStr(readInputFile(filename), "\n"), splitStr(., ", ")), as.integer(.))

    center <- as.integer(c(
        sum(range(list.map(coordinates, .[1])))/2,
        sum(range(list.map(coordinates, .[2])))/2
    ))

    distance <- function(p) {
        sum(unlist(list.map(coordinates, sum(abs(. - p)))))
    }

    result <- if (distance(center) < maxDistance) 1 else 0

    n <- 1
    repeat {
        found <- FALSE
        for (p in frame(center, n)) {
            if (distance(p) < maxDistance) {
                result <- result + 1
                found <- TRUE
            }
        }

        if (!found) {
            break
        }
        n <- n + 1
    }

    return(result)
}

frame <- function(p, n) {
    r <- list(c(p[1], p[2]-n), c(p[1], p[2]+n))

    for (x in 1:n) {
        y <- n - x

        r <- append(r, list(c(p[1]+x, p[2]+y)))
        r <- append(r, list(c(p[1]-x, p[2]+y)))

        if (y != 0) {
            r <- append(r, list(c(p[1]+x, p[2]-y)))
            r <- append(r, list(c(p[1]-x, p[2]-y)))
        }
    }

    return(r)
}