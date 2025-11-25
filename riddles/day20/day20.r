validateFirst <- function() {
    return(expect(calculateFirst("input_test.txt"), 31))
}

solveFirst <- function() {
    return(calculateFirst("input.txt"))
}

validateSecond <- function() {
    return(TRUE) # No further data
}

solveSecond <- function() {
    return(calculateSecond("input.txt"))
}

DIRS <- list(
    "N"=-1i,
    "E"=1,
    "S"=1i,
    "W"=-1
)

calculateFirst <- function(filename) {
    doors <- readDoors(filename)

    map <- hashset()
    map[[at(0)]] <- TRUE

    states <- c(0)
    i <- 0
    while (length(states) > 0) {
        newStates <- hashset()

        for (p in states) {
            for (d in DIRS) {
                if (doors[[at(p+d)]]) {
                    if (!map[[at(p+2*d)]]) {
                        map[[at(p+2*d)]] <- TRUE
                        newStates[[p + 2*d]] <- TRUE
                    }
                }
            }
        }

        states <- keys(newStates)
        i <- i + 1
    }

    return(i - 1)
}

calculateSecond <- function(filename) {
    doors <- readDoors(filename)

    map <- hashmap()
    map[[at(0)]] <- 0

    states <- c(0)
    i <- 1
    while (length(states) > 0) {
        newStates <- hashset()

        for (p in states) {
            for (d in DIRS) {
                if (doors[[at(p+d)]]) {
                    if (is.null(map[[at(p+2*d)]])) {
                        map[[at(p+2*d)]] <- i
                        newStates[[p + 2*d]] <- TRUE
                    }
                }
            }
        }

        states <- keys(newStates)
        i <- i + 1
    }

    return(list.count(values(map), . >= 1000))
}

at <- function(p) {
    return(paste(Re(p), Im(p), sep=","))
}

readDoors <- function(filename) {
    value <- splitStr(readInputFile(filename), "")

    p <- c(0)
    positions <- list(list(p))
    doors <- hashset()

    i <- 2
    repeat {
        switch(value[i],
        "$"={
            break
        },
        ")"={
            p <- unlist(positions[[length(positions)]])
            p <- p[!duplicated(p)]
            positions[[length(positions)]] <- NULL
            positions[[length(positions)]][[length(positions[[length(positions)]])]] <- p
        },
        "|"={
            p <- unlist(tail(positions[[length(positions) - 1]], 1))
            positions[[length(positions)]] <- c(positions[[length(positions)]], p)
        },
        "("={
            positions[[length(positions) + 1]] <- list(p)
        },
        {
            d <- DIRS[[value[i]]]
            doors[[at(p + d)]] <- TRUE

            p <- p + 2*d
            positions[[length(positions)]][[length(positions[[length(positions)]])]] <- p
        })

        i <- i + 1
    }

    return(doors)
}