validateFirst <- function() {
    return(expect(calculateFirst("input_test.txt"), 4))
}

solveFirst <- function() {
    return(calculateFirst("input.txt"))
}

validateSecond <- function() {
    return(TRUE) # No further test data
}

solveSecond <- function() {
    return("FINISHED")
}

calculateFirst <- function(filename) {
    points <- list.map(splitStr(readInputFile(filename), "\n"), splitAsInt(., ","))

    constellations = seq_along(points)

    for (i in seq(1, length(points)-1)) {
        for (j in seq(i+1, length(points))) {
            if (constellations[i] == constellations[j]) {
                next
            }

            if (distance(points[[i]], points[[j]]) <= 3) {
                constellations[constellations == constellations[j]] <- constellations[i]
            }
        }
    }

    return(length(unique(constellations)))
}

distance <- function(p1, p2) {
    sum(abs(p2 - p1))
}