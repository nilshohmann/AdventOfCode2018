validateFirst <- function() {
    return(expect(calculateFirst("input_test.txt"), 10))
}

solveFirst <- function() {
    return(calculateFirst("input.txt"))
}

validateSecond <- function() {
    return(expect(calculateSecond("input_test.txt"), 4))
}

solveSecond <- function() {
    return(calculateSecond("input.txt"))
}

calculateFirst <- function(filename) {
    polymer <- splitStr(readInputFile(filename), "")

    polymer <- reducePolymer(polymer)

    return(length(polymer))
}

calculateSecond <- function(filename) {
    polymer <- splitStr(readInputFile(filename), "")

    best <- 10e5

    for (l in LETTERS) {
        r <- reducePolymer(unlist(list.filter(polymer, toupper(.) != l)))

        if (length(r) < best) {
            best <- length(r)
        }
    }

    return(best)
}

reducePolymer <- function(polymer) {
    repeat {
        found <- FALSE
        i <- 1
        repeat {
            if (i >= length(polymer)) {
                break
            }

            if (polymer[i] != polymer[i+1] && tolower(polymer[i]) == tolower(polymer[i+1])) {
                polymer <- polymer[-c(i, i+1)]
                found <- TRUE
            } else {
                i <- i + 1
            }
        }

        if (!found) {
            break
        }
    }

    return(polymer)
}
