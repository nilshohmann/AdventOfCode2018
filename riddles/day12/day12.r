validateFirst <- function() {
    return(expect(calculateFirst("input_test.txt"), 325))
}

solveFirst <- function() {
    return(calculateFirst("input.txt"))
}

validateSecond <- function() {
    return(expect(calculateSecond("input_test.txt"), 999999999374))
}

solveSecond <- function() {
    return(calculateSecond("input.txt"))
}

calculateFirst <- function(filename) {
    lines <- splitStr(readInputFile(filename), "\n")

    plants <- as.plants(splitStr(lines[1], ": ")[2])
    rules <- parseRules(lines[-(1:2)])

    for (g in 1:20) {
        plants <- nextGeneration(plants, rules)
    }

    return(sum(as.integer(names(plants))))
}

calculateSecond <- function(filename) {
    lines <- splitStr(readInputFile(filename), "\n")

    plants <- as.plants(splitStr(lines[1], ": ")[2])
    rules <- parseRules(lines[-(1:2)])

    diffs <- c()
    previous <- sum(as.integer(names(plants)))

    g <- 1
    repeat {
        plants <- nextGeneration(plants, rules)

        count <- sum(as.integer(names(plants)))
        diffs <- c(diffs, count - previous)
        previous <- count

        # Wait until the growth in 10 subsequent generations is constant
        if (length(diffs) > 10 && length(unique(tail(diffs, n=10))) == 1) {
            break
        }

        g <- g + 1
    }

    return((50000000000 - g) * tail(diffs, n=1) + previous)
}

nextGeneration <- function(plants, rules) {
    find <- function(i) {
        from.binary(list.map(plants[as.character((i-2):(i+2))], if(is.null(.)) 0 else 1))
    }

    nextPlants <- list()

    range <- as.integer(names(plants)[c(1, length(plants))])
    for (i in seq(from=range[1]-2, to=range[2]+2)) {
        if (find(i) %in% rules) {
            nextPlants[as.character(i)] <- TRUE
        }
    }

    return(nextPlants)
}

as.plants <- function(data) {
    plants <- list()
    i <- 0
    for (e in splitStr(data, "")) {
        if (e == '#') plants[as.character(i)] <- TRUE
        i <- i + 1
    }
    return(plants)
}

f <- rev(2**(1:5 - 1))
from.binary <- function(values) {
    if (class(values) == "list") {
        values <- unlist(values)
    }
    sum(as.integer(values) * f)
}

parseRules <- function(lines) {
    result <- c()
    for (line in lines) {
        data <- splitStr(line, " => ")
        if (data[2] == "#") {
            values <- splitStr(data[1], "")
            values[values == "."] <- 0
            values[values == "#"] <- 1
            result <- c(result, from.binary(values))
        }
    }
    return(result)
}