validateFirst <- function() {
    return(expect(calculateFirst("input_test.txt"), 3))
}

solveFirst <- function() {
    return(calculateFirst("input.txt"))
}

validateSecond <- function() {
    return(expect(calculateSecond("input_test.txt"), 2))
}

solveSecond <- function() {
    return(calculateSecond("input.txt"))
}

calculateFirst <- function(filename) {
    values <- as.integer(splitStr(readInputFile(filename), "\n"))
    return(sum(values))
}

calculateSecond <- function(filename) {
    values <- as.integer(splitStr(readInputFile(filename), "\n"))

    frequencies <- list()

    f <- 0
    for (v in values) {
        f <- f + v
        frequencies <- append(frequencies, f)
    }

    frequencies <- unlist(frequencies)
    r <- frequencies[length(frequencies)]

    f <- frequencies
    for (i in 1:1000) {
        f <- c(f, frequencies + i*r)
        d <- f[duplicated(f)]

        if (length(d) > 0) {
            return(d[1])
        }
    }
    return(0)
}