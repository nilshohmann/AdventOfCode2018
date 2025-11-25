validateFirst <- function() {
    return(expect(calculateFirst("input_test.txt"), "-"))
}

solveFirst <- function() {
    return(calculateFirst("input.txt"))
}

validateSecond <- function() {
    return(expect(calculateSecond("input_test.txt"), 3))
}

solveSecond <- function() {
    return(calculateSecond("input.txt"))
}

calculateFirst <- function(filename) {
    calculate(filename, plotResult=TRUE)

    return("-")
}

calculateSecond <- function(filename) {
    return(calculate(filename))
}

calculate <- function(filename, plotResult=FALSE) {
    values <- str_match(splitStr(readInputFile(filename), "\n"), "position=< *([-0-9]+),  *([-0-9]+)> velocity=< *([-0-9]+),  *([-0-9]+)>")
    positions <- matrix(as.integer(values[,2:3]), ncol=2)
    velocities <- matrix(as.integer(values[,4:5]), ncol=2)

    height <- -Reduce(`-`, range(positions[,2]))

    i <- 0
    repeat {
        t <- positions + velocities
        h <- -Reduce(`-`, range(t[,2]))
        if (h > height) {
            break
        }
        height <- h
        positions <- t
        i <- i + 1
    }

    if (plotResult) {
        plot(positions)
    }

    return(i)
}

plot <- function(points) {
    xr <- range(points[,1])
    yr <- range(points[,2])
    width <- xr[2]-xr[1]+1
    height <- yr[2]-yr[1]+1
    offset <- c(xr[1] - 1, yr[1] - 1)

    m <- matrix(rep(" ", width*height), ncol=width)
    for (i in seq_along(points[,1])) {
        p <- points[i,]-offset
        m[p[2], p[1]] <- "#"
    }

    for (i in seq_along(m[,1])) {
        cat(m[i, ], "\n", sep="")
    }
}
