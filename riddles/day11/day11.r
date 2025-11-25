validateFirst <- function() {
    return(expect(calculateFirst("input_test.txt"), "21,61"))
}

solveFirst <- function() {
    return(calculateFirst("input.txt"))
}

validateSecond <- function() {
    return(expect(calculateSecond("input_test.txt"), "232,251,12"))
}

solveSecond <- function() {
    return(calculateSecond("input.txt"))
}

calculateFirst <- function(filename) {
    serial <- as.integer(readInputFile(filename))

    grid <- matrix(rep(0, 300*300), ncol=300)
    for (y in 1:300) {
        for (x in 1:300) {
            grid[y, x] <- level(x, y, serial)
        }
    }

    best <- list(x=0, y=0, l=0)
    for (y in 0:297) {
        for (x in 0:297) {
            l <- sum(grid[1:3 +y, 1:3 +x])
            if (l > best$l) best <- list(x=x+1, y=y+1, l=l)
        }
    }

    return(paste(best$x, best$y, sep=","))
}

calculateSecond <- function(filename) {
    serial <- as.integer(readInputFile(filename))

    grid <- matrix(rep(0, 300*300), ncol=300)
    for (y in 1:300) {
        for (x in 1:300) {
            grid[y, x] <- level(x, y, serial)
        }
    }

    best <- list(x=0, y=0, s=300, l=sum(grid))
    for (s in 299:1) {
        for (y in 0:(300 - s)) {
            for (x in 0:(300 - s)) {
                l <- sum(grid[1:s +y, 1:s +x])
                if (l > best$l) best <- list(x=x+1, y=y+1, s=s, l=l)
            }
        }
    }

    return(paste(best$x, best$y, best$s, sep=","))
}

level <- function(x, y, serial) {
    level <- ((x + 10) * y + serial) * (x + 10)
    return(((level %/% 100) %% 10) - 5)
}
