validateFirst <- function() {
    return(expect(calculateFirst("input_test.txt"), 57))
}

solveFirst <- function() {
    return(calculateFirst("input.txt"))
}

validateSecond <- function() {
    return(expect(calculateSecond("input_test.txt"), 29))
}

solveSecond <- function() {
    return(calculateSecond("input.txt"))
}

calculateFirst <- function(filename) {
    return(countWater(filename))
}

calculateSecond <- function(filename) {
    return(countWater(filename, TRUE))
}

countWater <- function(filename, findResting=FALSE) {
    map <- readMap(filename)
    yRange <- range(list.map(keys(map), . %/% 10e6))

    water <- hashset()
    resting <- hashset()

    flow <- function(start) {
        pos <- start

        repeat {
            n <- pos + 1i
            if (Im(n) > yRange[2]) {
                return(TRUE)
            }

            if (map[[at(n)]] || resting[[at(n)]]) {
                break
            }

            if (water[[at(n)]]) {
                return(TRUE)
            }

            pos <- n
            water[[at(pos)]] <<- TRUE
        }

        while (Im(pos) > Im(start)) {
            found <- FALSE

            r <- c(left=Re(pos), right=Re(pos))

            for (d in c(-1, 1)) {
                n <- pos + d
                if (!map[[at(n)]]) {
                    repeat {
                        water[[at(n)]] <<- TRUE
                        if (Re(n) < r[1]) r[1] <- Re(n)
                        if (Re(n) > r[2]) r[2] <- Re(n)

                        if (!map[[at(n + 1i)]] && !resting[[at(n + 1i)]] && flow(n)) {
                            found <- TRUE
                            break
                        }

                        if (map[[at(n + d)]]) {
                            break
                        }

                        n <- n + d
                    }
                }
            }

            if (found) {
                return(TRUE)
            } else {
                for (x in seq(r[1], r[2])) {
                    resting[[at(x + Im(pos) * 1i)]] <<- TRUE
                }
            }

            pos <- pos - 1i
        }

        return(FALSE)
    }

    flow(500 + 0i)

    if (findResting) {
        return(length(keys(resting)))
    } else {
        return(length(list.filter(keys(water), . > yRange[1] * 10e6)))
    }
}

at <- function(pos) {
    10e6*Im(pos) + Re(pos)
}

readMap <- function(filename) {
    map <- hashset()

    lines <- splitStr(readInputFile(filename), "\n")
    for (line in lines) {
        values <- splitStr(line, ", ")
        r <- as.integer(splitStr(substring(values[2], 3), ".."))

        if (startsWith(line, "x")) {
            x <- as.integer(substring(values[1], 3))
            for (y in r[1]:r[2]) {
                map[[at(x + y*1i)]] <- TRUE
            }
        } else {
            y <- as.integer(substring(values[1], 3))
            for (x in r[1]:r[2]) {
                map[[at(x + y*1i)]] <- TRUE
            }
        }
    }

    return(map)
}


