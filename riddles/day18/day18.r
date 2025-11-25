validateFirst <- function() {
    return(expect(calculateFirst("input_test.txt"), 1147))
}

solveFirst <- function() {
    return(calculateFirst("input.txt"))
}

validateSecond <- function() {
    return(TRUE) # No further test data
}

solveSecond <- function() {
    return(calculateSecond("input.txt"))
}

G <- 0 # open ground
T <- 1 # trees
L <- 2 # lumberyard

calculateFirst <- function(filename) {
    map <- readMap(filename)

    for (i in seq(1, 10)) {
        map <- nextMinute(map)
    }

    return(list.count(map, . == T) * list.count(map, . == L))
}

calculateSecond <- function(filename) {
    maps <- list(readMap(filename))

    target <- 1000000000

    for (i in seq(2, 1000)) {
        map <- nextMinute(maps[[length(maps)]])
        for (j in seq_along(maps)) {
            if (all(maps[[j]] == map)) {
                index <- j + (target - j) %% (i - j)
                map <- maps[[index + 1]]
                return(list.count(map, . == T) * list.count(map, . == L))
            }
        }

        maps[[length(maps)+1]] <- map
    }

    return(0)
}

readMap <- function(filename) {
    lines <- splitStr(readInputFile(filename), "\n")
    size <- length(lines)

    map <- matrix(0, nrow=size+2, ncol=size+2)
    for (y in seq_along(lines)) {
        line <- splitStr(lines[y], "")
        for (x in seq_along(line)) {
            map[y+1, x+1] <- switch(line[x], "."=G, "|"=T, "#"=L)
        }
    }

    return(map)
}

around <- list(c(-1,-1), c(0,-1), c(1,-1), c(-1,0), c(1,0), c(-1,1), c(0,1), c(1,1))

nextMinute <- function(map) {
    at <- function(p) {
        map[p[2], p[1]]
    }

    new_map <- matrix(G, nrow=NROW(map), ncol=NCOL(map))
    for (y in seq(2, NROW(map)-1)) {
        for (x in seq(2, NCOL(map)-1)) {
            p <- c(x, y)
            if (map[y,x] == G) {
                new_map[y,x] <- if (list.count(around, at(. + p) == T) >= 3) T else G
            } else if (map[y,x] == T) {
                new_map[y,x] <- if (list.count(around, at(. + p) == L) >= 3) L else T
            } else if (map[y,x] == L) {
                new_map[y,x] <- if (list.count(around, at(. + p) == T) == 0 || list.count(around, at(. + p) == L) == 0) G else L
            }
        }
    }

    return(new_map)
}