validateFirst <- function() {
    return(expect(calculateFirst("input_test.txt"), 18740))
}

solveFirst <- function() {
    return(calculateFirst("input.txt"))
}

validateSecond <- function() {
    return(expect(calculateSecond("input_test.txt"), 1140))
}

solveSecond <- function() {
    return(calculateSecond("input.txt"))
}

DIRECTIONS <- list(
    as.integer(c(-1, 0)), # up
    as.integer(c(0, -1)), # left
    as.integer(c(0, 1)), # right
    as.integer(c(1, 0)) # down
)

calculateFirst <- function(filename) {
    map <- readMap(filename)

    return(calculate(map, 3))
}

calculateSecond <- function(filename) {
    map <- readMap(filename)

    for (d in 4:100) {
        c <- calculate(map, d)
        if (c > 0) return(c)
    }

    return(0)
}

calculate <- function(map, elfDamage) {
    elves <- 0
    for (e in list.filter(map, t == "E")) {
        e$damage <- elfDamage
        elves <- elves + 1
        map[[paste(e$pos, collapse=",")]] <- e
    }

    entities <- list.sort(list.filter(map, t != "."), pos[1], pos[2])

    rounds <- 0
    finished <- FALSE
    while (length(unique(list.map(entities, t))) > 1) {
        for (e in entities) {
            e <- map[[paste(e$pos, collapse=",")]]
            if (e$t == '.' || e$hp <= 0) next

            enemy <- if (e$t == "E") "G" else "E"
            if (length(list.filter(map, t == enemy)) == 0) {
                finished <- TRUE
                break
            }

            m <- bestMove(e, map)
            if (!is.null(m)) {
                map[[paste(e$pos, collapse=",")]] <- list(t=".")
                e$pos <- e$pos + m
                map[[paste(e$pos, collapse=",")]] <- e
            }

            targets <- list.sort(list.filter(list.map(DIRECTIONS, map[[paste(e$pos + ., collapse=",")]]), .$t == enemy), hp, pos[1], pos[2])
            if (length(targets) > 0) {
                target <- targets[[1]]
                target$hp <- target$hp - e$damage

                if (target$hp <= 0) {
                    map[[paste(target$pos, collapse=",")]] <- list(t=".")
                } else {
                    map[[paste(target$pos, collapse=",")]] <- target
                }
            }
        }

        entities <- list.sort(list.filter(map, t != "."), pos[1], pos[2])
        if (finished) {
            break
        }

        rounds <- rounds + 1
    }

    if (elfDamage > 3 && list.count(map, t == "E") != elves) {
        return(-1)
    }

    hpLeft <- sum(unlist(list.map(entities, hp)))
    return(rounds * hpLeft)
}

readMap <- function(filename) {
    lines <- splitStr(readInputFile(filename), "\n")

    map <- list()
    for (y in 1:length(lines)) {
        line <- splitStr(lines[y], "")
        for (x in 1:length(line)) {
            p <- paste(y, x, sep=",")
            c <- line[x]

            if (c == ".") {
                map[[p]] <- list(t=".")
            } else if (c == "E" || c == "G") {
                map[[p]] <- list(t=c, pos=c(y,x), hp=200, damage=3)
            }
        }
    }

    return(map)
}

bestMove <- function(entity, map) {
    best <- list()

    states <- list()
    for (d in DIRECTIONS) {
        p <- entity$pos + d
        x <- map[[paste(p, collapse=",")]]
        if (is.null(x)) next

        if (x$t == ".") {
            map[[paste(p, collapse=",")]] <- NULL
            states[[length(states)+1]] <- list(d=d, p=p, c=1)
        } else if (x$t != entity$t) {
            return(NULL)
        }
    }

    while (length(states) > 0) {
        state <- states[[1]]
        states[[1]] <- NULL

        if (length(best) > 0 && state$c > best[[1]]$c) break

        for (d in DIRECTIONS) {
            p <- state$p + d
            x <- map[[paste(p, collapse=",")]]
            if (is.null(x)) next

            if (x$t == ".") {
                map[[paste(p, collapse=",")]] <- NULL
                states[[length(states)+1]] <- list(d=state$d, p=p, c=state$c+1)
            } else if (x$t != entity$t) {
                best[[length(best)+1]] <- list(d=state$d, c=state$c)
            }
        }
    }

    if (length(best) == 0) {
        return(NULL)
    }

    return(list.sort(best, d[1], d[2])[[1]]$d)
}