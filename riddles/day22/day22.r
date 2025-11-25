validateFirst <- function() {
    return(expect(calculateFirst("input_test.txt"), 114))
}

solveFirst <- function() {
    return(calculateFirst("input.txt"))
}

validateSecond <- function() {
    return(expect(calculateSecond("input_test.txt"), 45))
}

solveSecond <- function() {
    return(calculateSecond("input.txt"))
}

calculateFirst <- function(filename) {
    levels <- readLevels(readInput(filename))

    return(sum(unlist(list.map(levels, . %% 3))))
}

# 0 -> no item
# 1 -> flashlight
# 2 -> climbing gear
# 0 -> rocky    allowed: 1 / 2
# 1 -> wet      allowed: 0 / 2
# 2 -> narrow   allowed: 0 / 1

DIRS <- list(-1i, 1, 1i, -1)

key <- function(state) {
    paste(Re(state$p), Im(state$p), state$e, sep=",")
}

heap <- list()

calculateSecond <- function(filename) {
    input <- readInput(filename)
    regions <- readLevels(input, 1000) %% 3

    visited <- list(
        hashmap(default=9999),
        hashmap(default=9999),
        hashmap(default=9999)
    )

    heap <<- list(elements=list(), size=0)
    insert(list(p=1+1i, e=1, t=0))
    insert(list(p=1+1i, e=2, t=7))

    target <- (input$targetX+1) + (input$targetY+1) * 1i

    repeat {
        state <- pop()

        if (state$p == target && state$e == 1) {
            return(state$t)
        }

        if (visited[[state$e+1]][[state$p]] <= state$t) {
            next
        }
        visited[[state$e+1]][[state$p]] <- state$t

        r <- regions[Im(state$p), Re(state$p)]
        for (d in DIRS) {
            p <- state$p + d
            if (Re(p) < 1 || Im(p) < 1) {
                next
            }

            n <- regions[Im(p), Re(p)]
            if (n == state$e) {
                next
            }

            for (e in c(0,1,2)[-c(n+1)]) {
                t <- state$t + (if (e == state$e) 1 else 8)
                if (visited[[e+1]][[p]] >= state$t) {
                    insert(list(p=p, e=e, t=t))
                }
            }
        }
    }

    return(0)
}

readInput <- function(filename) {
    matches <- as.integer(str_match(readInputFile(filename), "depth: ([0-9]+)\ntarget: ([0-9]+),([0-9]+)")[1,c(2,3,4)])
    depth <- matches[1]
    targetX <- matches[2]
    targetY <- matches[3]

    return(list(depth=matches[1], targetX=matches[2], targetY=matches[3]))
}

readLevels <- function(input, buffer=0) {
    depth <- input$depth
    targetX <- input$targetX
    targetY <- input$targetY

    levels <- matrix(0, nrow=targetY+1+buffer, ncol=targetX+1+buffer)

    for (y in seq(from=0, to=targetY + buffer)) {
        for (x in seq(from=0, to=targetX + buffer)) {
            if (y == 0) {
                index <- x * 16807
            } else if (x == 0) {
                index <- y * 48271
            } else {
                index <- levels[y, x+1] * levels[y+1, x]
            }

            level <- (index + depth) %% 20183
            levels[y+1, x+1] <- level
        }
    }

    levels[targetY+1, targetX+1] <- 510

    return(levels)
}

insert <- function(state) {
    i <- heap$size+1
    if (i >= length(heap$elements)) {
        heap$elements[[length(heap$elements) + 1024]] <<- list()
    }
    heap$elements[[i]] <<- state
    heap$size <<- heap$size + 1

    while (i > 1) {
        p <- i %/% 2
        if (heap$elements[[p]]$t > heap$elements[[i]]$t) {
            t <- heap$elements[[p]]
            heap$elements[[p]] <<- heap$elements[[i]]
            heap$elements[[i]] <<- t
        } else {
            break
        }

        i <- p
    }
}

pop <- function() {
    if (heap$size == 0) {
        stop("Cannot extract from an empty heap.")
    }

    state <- heap$elements[[1]]
    heap$size <<- heap$size - 1

    if (heap$size > 0) {
        heap$elements[[1]] <<- heap$elements[[heap$size+1]]

        i <- 1

        repeat {
            smallest <- i
            left <- 2*i
            right <- 2*i + 1

            if (left <= heap$size && heap$elements[[left]]$t < heap$elements[[smallest]]$t) {
                smallest <- left
            }
            if (right <= heap$size && heap$elements[[right]]$t < heap$elements[[smallest]]$t) {
                smallest <- right
            }

            if (smallest == i) {
                break
            }

            t <- heap$elements[[smallest]]
            heap$elements[[smallest]] <<- heap$elements[[i]]
            heap$elements[[i]] <<- t
            i <- smallest
        }
    } else {
        heap <<- list(elements=list(), size=0)
    }

    return(state)
}