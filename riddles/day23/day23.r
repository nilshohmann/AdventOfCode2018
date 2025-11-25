validateFirst <- function() {
    return(expect(calculateFirst("input_test_1.txt"), 7))
}

solveFirst <- function() {
    return(calculateFirst("input.txt"))
}

validateSecond <- function() {
    return(expect(calculateSecond("input_test_2.txt"), 36))
}

solveSecond <- function() {
    return(calculateSecond("input.txt"))
}

calculateFirst <- function(filename) {
    bots <- list.sort(readBots(filename), -.[4])

    first <- bots[[1]]
    result <- list.count(bots, distance(first, .) <= first[4])

    return(result)
}

heap <- list()

calculateSecond <- function(filename) {
    heap <<- list(elements=list(), size=0)
    bots <- readBots(filename)

    intersects <- function(bot, box, size) {
        d <- 0
        for (i in c(1, 2, 3)) {
            d <- d + abs(bot[i] - box[i]) + abs(bot[i] - box[i] - size + 1) - size + 1
        }

        return(d %/% 2 <= bot[4])
    }

    extend <- max(unlist(list.map(bots, abs(c(.[[1]], .[[2]], .[[3]])))))
    # Find a exponential of 2, so we can halve the box along all axis to get 8 distinct new boxes for comparison
    extend <- 2 ** ceiling(log(extend) / log(2))

    insert(list(c=length(bots), size=2*extend, box=c(-extend, -extend, -extend)))

    repeat {
        state <- pop()

        if (state$size == 1) {
            return(distance(state$box, c(0,0,0)))
        }

        nextSize <- state$size %/% 2
        for (x in c(0,1)) {
            for (y in c(0,1)) {
                for (z in c(0,1)) {
                    nextBox <- state$box + c(x, y, z) * nextSize

                    count <- list.count(bots, intersects(., nextBox, nextSize))
                    insert(list(c=count, size=nextSize, box=nextBox))
                }
            }
        }
    }
}

distance <- function(b1, b2) {
    abs(b1[1] - b2[1]) + abs(b1[2] - b2[2]) + abs(b1[3] - b2[3])
}

readBots <- function(filename) {
    return(list.map(splitStr(readInputFile(filename), "\n"), {
        as.numeric(str_match(., "pos=<([-0-9]+),([-0-9]+),([-0-9]+)>, r=([0-9]+)")[-c(1)])
    }))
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
        if (heap$elements[[p]]$c < heap$elements[[i]]$c) {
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
            biggest <- i
            left <- 2*i
            right <- 2*i + 1

            if (left <= heap$size && heap$elements[[left]]$c > heap$elements[[biggest]]$c) {
                biggest <- left
            }
            if (right <= heap$size && heap$elements[[right]]$c > heap$elements[[biggest]]$c) {
                biggest <- right
            }

            if (biggest == i) {
                break
            }

            t <- heap$elements[[biggest]]
            heap$elements[[biggest]] <<- heap$elements[[i]]
            heap$elements[[i]] <<- t
            i <- biggest
        }
    } else {
        heap <<- list(elements=list(), size=0)
    }

    return(state)
}