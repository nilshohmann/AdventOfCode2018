validateFirst <- function() {
    return(expect(calculateFirst("input_test.txt"), 138))
}

solveFirst <- function() {
    return(calculateFirst("input.txt"))
}

validateSecond <- function() {
    return(expect(calculateSecond("input_test.txt"), 66))
}

solveSecond <- function() {
    return(calculateSecond("input.txt"))
}

calculateFirst <- function(filename) {
    data <- splitAsInt(readInputFile(filename), " ")

    meta <- c()

    n <- 3
    stack <- list(list(c=data[1], n=data[2]))

    while (length(stack) > 0) {
        s <- stack[[length(stack)]]

        if (s$c == 0) {
            stack[[length(stack)]] <- NULL
            meta <- append(meta, data[seq(n, length.out=s$n)])
            n <- n + s$n
        } else {
            stack[[length(stack)]]$c <- s$c - 1
            stack <- append(stack, list(list(c=data[n], n=data[n+1])))
            n <- n + 2
        }
    }

    return(sum(meta))
}

calculateSecond <- function(filename) {
    data <- splitAsInt(readInputFile(filename), " ")

    n <- 3
    stack <- list(list(c=data[1], r=data[1], n=data[2]))
    children <- list(list(), list())

    while (length(stack) > 0) {
        s <- stack[[length(stack)]]

        if (s$r == 0) {
            stack[[length(stack)]] <- NULL
            meta <- data[seq(n, length.out=s$n)]
            if (s$c == 0) {
                children[[length(children)]] <- append(children[[length(children)]], sum(meta))
            } else {
                values <- children[[length(children)]]
                values <- values[meta]
                values[values=='NULL'] <- 0
                children[[length(children)]] <- NULL
                children[[length(children)]] <- append(children[[length(children)]], list(sum(unlist(values))))
            }
            n <- n + s$n
        } else {
            stack[[length(stack)]]$r <- s$r - 1
            nextNode <- list(c=data[n], r=data[n], n=data[n+1])
            stack <- append(stack, list(nextNode))
            if (nextNode$c > 0) {
                children <- append(children, list(list()))
            }
            n <- n + 2
        }
    }

    return(unlist(children))
}
