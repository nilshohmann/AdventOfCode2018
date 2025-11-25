validateFirst <- function() {
    return(expect(calculateFirst("input_test_1.txt"), "7,3"))
}

solveFirst <- function() {
    return(calculateFirst("input.txt"))
}

validateSecond <- function() {
    return(expect(calculateSecond("input_test_2.txt"), "6,4"))
}

solveSecond <- function() {
    return(calculateSecond("input.txt"))
}

DIRECTION <- t(matrix(c(
    c(-1, 0), # up
    c(0, -1), # left
    c(1, 0), # down
    c(0, 1) # right
), nrow=2))

TURN <- c(
    1, # left
    0, # straight
    -1 # right
)

calculateFirst <- function(filename) {
    data <- readMap(filename)
    map <- data$map
    carts <- data$carts

    repeat {
        todo <- list.sort(carts, p[1], p[2])
        while (length(todo) > 0) {
            cart <- todo[[1]]
            carts[[paste(cart$p, collapse=",")]] <- NULL
            todo[[1]] <- NULL

            cart <- forward(cart, map)
            if (!is.null(carts[[paste(cart$p, collapse=",")]])) {
                return(paste(cart$p[2]-1, cart$p[1]-1, sep=","))
            }

            carts[[paste(cart$p, collapse=",")]] <- cart
        }
    }

    return("-")
}

calculateSecond <- function(filename) {
    data <- readMap(filename)
    map <- data$map
    carts <- data$carts

    while(length(carts) > 1) {
        todo <- list.sort(carts, p[1], p[2])
        while (length(todo) > 0) {
            cart <- todo[[1]]
            carts[[paste(cart$p, collapse=",")]] <- NULL
            todo[[1]] <- NULL

            cart <- forward(cart, map)
            if (!is.null(carts[[paste(cart$p, collapse=",")]])) {
                carts[[paste(cart$p, collapse=",")]] <- NULL
                todo[[paste(cart$p, collapse=",")]] <- NULL
                next
            }

            carts[[paste(cart$p, collapse=",")]] <- cart
        }
    }

    cart <- carts[[1]]
    return(paste(cart$p[2]-1, cart$p[1]-1, sep=","))
}

forward <- function(cart, map) {
    cart$p <- cart$p + DIRECTION[cart$d + 1,]

    switch(map[cart$p[1], cart$p[2]],
    "/"={
        if (cart$d == 0) cart$d <- 3
        else if (cart$d == 1) cart$d <- 2
        else if (cart$d == 2) cart$d <- 1
        else if (cart$d == 3) cart$d <- 0
    },
    "\\"={
        if (cart$d == 0) cart$d <- 1
        else if (cart$d == 1) cart$d <- 0
        else if (cart$d == 2) cart$d <- 3
        else if (cart$d == 3) cart$d <- 2
    },
    "+"={
        cart$d <- (cart$d + TURN[cart$t + 1]) %% 4
        cart$t <- (cart$t + 1) %% 3
    })

    return(cart)
}

readMap <- function(filename) {
    lines <- splitStr(readInputFile(filename), "\n")
    map <- t(matrix(unlist(list.map(lines, splitStr(., ""))), ncol=length(lines)))

    carts <- list()
    for (y in 1:NROW(map)) {
        for (x in 1:NCOL(map)) {
            switch(map[y,x],
            "^"={
                carts[[paste(y,x, sep=",")]] <- list(p=c(y,x), d=0, t=0)
                map[y,x] <- '|'
            },
            "<"={
                carts[[paste(y,x, sep=",")]] <- list(p=c(y,x), d=1, t=0)
                map[y,x] <- '-'
            },
            "v"={
                carts[[paste(y,x, sep=",")]] <- list(p=c(y,x), d=2, t=0)
                map[y,x] <- '|'
            },
            ">"={
                carts[[paste(y,x, sep=",")]] <- list(p=c(y,x), d=3, t=0)
                map[y,x] <- '-'
            })
        }
    }

    return(list(map=map, carts=carts))
}
