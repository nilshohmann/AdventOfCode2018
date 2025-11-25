validateFirst <- function() {
    return(expect(calculateFirst("input_test.txt"), 37305))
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

calculateFirst <- function(filename) {
    values <- as.integer(str_match(readInputFile(filename), "([0-9]+) players; last marble is worth ([0-9]+) points")[-c(1)])

    scores <- play(players=values[1], marbles=values[2])

    return(max(scores))
}

calculateSecond <- function(filename) {
    values <- as.integer(str_match(readInputFile(filename), "([0-9]+) players; last marble is worth ([0-9]+) points")[-c(1)])

    scores <- play(players=values[1], marbles=values[2] * 100)

    return(max(scores))
}

play <- function(players, marbles) {
    field <- matrix(rep(0, marbles*2+2), ncol=2)
    field[1,] <- c(1,1)

    c <- 1
    scores <- rep(0, players)

    for (m in 1:marbles) {
        if (m %% 23 == 0) {
            for (i in 1:7) c <- field[c, 1]

            scores[(m %% players + 1)] <- scores[(m %% players) + 1] + m + c - 1

            field[field[c, 1], 2] <- field[c, 2]
            field[field[c, 2], 1] <- field[c, 1]

            n <- field[c, 2]
            field[c,] <- c(0, 0)
            c <- n
        } else {
            c <- field[c, 2]

            field[m+1, 1] <- c
            field[m+1, 2] <- field[c, 2]
            field[field[c, 2], 1] <- m+1
            field[c, 2] <- m+1

            c <- m+1
        }
    }

    return(scores)
}

play_2 <- function(players, marbles) {
    field <- c(0, 2, 1, 3)
    for (m in 4:22) {
        field <- c(field[2:length(field)], field[1], m)
    }

    scores <- rep(0, players)

    m <- 22
    while (m < marbles) {
        i <- length(field) - 7
        scores[(m %% players + 1)] <- scores[(m %% players) + 1] + m + 1 + field[i]
        field <- c(field[(i+2):length(field)], field[1:(i-1)], field[i+1])

        temp <- c()
        for (o in 1:22) temp <- c(temp, field[o], m+o+1)
        field <- if(length(field) < 23) temp else c(field[23:length(field)], temp)

        m <- m + 23
    }

    return(scores)
}
