validateFirst <- function() {
    return(expect(calculateFirst("input_test_1.txt"), "5941429882"))
}

solveFirst <- function() {
    return(calculateFirst("input.txt"))
}

validateSecond <- function() {
    return(expect(calculateSecond("input_test_2.txt"), 2018))
}

solveSecond <- function() {
    return(calculateSecond("input.txt"))
}

calculateFirst <- function(filename) {
    n <- as.integer(readInputFile(filename))
    recipes <- c(3,7)
    elves <- c(1, 2)
    l <- length(recipes)

    while (l < (n+10)) {
        if (length(recipes) - l < 10) {
            recipes <- c(recipes, rep(0, 10000))
        }

        v <- recipes[elves[1]] + recipes[elves[2]]
        if (v >= 10) {
            recipes[l+1] <- 1
            recipes[l+2] <- v %% 10
            l <- l + 2
        } else {
            recipes[l+1] <- v
            l <- l + 1
        }

        elves <- (elves + recipes[elves]) %% l + 1
    }

    return(paste(recipes[(n+1):(n+10)], collapse=""))
}

calculateSecond <- function(filename) {
    target <- as.integer(unlist(splitStr(readInputFile(filename), "")))

    recipes <- c(3,7)
    elves <- c(1, 2)
    l <- length(recipes)

    repeat {
        if (length(recipes) - l < 10) {
            recipes <- c(recipes, rep(0, 10000))
        }

        new <- recipes[elves[1]] + recipes[elves[2]]
        if (new >= 10) new <- c(1, new %% 10)

        for (v in new) {
            l <- l + 1
            recipes[l] <- v

            if (l > length(target)) {
                if (all(recipes[(l-length(target)+1):l] == target)) {
                    return(l - length(target))
                }
            }
        }

        elves <- (elves + recipes[elves]) %% l + 1
    }


    return(0)
}
