validateFirst <- function() {
    return(expect(calculateFirst("input_test.txt"), "CABDFE"))
}

solveFirst <- function() {
    return(calculateFirst("input.txt"))
}

validateSecond <- function() {
    return(expect(calculateSecond("input_test.txt", 2, 0), 15))
}

solveSecond <- function() {
    return(calculateSecond("input.txt", 5, 60))
}

calculateFirst <- function(filename) {
    steps <- parseSteps(splitStr(readInputFile(filename), "\n"))

    result <- c()

    while (length(steps) > 0) {
        for (name in names(steps)) {
            if (length(steps[[name]]) == 0) {
                steps[[name]] <- NULL
                result <- append(result, name)

                for (n in names(steps)) {
                    steps[[n]] <- list.filter(steps[[n]], . != name)
                }
                break
            }
        }
    }

    return(paste(result, collapse=""))
}

calculateSecond <- function(filename, workers, delay) {
    steps <- parseSteps(splitStr(readInputFile(filename), "\n"))

    states <- list()
    for (s in list.filter(names(steps), length(steps[[.]]) == 0)) {
        steps[[s]] <- NULL
        states <- append(states, list(list(s=s, t=delay + match(s, LETTERS))))
    }

    result <- 0
    while (length(states) > 0) {
        if (length(states) > 1) {
            states <- list.sort(states, t)
        }

        s <- states[[1]]$s
        t <- states[[1]]$t
        result <- result + t

        states[[1]] <- NULL
        for (i in seq_along(states)) {
            states[[i]]$t <- states[[i]]$t - t
        }

        for (n in names(steps)) {
            steps[[n]] <- list.filter(steps[[n]], . != s)
        }

        nextSteps <- list.sort(list.filter(names(steps), length(steps[[.]]) == 0))

        while (length(nextSteps) > 0 && length(states) < workers) {
            s <- nextSteps[1]
            steps[[s]] <- NULL
            nextSteps <- nextSteps[-c(1)]
            states <- append(states, list(list(s=s, t=delay + match(s, LETTERS))))
        }
    }

    return(result)
}

parseSteps <- function(lines) {
    matches <- str_match(lines, "Step ([A-Z]) must be finished before step ([A-Z]) can begin.")
    steps <- str_sort(unique(c(matches[,2], matches[,3])))

    result <- list()
    for (step in steps) {
        result <- append(result, list(list()))
    }
    names(result) <- steps
    for (i in seq_along(matches[,1])) {
        result[[matches[i,3]]] <- append(result[[matches[i,3]]], list(matches[i,2]))
    }
    return(result)
}
