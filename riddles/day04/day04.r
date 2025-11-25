validateFirst <- function() {
    return(expect(calculateFirst("input_test.txt"), 240))
}

solveFirst <- function() {
    return(calculateFirst("input.txt"))
}

validateSecond <- function() {
    return(expect(calculateSecond("input_test.txt"), 4455))
}

solveSecond <- function() {
    return(calculateSecond("input.txt"))
}

calculateFirst <- function(filename) {
    guards <- readGuards(filename)

    best <- list(guard=0, time=0, max=0)

    for (guard in names(guards)) {
        times <- rep(0, 60)

        for (time in guards[[guard]]) {
            for (i in (time$from+1):(time$to)) {
                times[i] <- times[i] + 1
            }
        }

        if (sum(times) > best$time) {
            best <- list(guard=as.integer(guard), time=sum(times), max=which.max(times)-1)
        }
    }

    return(best$guard * best$max)
}

calculateSecond <- function(filename) {
    guards <- readGuards(filename)

    best <- list(guard=0, time=0, max=0)

    for (guard in names(guards)) {
        times <- rep(0, 60)

        for (time in guards[[guard]]) {
            for (i in (time$from+1):(time$to)) {
                times[i] <- times[i] + 1
            }
        }

        m <- which.max(times)
        if (times[m] > best$max) {
            best <- list(guard=as.integer(guard), time=m - 1, max=times[m])
        }
    }

    return(best$guard * best$time)
}

readGuards <- function(filename) {
    guardLine <- function(line) {
        temp <- splitStr(line, "Guard #")
        if (length(temp) > 1) {
            return(splitStr(temp[2], " ")[1])
        }

        return(NULL)
    }

    getMinutes <- function(line) {
        as.integer(substring(splitStr(line, ":")[2], 1, 2))
    }

    guards <- list()

    currentGuard <- NULL
    currentSleep <- -1

    for (line in str_sort(splitStr(readInputFile(filename), "\n"))) {
        guard <- guardLine(line)
        if (!is.null(guard)) {
            currentGuard <- guard

        } else {
            if (str_detect(line, "falls asleep")) {
                currentSleep <- getMinutes(line)

            } else if (str_detect(line, "wakes up")) {
                time <- list(from=currentSleep, to=getMinutes(line))
                guard <- if (is.null(guards[[currentGuard]])) list() else guards[[currentGuard]]
                guard <- append(guard, list(time))
                guards[[currentGuard]] <- guard

            } else {
                cat("Invalid line: >", line, "<!\n", sep="")
            }
        }
    }

    return(guards)
}
