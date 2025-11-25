validateFirst <- function() {
    return(expect(calculateFirst("input_test.txt"), 1))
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
    data <- readInput(filename)

    result <- 0
    for (sample in data$samples) {
        if (length(possible_instructions(sample)) >= 3) {
            result <- result + 1
        }
    }

    return(result)
}

calculateSecond <- function(filename) {
    data <- readInput(filename)

    instructions <- rep("", length(INSTRUCTIONS))
    remaining <- list.map(data$sample, list(opcode=.$instruction[1], ops=possible_instructions(.)))

    while (length(remaining) > 0) {
        i <- list.first(remaining, function(v) { length(v$ops) == 1 })
        if (i < 0) {
            print(remaining)
            stop("No more candidates found")
        }

        item <- remaining[[i]]
        remaining[[i]] <- NULL

        s <- item$ops[1]
        instructions[item$opcode + 1] <- s

        i <- 1
        while (i <= length(remaining)) {
            ops <- list.filter(remaining[[i]]$ops, . != s)
            if (length(ops) > 0) {
                remaining[[i]]$ops <- ops
                i <- i + 1
            } else {
                remaining[[i]] <- NULL
            }
        }
    }

    registers <- rep(0, 4)
    for (p in data$program) {
        registers <- process(instructions[p[1] + 1], p[2], p[3], p[4], registers)
    }

    return(registers[1])
}

list.first <- function(l, p) {
    for (i in seq_along(l)) {
        if (p(l[[i]])) {
            return(i)
        }
    }
    return(-1)
}

INSTRUCTIONS <- c(
    "addr",
    "addi",
    "mulr",
    "muli",
    "banr",
    "bani",
    "borr",
    "bori",
    "setr",
    "seti",
    "gtir",
    "gtri",
    "gtrr",
    "eqir",
    "eqri",
    "eqrr"
)

possible_instructions <- function(sample) {
    list.filter(INSTRUCTIONS, all(process(., sample$instruction[2], sample$instruction[3], sample$instruction[4], sample$from) == sample$to))
}

process <- function(operation, a, b, target, registers) {
    registers[target+1] <- switch(operation,
    "addr"={ registers[a+1] + registers[b+1] },
    "addi"={ registers[a+1] + b },
    "mulr"={ registers[a+1] * registers[b+1] },
    "muli"={ registers[a+1] * b },
    "banr"={ bitwAnd(registers[a+1], registers[b+1]) },
    "bani"={ bitwAnd(registers[a+1], b) },
    "borr"={ bitwOr(registers[a+1], registers[b+1]) },
    "bori"={ bitwOr(registers[a+1], b) },
    "setr"={ registers[a+1] },
    "seti"={ a },
    "gtir"={ if (a > registers[b+1]) 1 else 0 },
    "gtri"={ if (registers[a+1] > b) 1 else 0 },
    "gtrr"={ if (registers[a+1] > registers[b+1]) 1 else 0 },
    "eqir"={ if (a == registers[b+1]) 1 else 0 },
    "eqri"={ if (registers[a+1] == b) 1 else 0 },
    "eqrr"={ if (registers[a+1] == registers[b+1]) 1 else 0 }
    )

    return(registers)
}

readInput <- function(filename) {
    data <- splitStr(readInputFile(filename), "\n\n\n\n")

    samples <- list()
    for (s in splitStr(data[1], "\n\n")) {
        matches <- str_match(s, "Before: \\[(.+)\\]\n(.+)\nAfter:  \\[(.+)\\]")
        samples[[length(samples)+1]] <- list(
            from=splitAsInt(matches[2], ", "),
            to=splitAsInt(matches[4], ", "),
            instruction=splitAsInt(matches[3], " ")
        )
    }

    program <- list.map(splitStr(data[2], "\n"), splitAsInt(., " "))
    names(program) <- NULL

    return(list(samples=samples, program=program))
}
