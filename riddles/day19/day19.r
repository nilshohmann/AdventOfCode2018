validateFirst <- function() {
    return(expect(calculateFirst("input_test.txt"), 6))
}

solveFirst <- function() {
    return(calculateFirst("input.txt"))
}

validateSecond <- function() {
    return(TRUE) # No further data
}

solveSecond <- function() {
    return(calculateSecond("input.txt"))
}

calculateFirst <- function(filename) {
    data <- readInstructions(filename)
    instructions <- data$instructions

    registers <- rep(0, 6)
    ip <- 0

    repeat {
        if (ip < 0 || ip >= length(instructions)) {
            break
        }

        registers[data$ip + 1] <- ip
        registers <- process(instructions[[ip + 1]], registers)

        ip <- registers[data$ip + 1]
        ip <- ip + 1
    }

    return(registers[1])
}

calculateSecond <- function(filename) {
    data <- readInstructions(filename)
    instructions <- data$instructions

    registers <- rep(0, 6)
    registers[1] <- 1
    ip <- 0

    repeat {
        if (ip == 1) {
            break
        }

        registers[data$ip + 1] <- ip
        registers <- process(instructions[[ip + 1]], registers)

        ip <- registers[data$ip + 1]
        ip <- ip + 1
    }

    target <- registers[2]
    result <- 0

    n <- 1
    while (n * n <= target) {
        if (target %% n == 0)
            result <- result + n + target %/% n
        n <- n + 1
    }

    return(result)

    # R0 <- 1
    # R1 # Prepared value
    # repeat {
    #    R5 <- 1
    #    repeat {
    #        R4 <- 1
    #        if (R4 * R5 == R1)
    #            R0 += R5
    #        R4 += 1
    #        if (R4 > R1)
    #            break
    #    }
    #    R5 += 1
    #    if (R5 > R1)
    #        return
    #}

    #  0: R3 += 16  # Jump to preparation

    # Main loop:
    #  1: R5 <- 1
    #  2: R4 <- 1
    #  3: R2 <- R4 * R5
    #  4: R2 <- R1 == R2 ? 1 : 0
    #  5: R3 += R2
    #  6: R3 += 1
    #  7: R0 += R5
    #  8: R4 += 1
    #  9: R2 <- R4 > R1 ? 1 : 0
    # 10: R3 += R2
    # 11: R3 <- 2
    # 12: R5 += 1
    # 13: R2 <- R5 > R1 ? 1 : 0
    # 14: R3 += R2
    # 15: R3 <- 1
    # 16: R3 *= R3  # Exit

    # Prepare:
    # 17: R1 += 2
    # 18: R1 *= R1
    # 19: R1 *= R3
    # 20: R1 *= 11
    # 21: R2 += 4
    # 22: R2 *= R3
    # 23: R2 += 19
    # 24: R1 += R2
    # 25: R3 += R0

    # Part 1:
    # 26: R3 <- 0

    # Part 2:
    # 27: R2 <- R3
    # 28: R2 *= R3
    # 29: R2 += R3
    # 30: R2 *= R3
    # 31: R2 *= 14
    # 32: R2 *= R3
    # 33: R1 += R2
    # 34: R0 <- 0
    # 35: R3 <- 0
}

readInstructions <- function(filename) {
    data <- splitStr(readInputFile(filename), "\n")
    ip <- as.integer(substring(data[1], 5))

    instructions <- list.map(seq(from=2, to=length(data)), {
        v <- splitStr(data[.], " ")
        list(op=v[1], a=as.integer(v[2]), b=as.integer(v[3]), c=as.integer(v[4]))
    })

    return(list(instructions=instructions, ip=ip))
}

process <- function(instruction, registers) {
    registers[instruction$c+1] <- switch(instruction$op,
    "addr"={ registers[instruction$a+1] + registers[instruction$b+1] },
    "addi"={ registers[instruction$a+1] + instruction$b },
    "mulr"={ registers[instruction$a+1] * registers[instruction$b+1] },
    "muli"={ registers[instruction$a+1] * instruction$b },
    "banr"={ bitwAnd(registers[instruction$a+1], registers[instruction$b+1]) },
    "bani"={ bitwAnd(registers[instruction$a+1], instruction$b) },
    "borr"={ bitwOr(registers[instruction$a+1], registers[instruction$b+1]) },
    "bori"={ bitwOr(registers[instruction$a+1], instruction$b) },
    "setr"={ registers[instruction$a+1] },
    "seti"={ instruction$a },
    "gtir"={ if (instruction$a > registers[instruction$b+1]) 1 else 0 },
    "gtri"={ if (registers[instruction$a+1] > instruction$b) 1 else 0 },
    "gtrr"={ if (registers[instruction$a+1] > registers[instruction$b+1]) 1 else 0 },
    "eqir"={ if (instruction$a == registers[instruction$b+1]) 1 else 0 },
    "eqri"={ if (registers[instruction$a+1] == instruction$b) 1 else 0 },
    "eqrr"={ if (registers[instruction$a+1] == registers[instruction$b+1]) 1 else 0 }
    )

    return(registers)
}
