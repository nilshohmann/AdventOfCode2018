validateFirst <- function() {
    return(TRUE) # No test data provided
}

solveFirst <- function() {
    return(calculateFirst("input.txt"))
}

validateSecond <- function() {
    return(TRUE) # No test data provided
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
        if (ip == 28) {
            break
        }

        registers[data$ip + 1] <- ip
        ins <- instructions[[ip + 1]]
        registers <- process(instructions[[ip + 1]], registers)

        ip <- registers[data$ip + 1]
        ip <- ip + 1
    }

    return(registers[4])

    # Called only once at begining
    # repeat
    #     R3 <- 123
    #     R3 &= 456
    #     if (R3 == 72)
    #         break
    # R3 <- 0

    # Main loop
    # repeat
    #     R2 <- R3 | 65536
    #     R3 <- 10736359
    #     repeat
    #         R1 <- R2 & 255
    #         R3 += R1
    #         R3 &= 16777215
    #         R3 *= 65899
    #         R3 &= 16777215
    #         if (256 > R2)
    #             if (R0 == R3) # We look for this
    #                 return
    #             else
    #                 break

    # Find R1 so that (R1+1) * 256 > R2 -> R2 <- int(R2 / 256):
    #         R1 <- 0
    #         repeat
    #             R5 <- R1 + 1
    #             R5 *= 256
    #             if (R5 > R2)
    #                 R2 <- R1
    #                 break
    #             else
    #                 R1 <- += 1


    #  0: R3 <- 123
    #  1: R3 <- R3 & 456
    #  2: R3 <- R3 == 72 ? 1 : 0
    #  3: R4 += R3
    #  4: R4 <- 0
    #  5: R3 <- 0
    #  6: R2 <- R3 | 65536
    #  7: R3 <- 10736359
    #  8: R1 <- R2 & 255
    #  9: R3 += R1
    # 10: R3 <- R3 & 16777215
    # 11: R3 *= 65899
    # 12: R3 <- R3 & 16777215
    # 13: R1 <- 256 > R2 ? 1 : 0
    # 14: R4 += R1
    # 15: R4 += 1
    # 16: R4 <- 27
    # 17: R1 <- 0
    # 18: R5 <- R1 + 1
    # 19: R5 *= 256
    # 20: R5 <- R5 > R2 ? 1 : 0
    # 21: R4 += R5
    # 22: R4 += 1
    # 23: R4 <- 25
    # 24: R1 += 1
    # 25: R4 <- 17
    # 26: R2 <- R1
    # 27: R4 <- 7
    # 28: R1 <- R0 == R3 ? 1 : 0  # We're looking for this
    # 29: R4 += R1
    # 30: R4 <- 5
}

# 1413889
calculateSecond <- function(filename) {
    seed <- as.integer(splitStr(splitStr(readInputFile(filename), "\n")[9], " ")[2])

    prev <- hashset()
    last <- 0

    R3 <- 0
    repeat {
        R2 <- bitwOr(R3, 65536)
        R3 <- seed

        repeat {
            R3 <- R3 + bitwAnd(R2, 255)
            R3 <- bitwAnd(R3, 16777215) * 65899
            R3 <- bitwAnd(R3 %% (.Machine$integer.max + 1), 16777215)

            if (256 > R2) {
                if (prev[[R3]]) {
                    return(last)
                }

                prev[R3] <- TRUE
                last <- R3
                break
            } else {
                R2 <- R2 %/% 256
            }
        }
    }
}

readInstructions <- function(filename) {
    data <- splitStr(readInputFile(filename), "\n")
    ip <- as.integer(substring(data[1], 5))

    instructions <- list.map(seq(from=2, to=length(data)), {
        v <- splitStr(data[.], " ")
        list(op=v[1], a=as.numeric(v[2]), b=as.numeric(v[3]), c=as.numeric(v[4]))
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
    "bani"={
        a <- registers[instruction$a+1] %% (.Machine$integer.max + 1)
        bitwAnd(a, instruction$b)
    },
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
