library(r2r)
library(readr)
library(rlist)
library(stringr)

splitStr <<- function(str, sep, fixed=TRUE) {
    unlist(strsplit(str, sep, fixed=fixed))
}

splitAsInt <- function(t, sep) {
    unlist(list.map(strsplit(t, sep), as.integer(.)))
}

solveRiddle <- function(day) {
    cat("Solving day ", day, "!\n", sep="")

    dir <- paste("day", str_pad(day, 2, pad="0"), sep="")
    readInputFile <<- function(filename) {
        return(read_file(paste(getwd(), "/riddles/", dir, "/", filename, sep="")))
    }

    expect <<- function(result, expected) {
        if (result == expected) {
            return(TRUE)
        }

        if (is.character(result)) {
            cat("Expected '", expected, "', got '", result, "'.\n", sep="")
        } else {
            cat("Expected ", expected, ", got ", result, ".\n", sep="")
        }
        return(FALSE)
    }

    source(paste("riddles/", dir, "/", dir, ".r", sep=""))

    r1 <- list(result="INVALID", elapsed=0)
    if (validateFirst()) {
        start <- Sys.time()
        r1 <- list(result=solveFirst(), elapsed=Sys.time() - start)
    }

    r2 <- list(result="INVALID", elapsed=0)
    if (validateSecond()) {
        start <- Sys.time()
        r2 <- list(result=solveSecond(), elapsed=Sys.time() - start)
    }

    cat("# Results\n")
    cat("\n")
    cat("| Part | Result | Time |\n")
    cat("| --- | --- | --- |\n")
    cat("| 1 | ", as.character(r1$result), " | ", formatDuration(r1$elapsed), " |\n", sep="")
    cat("| 2 | ", as.character(r2$result), " | ", formatDuration(r2$elapsed), " |\n", sep="")
}

formatDuration <- function(duration) {
    if (duration == 0) return("0ms")

    duration <- as.double(duration, units="secs")
    if (duration < 1) {
        return(paste(round(duration * 1000 * 100) / 100, "ms", sep=""))
    } else {
        return(paste(round(duration * 100) / 100, "s", sep=""))
    }
}
