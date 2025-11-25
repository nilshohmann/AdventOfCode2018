#!/usr/bin/env Rscript

args <- commandArgs(trailingOnly=TRUE)

day <- 0
if (length(args) > 0) {
    day <- as.integer(args[1])
}

while (is.na(day) || day < 1 || day > 25) {
    cat("Which day do you want to solve [1-25]? ")
    day <- as.integer(scan("stdin", what=character(), n=1, quiet=TRUE))
}

# cat("Solving day ", day, "!\n", sep="")
source("riddles/riddle.r")
solveRiddle(day)
