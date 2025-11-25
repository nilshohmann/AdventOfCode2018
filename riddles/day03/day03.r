validateFirst <- function() {
    return(expect(calculateFirst("input_test.txt"), 4))
}

solveFirst <- function() {
    return(calculateFirst("input.txt"))
}

validateSecond <- function() {
    return(expect(calculateSecond("input_test.txt"), "3"))
}

solveSecond <- function() {
    return(calculateSecond("input.txt"))
}

calculateFirst <- function(filename) {
    claims <- list.map(splitStr(readInputFile(filename), "\n"), readClaim(.))

    field <- new.env(hash=TRUE)
    for (claim in claims) {
        for (x in claim$xs:claim$xe) {
            for (y in claim$ys:claim$ye) {
                p <- as.character(x * 1000 + y)
                field[[p]] <- if (is.null(field[[p]])) 1 else field[[p]] + 1
            }
        }
    }

    return(list.count(as.list(field), . > 1))
}

calculateSecond <- function(filename) {
    claims <- list.map(splitStr(readInputFile(filename), "\n"), readClaim(.))

    overlaps <- rep(0, length(claims))
    for (i in 1:(length(claims)-1)) {
        claim <- claims[[i]]

        for (j in (i+1):length(claims)) {
            if (hasOverlap(claim, claims[[j]])) {
                overlaps[i] <- overlaps[i] + 1
                overlaps[j] <- overlaps[j] + 1
            }
        }
    }

    for (i in seq_along(overlaps)) {
        if (overlaps[i] == 0) {
            return(claims[[i]]$id)
        }
    }

    return("-")
}

readClaim <- function(line) {
    temp <- splitStr(line, " @ ")
    id <- as.integer(substring(temp[1], 2))
    info <- splitStr(temp[2], ": ")
    pos <- splitAsInt(info[1], ",")
    size <- splitAsInt(info[2], "x")

    points <- vector("list", size[1] * size[2])
    i <- 1
    for (x in seq(from=pos[1], length.out=size[1])) {
        for (y in seq(from=pos[2], length.out=size[2])) {
            points[[i]] <- list(x=x, y=y)
            i <- i+1
        }
    }

    return(list(id=id, pos=pos, size=size, points=points, xs=pos[1], xe=pos[1]+size[1]-1, ys=pos[2], ye=pos[2]+size[2]-1))
}

hasOverlap <- function(claim1, claim2) {
    # cat("########\nhasOverlap:\n#########\n")
    if (claim1$xs > claim2$xe || claim2$xs > claim1$xe || claim1$ys > claim2$ye || claim2$ys > claim1$ye) {
        return(FALSE)
    }
    return(TRUE)

    #return(claim1$x1 < claim2$x2 && claim1$x2 > claim2$x1 && claim1$y1 > claim2$y2 && claim1$y2 < claim2$y1)

    #print(intersect(claim1$points, claim2$points))

    #return(FALSE)
}