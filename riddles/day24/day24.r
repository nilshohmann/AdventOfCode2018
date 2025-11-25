validateFirst <- function() {
    return(expect(calculateFirst("input_test.txt"), 5216))
}

solveFirst <- function() {
    return(calculateFirst("input.txt"))
}

validateSecond <- function() {
    return(expect(calculateSecond("input_test.txt"), 51))
}

solveSecond <- function() {
    return(calculateSecond("input.txt"))
}

calculateFirst <- function(filename) {
    groups <- readInput(filename)

    groups <- fight(groups)

    return(sum(unlist(list.map(groups, count))))
}

calculateSecond <- function(filename) {
    groups <- readInput(filename)

    sumCounts <- function(groups) {
        result <- c(0, 0)
        for (g in groups) {
            result <- result + (if (g$team == 1) c(g$count, 0) else c(0, g$count))
        }
        return(result)
    }

    lower <- 0
    upper <- 100

    best <- 0

    repeat {
        counts <- sumCounts(fight(groups, upper))
        if (counts[2] == 0) {
            best <- counts[1]
            break
        }

        lower <- upper
        upper <- upper + 100
    }

    while (upper - lower > 1) {
        boost <- (upper + lower) %/% 2
        counts <- sumCounts(fight(groups, boost))

        if (counts[2] == 0) {
            upper <- boost
            best <- counts[1]
        } else if (counts[1] == 0) {
            lower <- boost

        } else {
            # We ended up in a loop because no more damage is dealt, check the rest
            for (boost in list.filter(seq(lower+1, upper-1), . != boost)) {
                counts <- sumCounts(fight(groups, boost))
                if (counts[2] == 0) {
                    best <- counts[1]
                    break
                }
            }

            break
        }
    }

    return(best)
}

fight <- function(groups, boost=0) {
    groups <- list.map(groups, {
        if (team == 1) {
            .$damage <- damage + boost
        }
        return(.)
    })

    while (length(unique(groups |> list.filter(count > 0) |> list.map(team))) > 1) {
        attacks <- rep(0, length(groups))

        for (i in list.order(groups, -count * damage, -init)) {
            group <- groups[[i]]
            if (group$count == 0) {
                next
            }

            targets <- groups |>
                list.map(f(g, j) ~ list(
                    index=j,
                    damage=if (team == group$team || g$count == 0 || j %in% attacks) 0 else group$count * group$damage * g$factors[group$type][[1]],
                    power=g$count * g$damage,
                    init=g$init
                )) |>
                list.filter(damage > 0) |>
                list.sort(-damage, -power, -init)
            if (length(targets) > 0) {
                attacks[i] <- targets[[1]]$index
            }
        }

        anyKills <- FALSE

        for (i in list.order(groups, -init)) {
            group <- groups[[i]]
            if (attacks[i] == 0 || group$count == 0) {
                next
            }

            target <- groups[[attacks[i]]]
            damage <- group$count * group$damage * target$factors[group$type][[1]]
            deaths <- min(c(damage %/% target$hp, target$count))

            if (deaths > 0) {
                groups[[attacks[i]]]$count <- target$count - deaths
                anyKills <- TRUE
            }
        }

        if (!anyKills) {
            break
        }
    }

    return(groups)
}

readInput <- function(filename) {
    parties <- splitStr(readInputFile(filename), "\n\n")

    groups <- list()
    for (g in c(1,2)) {
        for (line in splitStr(parties[g], "\n")[-c(1)]) {
            groups[[length(groups)+1]] <- readGroup(line, g)
        }
    }

    return(groups)
}

readGroup <- function(line, team) {
    matches <- str_match(line, "([0-9]+) units each with ([0-9]+) hit points \\(?([^)]*)\\)? ?with an attack that does ([0-9]+) (.+) damage at initiative ([0-9]+)")[1,-c(1)]

    factors <- hashmap(default=1)
    for (s in splitStr(matches[3], "; ")) {
        if (startsWith(s, "weak to ")) {
            for (t in splitStr(substring(s, 9), ", ")) {
                factors[[t]] <- 2
            }
        } else if (startsWith(s, "immune to ")) {
            for (t in splitStr(substring(s, 11), ", ")) {
                factors[[t]] <- 0
            }
        }
    }

    return(list(
        team=team,
        count=as.numeric(matches[1]),
        hp=as.integer(matches[2]),
        factors=factors,
        damage=as.integer(matches[4]),
        type=matches[5],
        init=as.integer(matches[6])
    ))
}