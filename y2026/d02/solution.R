x <- unlist(strsplit(readLines("input.txt", n = 1, warn = FALSE), ""))

# part 1
lookup <- setNames(1:6, c("r", "o", "y", "g", "b", "v"))
lx <- lookup[x]   # value of each letter in sequence
dlx <- diff(lx)   # amount it takes to move there (not counting wraparound)
sum(dlx + 6 * (dlx < 1)) + lx[1] - 1   # introduce wraparound & first position

# part 2
ord  <- c("r", rev(names(lookup)[-1]))  # order of letter farthest from prev
uord <- ord[ord %in% unique(x)]         # unique letters in sequence
offset <- 6 - sum(diff(lookup[uord]))   # we don't move 6 when changing letters
sum(6 * table(x)) - offset  # number of moves times 6, accounting for non-6
