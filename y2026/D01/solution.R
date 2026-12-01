input <- read.delim("input.txt", sep = "\n")

prod(as.integer(tail(names(sort(table(input))), 3)))
prod(as.integer(head(names(sort(table(input))), 3)))
