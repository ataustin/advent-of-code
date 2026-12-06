x <- gsub("\\[|\\]", "", strsplit(readLines("input.txt", warn = FALSE), " ")[[1]])

ops  <- gsub("[0-9]", "", x)
vals <- lapply(strsplit(gsub("[^0-9]", "", x), ""), strtoi)

# define custom functions
check_new <- \(new, old) if(nchar(new) > 4) old else new

append <- \(val, A, B) check_new(strtoi(paste0(val, A), 10), val)
mult   <- \(val, A, B) check_new(prod(val, A), val)
div    <- \(val, A, B) floor(val / A)
arrow  <- \(val, A, B) strtoi(gsub(A, B, val), 10)
oct    <- \(val, A, B) check_new(strtoi(as.octmode(val), 10), val)
bksp   <- \(val, A, B) if(nchar(val) - 1) strtoi(substr(val, 1, nchar(val) - 1), 10) else 0

# map operation to button press
press <- function(op, val, A = NULL, B = NULL) {
  fun <- switch(op,
                "->"   = arrow,
                "*"    = mult,
                "/"    = div,
                "oct"  = oct,
                "bksp" = bksp,
                append)
  fun(val, A, B)
}

# run presses until out of unique values
all_vals <- vector("list", 1)
start    <- 0
i        <- 1

while(length(start)) {
  combs    <- setNames(expand.grid(start, 1:length(ops)), c("val", "ix"))
  new_vals <- apply(combs, 1, \(r)
                      press(ops[r[2]], r[1], vals[[r[2]]][1], vals[[r[2]]][2]))
  u_vals   <- unique(new_vals)
  start <- all_vals[[i]] <- setdiff(unique(new_vals), c(0, unlist(all_vals)))
  i <- i + 1
}

# part 1
sum(unlist(all_vals[1:3]))

# part 2
sum(unlist(all_vals))
