x <- gsub("\\[|\\]", "", strsplit(readLines("input.txt", warn = FALSE), " ")[[1]])

ops  <- gsub("[0-9]", "", x)
vals <- lapply(strsplit(gsub("[^0-9]", "", x), ""), strtoi)

# define custom functions
append <- \(val, A, B) if(val) strtoi(paste0(val, A)) else A
mult   <- \(val, A, B) prod(val, A)
div    <- \(val, A, B) floor(val / A)
arrow  <- \(val, A, B) strtoi(gsub(A, B, val))
oct    <- \(val, A, B) strtoi(as.octmode(val))
bksp   <- \(val, A, B) if(nchar(val) - 1) strtoi(substr(val, 1, nchar(val) - 1)) else 0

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

# part 1
all_vals <- vector("list", 3)

for(npress in 1:3) {
  comb_ix   <- t(expand.grid(rep(list(1:length(ops)), npress)))
  final_val <- vector("integer", ncol(comb_ix))

  for(ix in 1:ncol(comb_ix)) {
    val <- 0

    for(i in comb_ix[, ix]) {
      val <- press(ops[i], val, vals[[i]][1], vals[[i]][2])
    }
    final_val[ix] <- val
  }
  all_vals[[npress]] <- final_val
}


sum(unique(unlist(all_vals)))
