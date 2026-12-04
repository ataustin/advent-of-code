input <- readLines("input.txt", warn = FALSE)  |>
           strsplit("")  |>
           do.call(rbind, args = _)

x <- input == "#"   # create binary matrix

# part 1
count_sq_align <- function(x, i, j) {
  d <- j - i   # row distances

  # must match two sets of corners c1, c2
  c1 <- x[i, ] & x[j, ]
  c2 <- c(rep(FALSE, d), head(c1, -d))

  sum(c1 & c2)
}

ix_rows1 <- combn(1:nrow(x), 2)
sum(apply(ix_rows1, 2, \(col) count_sq_align(x, col[1], col[2])))


# part 2
# find all pairs of "top" two tree coordinates
ix_arr   <- which(x, arr.ind = TRUE)
ix_rows2 <- combn(1:nrow(ix_arr), 2)
p12      <- cbind(ix_arr[ix_rows2[1, ], ], ix_arr[ix_rows2[2, ], ])
p        <- setNames(as.data.frame(p12), c("r1", "c1", "r2", "c2"))

# now compute the other two corners
p$r3 <- with(p, (r1 + r2 - (c2 - c1)) / 2)
p$c3 <- with(p, (c1 + c2 + r2 - r1) / 2)
p$r4 <- with(p, (r1 + r2 + c2 - c1) / 2)
p$c4 <- with(p, (c1 + c2 - (r2 - r1)) / 2)

# reduce the problem space with validity checks
v1 <- with(p, ((r1 + r2) %% 2) == ((c2 - c1) %% 2))      # need integer coords
v2 <- apply(p, 1, \(r) all(r > 0) && all(r <= nrow(x)))  # boundary check
p_valid <- p[v1 & v2, ]

# lil helper for looking at the candidate corners
check_corners <- function(p, x) {
  ix <- matrix(p, ncol = 2, byrow = TRUE)
  all(x[ix] == 1)
}

sum(apply(p_valid, 1, check_corners, x)) / 2   # this checks twice so offset
