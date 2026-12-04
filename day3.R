i <- aoc_input(3)
x <- i |> 
    stringr::str_split(pattern = "") |>    
    unlist() |> 
    matrix(ncol = 141, nrow = 141, byrow = TRUE)

x <- as.integer(x == "#")
dim(x) <- c(141, 141)

# Testing
# x[6,2] <- 1
# x[6,4] <- 1
# x[3,2] <- 1
# x[3,5] <- 1
# m <- x[1:10, 1:10]

m <- x

# Find index of each '1' if a row has 21 or more '1's
corners <- lapply(
  which(rowSums(m) >= 2),
  \(r) which(m[r, ] == 1)
)

corners

sum(
  combn(seq_along(corners), 2, \(idx) {

    # Intersect gets distinct pairs
    i <- intersect(corners[[idx[1]]], corners[[idx[2]]])
   
    y_change <- abs(idx[1] - idx[2])
    
     intersect(i, i + y_change) |> length()
  })
)

# Part 2 -----------------------------------------------------------------

# Find index of each '1' if a row has 1 or more '1's
corners <- lapply(
  which(rowSums(m) >= 1),
  \(r) which(m[r, ] == 1)
)
# corners <- corners
corners

# 3 xx 1,5 xx 3

sum(
  combn(seq_along(corners), 2, \(idx) {

    # Intersect gets distinct pairs
    i <- intersect(corners[[idx[1]]], corners[[idx[2]]])
   
    y_change <- abs(idx[1] - idx[2])
    
     intersect(i, i + y_change) |> length()
  })
)
