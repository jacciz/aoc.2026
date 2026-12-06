aoc <- aoc_input(6)

# aoc <- c("7-8",
# "6-9,8",
# "1-4,6",
# "5-7,6,2",
# "9-2,4",
# "3-1",
# "8-3")

number_of_connections <- function(num, not_these_num = NA, con = connections){
  result <- Filter(\(v) !(any(not_these_num %in% v)) & any(num %in% v), con)
  Filter(Negate(is.null), result) |> length()
}

find_connections <- function(num, not_these_num = NA, con = connections){
  result <- Filter(\(v) !(any(not_these_num %in% v)) & any(num %in% v), con)
  result <- Filter(Negate(is.null), result)

  c <- result |> unlist() |> unique()
  c[!c %in% num]
}

aoc_split <- strsplit(aoc, "-")

# Create to from (either direction)
connections <- lapply(aoc_split, \(x) paste(x[[1]], strsplit(x[[2]], ",") |> unlist())) |> unlist() |> strsplit(" ")

# Count 3 of connecting connections
table <- connections |> unlist() |> table()

numbers <- names(table)

# # Iterate each number and find # of connections 
x <- lapply(numbers, \(x) number_of_connections(x))
corners <- numbers[x == 2]
edges <- numbers[x == 3]

leftover <- numbers[!numbers %in% c(corners, edges)]

seen <- new.env(hash = TRUE)

for (num in leftover) {
  count <- 0
  con <- num
  not_these <- NULL
  while(any(con %in% c(edges)) == FALSE){
    count <- count + 1
    current_num <- con
    con <- find_connections(con, not_these_num = not_these)

    not_these <- c(not_these, current_num)
  }
   seen[[num]] <- count
}

keys <- ls(seen)
vals <- unlist(mget(ls(seen), seen))

key <- names(vals)[which.max(vals)]
value <- max(vals)
# Max value is this:
seen[[max_key]]


# Unit Tests -------------------------------------------------------------

library(testthat)
expect_equal(number_of_connections("2", c("9", "5")), 0)
expect_equal(number_of_connections("2", c("9")), 1)
expect_equal(number_of_connections("2"), 2)
expect_equal(number_of_connections("2", c("9", "5", "3")), 0)
expect_equal(number_of_connections("6", c("9", "5")), 2)
expect_equal(number_of_connections("6"), 4)
expect_equal(number_of_connections("6", not_these_num = "6"), 0)
expect_equal(number_of_connections(c("2", "6")), 6)

# Note thihs does return 2,5
expect_equal(number_of_connections(c("2", "5")), 4)

