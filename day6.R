aoc <- aoc_input(6)

# aoc <- c("7-8",
# "6-9,8",
# "1-4,6",
# "5-7,6,2",
# "9-2,4",
# "3-1",
# "8-3")

number_of_connections <- function(num, not_these_num = NA, con = connections) {
  result <- Filter(\(v) !(any(not_these_num %in% v)) & any(num %in% v), con)
  Filter(Negate(is.null), result) |> length()
}

find_connections <- function(num, not_these_num = NA, con = connections) {
  result <- Filter(\(v) !(any(not_these_num %in% v)) & any(num %in% v), con)
  result <- Filter(Negate(is.null), result)

  c <- result |> unlist() |> unique()
  c[!c %in% num]
}

aoc_split <- strsplit(aoc, "-")

# Create to from (either direction)
connections <- lapply(aoc_split, \(x) {
  paste(x[[1]], strsplit(x[[2]], ",") |> unlist())
}) |>
  unlist() |>
  strsplit(" ")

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
  while (any(con %in% c(edges)) == FALSE) {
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


# Part 2 -----------------------------------------------------------------
seen <- new.env(hash = TRUE)

leftover <- "2026" # "1508" edge is 11 away x 18

# edges for # 2
not_these_edges <- c(
  "1357",
  "1508",
  "798",
  "345",
  "878",
  "98",
  "979",
  "1186",
  "416",
  "1367",
  "31",
  "607",
  "547",
  "168",
  "527",
  "1020",
  "774",
  "1642",
  "530",
  "1010",
  "612",
  "338",
  "159",
  "960",
  "276",
  "1337",
  "625",
  "303",
  "1417",
  "1043",
  "44",
  "1182",
  "52",
  "1371",
  "920",
  "1323",
  "681",
  "1567",
  "1079"
)
length(not_these_edges)

41

edges <- edges[!edges %in% not_these_edges]

for (num in leftover) {
  count <- 0
  con <- num
  not_these <- NULL
  # not_these <- c("382",  "908",  "1624", "1636")
  # not_these <- not_these[4] # 11, 11, 12, 11
  while (any(con %in% c(edges)) == FALSE) {
    count <- count + 1
    current_num <- con
    con <- find_connections(con, not_these_num = not_these)

    not_these <- c(not_these, current_num)
  }
  print(count)
  seen[[as.character(count)]] <- con
}

keys <- ls(seen)
vals <- unlist(mget(ls(seen), seen))
# 11

key <- names(vals)[which.max(vals)]
value <- max(vals)
# Max value is this:
seen[[max_key]]

vals[as.character(vals) %in% edges] # The edge


seen <- new.env(hash = TRUE)
leftover <- "1508"

for (num in leftover) {
  count <- 0
  con <- num
  not_these <- NULL

  while (any(con %in% c(corners)) == FALSE) {
    count <- count + 1
    current_num <- con
    print(con)
    con <- find_connections(con, not_these_num = not_these)

    con <- con[con %in% edges]

    not_these <- c(not_these, current_num)

    if (any(not_these %in% corners)) {
      stop()
    }
  }
}
keys <- ls(seen)
vals <- unlist(mget(ls(seen), seen))
vals[as.character(vals) %in% corners]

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

find_connections("1357") # %in% corners
