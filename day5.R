aoc <- aoc_input(5)

# aoc <- "[9] [*9] [/2] [1->9] [oct] [bksp]"
aoc <- strsplit(aoc, "\\[|\\]")[[1]] |> trimws()
aoc <- aoc[aoc != ""]
aoc

# just to add keys
# aoc <- setNames(aoc, 1:length(aoc))
# A - appends value
# *A -  multiplies by A
# /A divided by A, rounded down
# A->B Replaces all instanced of A with B
# oct - as.octmode(123)
# bksp - removes right-most position. 0 if it cannot

# bksp + bksp = 0
n_aoc <- length(aoc)
# idx1 <- expand.grid(1:n_aoc, 1:n_aoc, 1:n_aoc)
# idx2 <- expand.grid(1:n_aoc, 1:n_aoc)
# idx3 <- expand.grid(1:n_aoc)
# idx <- Reduce(dplyr::bind_rows, list(idx1, idx2, idx3)) |> as.matrix()

# For all possible combos
idx <- lapply(seq_len(n_aoc), \(k) {
  do.call(
    expand.grid,
    rep(list(seq_len(n_aoc)), k)
  )
}) |>
  data.table::rbindlist(fill = TRUE) |>
  as.matrix()

aoc_map <- setNames(aoc, 1:n_aoc)
matched <- idx %in% names(aoc_map)
idx[matched] <- aoc_map[idx[matched]]

perform_task <- function(button, original_value) {
  button_int <- as.integer(gsub("\\D", "", button)) |> suppressWarnings()

  if (grepl("^\\*", button)) {
    v <- original_value * button_int
    if (v > 9999) {
      return(original_value)
    } else {
      return(v)
    }
  }

  if (grepl("^\\/", button)) {
    return(as.integer(floor(original_value / button_int)))
  }

  if (grepl("->", button)) {
    split <- strsplit(button, "->")[[1]]
    return(
      gsub(split[1], replacement = split[2], original_value) |> as.integer()
    )
  }

  if (grepl("oct", button)) {
    v <- as.integer(as.character(as.octmode(original_value)))
    if (v > 9999) {
      return(original_value)
    } else {
      return(v)
    }
  }

  if (grepl("bksp", button)) {
    if (nchar(as.character(original_value)) == 1) {
      return(0L)
    }
    new_value <- stringr::str_sub(original_value, 1, nchar(original_value) - 1)
    return(as.integer(new_value))
  }

  # put it last bc other !is.na(button) can trigger from other button types
  if (!is.na(button)) {
    if (original_value == 0) {
      return(as.integer(button))
    } else if (nchar(original_value) >= 4) {
      return(original_value)
    } else {
      # Trying  |> as.numeric() because this number is larger than integer allows for
      return(
        paste0(original_value, as.integer(button), collapse = "") |>
          as.integer()
      )
    }
  }
  return("NEVER")
}

current_value <- 0
all_values <- c()
counter <- 0
seen <- new.env(hash = TRUE)

for (row in seq_len(nrow(idx))) {
  # Adding drop = FALSE to keep it a matrix
  current_row <- idx[row, , drop = FALSE]
  # print(current_row)
  current_value <- 0
  counter <- counter + 1 # 55986
  for (col_i in seq_len(ncol(current_row))) {
    button <- unname(current_row[1, col_i])
    # print(button_id)
    # 335916
    if (
      is.na(button)
    ) {
      next
    }
    if(col_i > 1 &&
        identical(button, "bksp") &&
        identical(current_row[1, col_i - 1], "bksp")){
         current_value <-0 
        }

    # if (row == 10) browser()
    current_value <- perform_task(
      button,
      original_value = current_value
    )
# 317261

    key <- as.character(current_value)

    if (!exists(key, seen, inherits = FALSE)) {
      seen[[key]] <- TRUE
    }
  }
}

as.integer(ls(seen))  |> unique() |> sum()
# 1530240

# FOr the test data
testthat::expect_equal(perform_task(aoc[1], 9999), 9999)
testthat::expect_equal(perform_task(aoc[2], 1112), 1112)
testthat::expect_equal(perform_task(aoc[3], 9999), 4999)
testthat::expect_equal(perform_task(aoc[4], 1111), 9999)
testthat::expect_equal(perform_task(aoc[5], 4096), 4096)
testthat::expect_equal(perform_task(aoc[6], 1234), 123)
# testthat::expect_equal(perform_task(aoc[1], 9999), 9999)
# testthat::expect_equal(perform_task(aoc[1], 9999), 9999)




# 841884 is too low for part 2

# One Row ----------------------------------------------------------------
aoc
# for each column in current_row
current_row <- idx[10, ]

current_row <- data.frame("9", "*9", "1->9")
current_value <- 0
for (col_i in seq_len(ncol(current_row))) {
  button <- unname(current_row[, col_i])
  # print(button)
  # browser()
  current_value <- perform_task(button, original_value = current_value)

  if (current_value > 9999) {
    current_value <- prev_value
    next
  }
}
current_value

# Caveats
# counting each distinct number only once

# BFS --------------------------------------------------------------------

# Nick - look - I learned what O(1) is. I am using a hashed lookup and it's faster!
seen <- new.env(hash = TRUE)
queue <- 0L
buttons <- aoc

seen[["0"]] <- TRUE


while (length(queue)) {

  current <- queue[1]
  queue <- queue[-1]

  for (button in buttons) {
    # print(button) # Repeats each of the 6 buttons
    next_value <- perform_task(button, current)

    key <- as.character(next_value)

    if (!exists(key, seen, inherits = FALSE)) {
      seen[[key]] <- TRUE
      queue <- c(queue, next_value)
    }
  }
}

all_values <- as.integer(ls(seen))
sum(all_values)